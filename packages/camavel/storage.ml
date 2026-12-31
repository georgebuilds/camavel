(* MIT License. Traversal-proof storage keys, atomic local disk storage, and fault-injecting fakes. *)

let ensure_rng = Rng_init.ensure

let generate_uuid_v4 () =
  ensure_rng ();
  let raw = Mirage_crypto_rng.generate 16 in
  let b = Bytes.of_string raw in
  let b6 = Char.code (Bytes.get b 6) in
  let b8 = Char.code (Bytes.get b 8) in
  Bytes.set b 6 (Char.chr (b6 land 0x0f lor 0x40));
  Bytes.set b 8 (Char.chr (b8 land 0x3f lor 0x80));
  let byte i = Char.code (Bytes.get b i) in
  Printf.sprintf
    "%02x%02x%02x%02x-%02x%02x-%02x%02x-%02x%02x-%02x%02x%02x%02x%02x%02x"
    (byte 0) (byte 1) (byte 2) (byte 3) (byte 4) (byte 5) (byte 6) (byte 7)
    (byte 8) (byte 9) (byte 10) (byte 11) (byte 12) (byte 13) (byte 14)
    (byte 15)

module Key = struct
  type t = string

  let is_allowed_segment_char = function
    | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '.' | '_' | '-' -> true
    | _ -> false

  let has_forbidden_raw_byte s =
    let len = String.length s in
    let rec loop i =
      if i >= len then false
      else
        let c = s.[i] in
        let code = Char.code c in
        if code <= 0x1F || code = 0x7F || c = '\\' then true else loop (i + 1)
    in
    loop 0

  let is_valid_segment seg =
    let len = String.length seg in
    if len < 1 || len > 120 then false
    else if seg = "." || seg = ".." || seg.[0] = '.' then false
    else
      let rec loop i =
        if i >= len then true
        else if is_allowed_segment_char seg.[i] then loop (i + 1)
        else false
      in
      loop 0

  let of_string raw =
    let len = String.length raw in
    if len = 0 || len > 512 then Error (`Invalid_key raw)
    else if raw.[0] = '/' || raw.[len - 1] = '/' || has_forbidden_raw_byte raw
    then Error (`Invalid_key raw)
    else
      let segments = String.split_on_char '/' raw in
      let nseg = List.length segments in
      if nseg < 1 || nseg > 8 then Error (`Invalid_key raw)
      else if List.for_all is_valid_segment segments then Ok raw
      else Error (`Invalid_key raw)

  let generate ?namespace () =
    let uuid = generate_uuid_v4 () in
    let s1 = String.sub uuid 0 2 in
    let s2 = String.sub uuid 2 2 in
    let raw =
      match namespace with
      | None -> Printf.sprintf "%s/%s/%s" s1 s2 uuid
      | Some ns ->
          let trimmed = String.trim ns in
          if trimmed = "" then Printf.sprintf "%s/%s/%s" s1 s2 uuid
          else Printf.sprintf "%s/%s/%s/%s" trimmed s1 s2 uuid
    in
    match of_string raw with
    | Ok key -> key
    | Error (`Invalid_key k) ->
        invalid_arg
          (Printf.sprintf "Camavel.Storage.Key.generate: invalid namespace %S" k)

  let to_string t = t
  let equal = String.equal
  let compare = String.compare
  let pp fmt t = Format.pp_print_string fmt t
end

type object_meta = {
  key : string;
  size_bytes : int64;
  content_type : string;
  sha256_hex : string;
  updated_at_s : float;
}

type error =
  [ `Not_found of string
  | `Invalid_key of string
  | `Quota_exceeded of int64
  | `Io_error of string ]

type t = {
  driver_name : string;
  put :
    key:string -> content_type:string -> string -> (object_meta, error) result;
  put_stream :
    key:string ->
    content_type:string ->
    ?max_bytes:int64 ->
    Eio.Flow.source_ty Eio.Resource.t ->
    (object_meta, error) result;
  get : key:string -> (string * object_meta, error) result;
  with_stream :
    'a.
    key:string ->
    (Eio.Flow.source_ty Eio.Resource.t -> object_meta -> 'a) ->
    ('a, error) result;
  exists : key:string -> (bool, error) result;
  delete : key:string -> (unit, error) result;
}

let validate_key raw =
  match Key.of_string raw with
  | Ok k -> Ok (Key.to_string k)
  | Error (`Invalid_key k) -> Error (`Invalid_key k)

type fake_op =
  [ `Put | `Put_stream | `Promote | `Get | `With_stream | `Exists | `Delete ]

type fake_handle = {
  clock : float Eio.Time.clock_ty Eio.Resource.t option;
  mutex : Eio.Mutex.t;
  objects : (string, string * object_meta) Hashtbl.t;
  mutable next_error : error option;
  op_errors : (fake_op, error) Hashtbl.t;
  mutable delete_log : string list;
}

type backend_info =
  | Local_backend of {
      fs : Eio.Fs.dir_ty Eio.Path.t;
      clock : float Eio.Time.clock_ty Eio.Resource.t;
      root : string;
    }
  | Fake_backend of fake_handle

let registry_mutex = Mutex.create ()
let registry : (t Weak.t * backend_info) list ref = ref []

let register_backend (svc : t) (info : backend_info) =
  Mutex.lock registry_mutex;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock registry_mutex)
    (fun () ->
      let live =
        List.filter (fun (w, _) -> Option.is_some (Weak.get w 0)) !registry
      in
      let w = Weak.create 1 in
      Weak.set w 0 (Some svc);
      registry := (w, info) :: live)

let lookup_backend (svc : t) : backend_info option =
  Mutex.lock registry_mutex;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock registry_mutex)
    (fun () ->
      List.find_map
        (fun (w, info) ->
          match Weak.get w 0 with
          | Some x when x == svc -> Some info
          | _ -> None)
        !registry)

let consume_fake_fault (h : fake_handle) (op : fake_op) =
  match Hashtbl.find_opt h.op_errors op with
  | Some err ->
      Hashtbl.remove h.op_errors op;
      Some err
  | None -> (
      match h.next_error with
      | Some err ->
          h.next_error <- None;
          Some err
      | None -> None)

let meta_path_for confined_root key =
  let hash = Digestif.SHA256.(digest_string key |> to_hex) in
  Eio.Path.(confined_root / ".camavel_meta" / (hash ^ ".json"))

let ensure_local_dirs ~fs ~root =
  let root_path = Eio.Path.(fs / root) in
  Eio.Path.mkdirs ~exists_ok:true ~perm:0o750 root_path;
  let tmp_dir = Eio.Path.(root_path / ".tmp") in
  Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 tmp_dir;
  (root_path, tmp_dir)

let check_no_symlinks confined_root valid_key =
  let segments = String.split_on_char '/' valid_key in
  let rec walk acc = function
    | [] -> Ok ()
    | seg :: rest -> (
        let next = Eio.Path.(acc / seg) in
        match Eio.Path.kind ~follow:false next with
        | `Symbolic_link ->
            Error (`Io_error ("Symlink rejected in storage path: " ^ valid_key))
        | `Not_found -> Ok ()
        | _ -> walk next rest)
  in
  walk confined_root segments

let generation (stat : Eio.File.Stat.t) =
  Printf.sprintf "%Ld:%Ld" stat.dev stat.ino

let meta_json id (meta : object_meta) =
  `Assoc
    [
      ("generation", `String id);
      ("key", `String meta.key);
      ("sizeBytes", `String (Int64.to_string meta.size_bytes));
      ("contentType", `String meta.content_type);
      ("sha256Hex", `String meta.sha256_hex);
      ("updatedAtSeconds", `Float meta.updated_at_s);
    ]

let write_meta confined_root (meta : object_meta) ~id ~previous =
  let meta_dir = Eio.Path.(confined_root / ".camavel_meta") in
  let json =
    match (previous, meta_json id meta) with
    | Some (old_id, old), `Assoc fields ->
        `Assoc (("previous", meta_json old_id old) :: fields)
    | _, json -> json
  in
  let final_meta = meta_path_for confined_root meta.key in
  let tmp_meta =
    Eio.Path.(meta_dir / (".tmp_" ^ generate_uuid_v4 () ^ ".json"))
  in
  let renamed = ref false in
  Fun.protect
    ~finally:(fun () ->
      if not !renamed then
        Eio.Cancel.protect (fun () ->
            try Eio.Path.unlink ~missing_ok:true tmp_meta with _ -> ()))
    (fun () ->
      Eio.Path.save ~create:(`Or_truncate 0o600) tmp_meta
        (Yojson.Safe.to_string json);
      Eio.Path.rename tmp_meta final_meta;
      renamed := true)

let meta_of_json key = function
  | `Assoc kvs -> (
      let str k =
        match List.assoc_opt k kvs with Some (`String s) -> Some s | _ -> None
      in
      let flt k =
        match List.assoc_opt k kvs with
        | Some (`Float f) -> Some f
        | Some (`Int n) -> Some (float_of_int n)
        | _ -> None
      in
      match
        ( str "key",
          Option.bind (str "sizeBytes") Int64.of_string_opt,
          str "contentType",
          str "sha256Hex",
          flt "updatedAtSeconds" )
      with
      | ( Some k,
          Some size_bytes,
          Some content_type,
          Some sha256_hex,
          Some updated_at_s )
        when k = key ->
          Some { key = k; size_bytes; content_type; sha256_hex; updated_at_s }
      | _ -> None)
  | _ -> None

(* The current metadata entry, then the one it replaced. *)
let meta_entries confined_root key =
  let path = meta_path_for confined_root key in
  match Eio.Path.kind ~follow:false path with
  | `Regular_file -> (
      try
        let rec entries = function
          | `Assoc fields as json ->
              json
              :: Option.fold ~none:[] ~some:entries
                   (List.assoc_opt "previous" fields)
          | _ -> []
        in
        entries (Yojson.Safe.from_string (Eio.Path.load path))
      with
      | Eio.Cancel.Cancelled _ as exn -> raise exn
      | _ -> [])
  | _ -> []

let read_meta_opt confined_root key id =
  let matches = function
    | `Assoc fields -> (
        match List.assoc_opt "generation" fields with
        | None -> true
        | Some g -> g = `String id)
    | _ -> false
  in
  Option.bind
    (List.find_opt matches (meta_entries confined_root key))
    (meta_of_json key)

let compute_fallback_meta ~clock ~key target =
  let sha_ctx = ref (Digestif.SHA256.init ()) in
  let total = ref 0L in
  Eio.Path.with_open_in ~follow:false target (fun flow ->
      let buf = Cstruct.create 16384 in
      let rec loop () =
        match Eio.Flow.single_read flow buf with
        | n ->
            let chunk = Cstruct.sub buf 0 n in
            sha_ctx :=
              Digestif.SHA256.feed_bigstring !sha_ctx
                (Cstruct.to_bigarray chunk);
            total := Int64.add !total (Int64.of_int n);
            loop ()
        | exception End_of_file -> ()
      in
      loop ());
  {
    key;
    size_bytes = !total;
    content_type = "application/octet-stream";
    sha256_hex = Digestif.SHA256.(get !sha_ctx |> to_hex);
    updated_at_s = Eio.Time.now clock;
  }

(* Copying or restoring a storage directory changes every file's generation.
   The content hash then identifies the metadata that belongs to the file. *)
let recover_meta ~clock confined_root ~key target =
  let computed = compute_fallback_meta ~clock ~key target in
  meta_entries confined_root key
  |> List.filter_map (meta_of_json key)
  |> List.find_opt (fun m -> String.equal m.sha256_hex computed.sha256_hex)
  |> Option.value ~default:computed

let with_local_subtree ~fs ~root fn =
  let root_path, _tmp_dir = ensure_local_dirs ~fs ~root in
  Eio.Path.with_subtree root_path fn

let with_existing_local_subtree ~fs ~root ~on_missing fn =
  let root_path = Eio.Path.(fs / root) in
  match Eio.Path.kind ~follow:false root_path with
  | `Not_found -> on_missing ()
  | `Directory -> Eio.Path.with_subtree root_path fn
  | _ -> Error (`Io_error ("Storage root is not a directory: " ^ root))

let ensure_parent_dirs target =
  match Eio.Path.split target with
  | Some (dir, _) -> Eio.Path.mkdirs ~exists_ok:true ~perm:0o750 dir
  | None -> ()

(* POSIX record locks coordinate processes. Fibers in one process share
   the lock owner, so also serialize them before opening the lock file. *)
let publication_locks = Array.init 64 (fun _ -> Eio.Mutex.create ())

let with_publication_lock root key fn =
  let n = Hashtbl.hash key mod Array.length publication_locks in
  let dir = Eio.Path.(root / ".camavel_meta") in
  Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 dir;
  let path = Eio.Path.(dir / Printf.sprintf ".lock-%d" n) in
  Eio.Mutex.use_rw ~protect:true publication_locks.(n) (fun () ->
      Eio.Path.with_open_out ~follow:false ~create:(`Or_truncate 0o600) path
        (fun file ->
          Option.iter
            (fun fd ->
              Eio_unix.Fd.use_exn "storage publication" fd (fun raw ->
                  Eio_unix.run_in_systhread (fun () ->
                      Unix.lockf raw Unix.F_LOCK 0)))
            (Eio_unix.Resource.fd_opt file);
          fn ()))

let publish ~clock root src target (meta : object_meta) =
  with_publication_lock root meta.key (fun () ->
      let previous =
        match Eio.Path.kind ~follow:false target with
        | `Regular_file ->
            let old_id = generation (Eio.Path.stat ~follow:false target) in
            let old =
              match read_meta_opt root meta.key old_id with
              | Some old -> old
              | None -> recover_meta ~clock root ~key:meta.key target
            in
            Some (old_id, old)
        | _ -> None
      in
      let id = generation (Eio.Path.stat ~follow:false src) in
      (* The payload rename commits the matching metadata generation. *)
      write_meta root meta ~id ~previous;
      ensure_parent_dirs target;
      Eio.Path.rename src target)

module Local = struct
  let make ~fs ~clock ~root =
    let put_stream ~key ~content_type ?max_bytes source =
      match validate_key key with
      | Error (`Invalid_key k) -> Error (`Invalid_key k)
      | Ok valid_key -> (
          try
            with_local_subtree ~fs ~root (fun confined_root ->
                match check_no_symlinks confined_root valid_key with
                | Error _ as err -> err
                | Ok () ->
                    let tmp_dir = Eio.Path.(confined_root / ".tmp") in
                    Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 tmp_dir;
                    let tmp_name = generate_uuid_v4 () ^ ".part" in
                    let tmp_path = Eio.Path.(tmp_dir / tmp_name) in
                    let target = Eio.Path.(confined_root / valid_key) in
                    let cleanup_tmp () =
                      Eio.Cancel.protect (fun () ->
                          try Eio.Path.unlink ~missing_ok:true tmp_path
                          with _ -> ())
                    in
                    Fun.protect ~finally:cleanup_tmp (fun () ->
                        let ctx = ref (Digestif.SHA256.init ()) in
                        let total = ref 0L in
                        let exceeded = ref None in
                        Eio.Path.with_open_out ~follow:false
                          ~create:(`Exclusive 0o600) tmp_path (fun sink ->
                            let buf = Cstruct.create 16384 in
                            let rec copy_loop () =
                              match Eio.Flow.single_read source buf with
                              | n -> (
                                  let next_total =
                                    Int64.add !total (Int64.of_int n)
                                  in
                                  match max_bytes with
                                  | Some limit
                                    when Int64.compare next_total limit > 0 ->
                                      exceeded := Some limit
                                  | _ ->
                                      let chunk = Cstruct.sub buf 0 n in
                                      ctx :=
                                        Digestif.SHA256.feed_bigstring !ctx
                                          (Cstruct.to_bigarray chunk);
                                      Eio.Flow.write sink [ chunk ];
                                      total := next_total;
                                      copy_loop ())
                              | exception End_of_file -> ()
                            in
                            copy_loop ());
                        match !exceeded with
                        | Some limit -> Error (`Quota_exceeded limit)
                        | None ->
                            let sha256_hex =
                              Digestif.SHA256.(get !ctx |> to_hex)
                            in
                            let meta =
                              {
                                key = valid_key;
                                size_bytes = !total;
                                content_type;
                                sha256_hex;
                                updated_at_s = Eio.Time.now clock;
                              }
                            in
                            publish ~clock confined_root tmp_path target meta;
                            Ok meta))
          with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | exn -> Error (`Io_error (Printexc.to_string exn)))
    in
    let put ~key ~content_type data =
      let src = Eio.Flow.string_source data in
      put_stream ~key ~content_type (src :> Eio.Flow.source_ty Eio.Resource.t)
    in
    let with_stream :
        'a.
        key:string ->
        (Eio.Flow.source_ty Eio.Resource.t -> object_meta -> 'a) ->
        ('a, error) result =
     fun ~key fn ->
      match validate_key key with
      | Error (`Invalid_key k) -> Error (`Invalid_key k)
      | Ok valid_key -> (
          try
            with_existing_local_subtree ~fs ~root
              ~on_missing:(fun () -> Error (`Not_found valid_key))
              (fun confined_root ->
                match check_no_symlinks confined_root valid_key with
                | Error _ as err -> err
                | Ok () -> (
                    let target = Eio.Path.(confined_root / valid_key) in
                    match Eio.Path.kind ~follow:false target with
                    | `Regular_file ->
                        let rec snapshot () =
                          match
                            Eio.Path.with_open_in ~follow:false target
                              (fun flow ->
                                let id = generation (Eio.File.stat flow) in
                                let meta =
                                  match
                                    read_meta_opt confined_root valid_key id
                                  with
                                  | Some m -> Some m
                                  | None ->
                                      let fallback =
                                        recover_meta ~clock confined_root
                                          ~key:valid_key target
                                      in
                                      if
                                        generation
                                          (Eio.Path.stat ~follow:false target)
                                        = id
                                      then Some fallback
                                      else None
                                in
                                Option.map
                                  (fn
                                     (flow :> Eio.Flow.source_ty Eio.Resource.t))
                                  meta)
                          with
                          | Some result -> Ok result
                          | None -> snapshot ()
                        in
                        snapshot ()
                    | `Symbolic_link ->
                        Error
                          (`Io_error
                             ("Symlink rejected in storage path: " ^ valid_key))
                    | _ -> Error (`Not_found valid_key)))
          with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | exn -> Error (`Io_error (Printexc.to_string exn)))
    in
    let get ~key =
      with_stream ~key (fun flow meta ->
          let buf = Buffer.create 4096 in
          Eio.Flow.copy flow (Eio.Flow.buffer_sink buf);
          (Buffer.contents buf, meta))
    in
    let exists ~key =
      match validate_key key with
      | Error (`Invalid_key k) -> Error (`Invalid_key k)
      | Ok valid_key -> (
          try
            with_existing_local_subtree ~fs ~root
              ~on_missing:(fun () -> Ok false)
              (fun confined_root ->
                match check_no_symlinks confined_root valid_key with
                | Error _ as err -> err
                | Ok () -> (
                    let target = Eio.Path.(confined_root / valid_key) in
                    match Eio.Path.kind ~follow:false target with
                    | `Regular_file -> Ok true
                    | `Not_found -> Ok false
                    | `Symbolic_link ->
                        Error
                          (`Io_error
                             ("Symlink rejected in storage path: " ^ valid_key))
                    | _ -> Ok false))
          with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | exn -> Error (`Io_error (Printexc.to_string exn)))
    in
    let delete ~key =
      match validate_key key with
      | Error (`Invalid_key k) -> Error (`Invalid_key k)
      | Ok valid_key -> (
          try
            with_existing_local_subtree ~fs ~root
              ~on_missing:(fun () -> Ok ())
              (fun confined_root ->
                match check_no_symlinks confined_root valid_key with
                | Error _ as err -> err
                | Ok () ->
                    let target = Eio.Path.(confined_root / valid_key) in
                    with_publication_lock confined_root valid_key (fun () ->
                        Eio.Path.unlink ~missing_ok:true target;
                        Eio.Path.unlink ~missing_ok:true
                          (meta_path_for confined_root valid_key));
                    Ok ())
          with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | exn -> Error (`Io_error (Printexc.to_string exn)))
    in
    let svc =
      {
        driver_name = "local";
        put;
        put_stream;
        get;
        with_stream;
        exists;
        delete;
      }
    in
    register_backend svc (Local_backend { fs; clock; root });
    svc

  let sweep_stale_tmp ~fs ~clock ~root ?(max_age_s = 3600.0) () =
    try
      let root_path = Eio.Path.(fs / root) in
      match Eio.Path.kind ~follow:false root_path with
      | `Not_found -> Ok 0
      | `Directory ->
          Eio.Path.with_subtree root_path (fun confined_root ->
              let now = Eio.Time.now clock in
              let cutoff = now -. max_age_s in
              let removed = ref 0 in
              let sweep_dir dir ~matches =
                match Eio.Path.kind ~follow:false dir with
                | `Directory ->
                    let entries = Eio.Path.read_dir dir in
                    List.iter
                      (fun name ->
                        if matches name then
                          let p = Eio.Path.(dir / name) in
                          try
                            let st = Eio.Path.stat ~follow:false p in
                            if st.kind = `Regular_file && st.mtime < cutoff then (
                              Eio.Path.unlink ~missing_ok:true p;
                              incr removed)
                          with
                          | Eio.Cancel.Cancelled _ as exn -> raise exn
                          | _ -> ())
                      entries
                | _ -> ()
              in
              sweep_dir
                Eio.Path.(confined_root / ".tmp")
                ~matches:(fun name -> Filename.check_suffix name ".part");
              sweep_dir
                Eio.Path.(confined_root / ".camavel_meta")
                ~matches:(fun name ->
                  String.starts_with ~prefix:".tmp_" name
                  && Filename.check_suffix name ".json");
              Ok !removed)
      | _ -> Ok 0
    with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | exn -> Error (`Io_error (Printexc.to_string exn))
end

let local_disk = Local.make
let fallback_staging_mutex = Mutex.create ()
let fallback_staging_subdir : string option ref = ref None

let get_fallback_staging_subdir () =
  Mutex.lock fallback_staging_mutex;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock fallback_staging_mutex)
    (fun () ->
      match !fallback_staging_subdir with
      | Some s -> s
      | None ->
          ensure_rng ();
          let raw = Mirage_crypto_rng.generate 16 in
          let buf = Buffer.create 32 in
          String.iter
            (fun c ->
              Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
            raw;
          let sub =
            Filename.concat
              (Filename.get_temp_dir_name ())
              (Printf.sprintf "camavel-staging-%d-%s" (Unix.getpid ())
                 (Buffer.contents buf))
          in
          fallback_staging_subdir := Some sub;
          sub)

let verify_private_dir path =
  match Eio.Path.native path with
  | None -> Ok ()
  | Some native_path ->
      let st = Unix.lstat native_path in
      if st.Unix.st_kind <> Unix.S_DIR then
        Error
          (`Io_error ("Staging path is not a regular directory: " ^ native_path))
      else if st.Unix.st_uid <> Unix.geteuid () then
        Error
          (`Io_error
             ("Staging directory is not owned by current UID: " ^ native_path))
      else if st.Unix.st_perm land 0o077 <> 0 then
        Error
          (`Io_error
             ("Staging directory permissions are too permissive: " ^ native_path))
      else Ok ()

let staging_dir svc ~fallback_fs =
  try
    match lookup_backend svc with
    | Some (Local_backend { fs; root; _ }) ->
        let _root_path, tmp_dir = ensure_local_dirs ~fs ~root in
        Ok tmp_dir
    | _ -> (
        let dir =
          match Eio.Path.native fallback_fs with
          | Some ("/" | "") ->
              let sub = get_fallback_staging_subdir () in
              Eio.Path.(fallback_fs / sub)
          | _ -> Eio.Path.(fallback_fs / ".tmp")
        in
        Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 dir;
        match verify_private_dir dir with
        | Ok () -> Ok dir
        | Error _ as err -> err)
  with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | exn -> Error (`Io_error (Printexc.to_string exn))

let paths_match_same_file a b =
  match (Eio.Path.native a, Eio.Path.native b) with
  | Some pa, Some pb -> String.equal pa pb
  | _ -> false

let promote_via_stream svc ~key (staged : Camavel_http.Multipart.staged_file) =
  let res =
    try
      Eio.Path.with_open_in ~follow:false staged.temp_path (fun flow ->
          svc.put_stream ~key:(Key.to_string key) ~content_type:staged.mime_type
            (flow :> Eio.Flow.source_ty Eio.Resource.t))
    with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | exn -> Error (`Io_error (Printexc.to_string exn))
  in
  staged.cleanup ();
  match res with
  | Error _ as err -> err
  | Ok meta ->
      if
        String.equal meta.sha256_hex staged.sha256_hex
        && Int64.equal meta.size_bytes staged.byte_size
      then Ok (key, meta)
      else (
        ignore (svc.delete ~key:(Key.to_string key));
        Error
          (`Io_error
             "Promoted storage object checksum or size did not match staged \
              upload"))

let store_staged svc ?namespace (staged : Camavel_http.Multipart.staged_file) =
  let key = Key.generate ?namespace () in
  let valid_key = Key.to_string key in
  match lookup_backend svc with
  | Some (Local_backend { fs; clock; root }) -> (
      match Eio.Path.split staged.temp_path with
      | Some (_dir, part_name) ->
          let root_path, tmp_dir = ensure_local_dirs ~fs ~root in
          let expected_tmp = Eio.Path.(tmp_dir / part_name) in
          if paths_match_same_file staged.temp_path expected_tmp then (
            try
              Eio.Path.with_subtree root_path (fun confined_root ->
                  match check_no_symlinks confined_root valid_key with
                  | Error _ as err ->
                      staged.cleanup ();
                      err
                  | Ok () ->
                      let src = Eio.Path.(confined_root / ".tmp" / part_name) in
                      let target = Eio.Path.(confined_root / valid_key) in
                      let meta =
                        {
                          key = valid_key;
                          size_bytes = staged.byte_size;
                          content_type = staged.mime_type;
                          sha256_hex = staged.sha256_hex;
                          updated_at_s = Eio.Time.now clock;
                        }
                      in
                      publish ~clock confined_root src target meta;
                      staged.mark_promoted ();
                      Ok (key, meta))
            with
            | Eio.Cancel.Cancelled _ as exn ->
                staged.cleanup ();
                raise exn
            | exn ->
                staged.cleanup ();
                Error (`Io_error (Printexc.to_string exn)))
          else promote_via_stream svc ~key staged
      | None -> promote_via_stream svc ~key staged)
  | Some (Fake_backend h) -> (
      let fault =
        Eio.Mutex.use_rw ~protect:true h.mutex (fun () ->
            consume_fake_fault h `Promote)
      in
      match fault with
      | Some err ->
          staged.cleanup ();
          Error err
      | None -> promote_via_stream svc ~key staged)
  | None -> promote_via_stream svc ~key staged

module Fake = struct
  type op = fake_op
  type handle = fake_handle

  let make ?clock () =
    {
      clock;
      mutex = Eio.Mutex.create ();
      objects = Hashtbl.create 32;
      next_error = None;
      op_errors = Hashtbl.create 8;
      delete_log = [];
    }

  let fail_next h err =
    Eio.Mutex.use_rw ~protect:true h.mutex (fun () -> h.next_error <- Some err)

  let fail_next_on h op err =
    Eio.Mutex.use_rw ~protect:true h.mutex (fun () ->
        Hashtbl.replace h.op_errors op err)

  let clear h =
    Eio.Mutex.use_rw ~protect:true h.mutex (fun () ->
        Hashtbl.clear h.objects;
        h.next_error <- None;
        Hashtbl.clear h.op_errors;
        h.delete_log <- [])

  let keys h =
    Eio.Mutex.use_ro h.mutex (fun () ->
        Hashtbl.to_seq_keys h.objects |> List.of_seq |> List.sort String.compare)

  let inspect h ~key =
    Eio.Mutex.use_ro h.mutex (fun () -> Hashtbl.find_opt h.objects key)

  let delete_calls h =
    Eio.Mutex.use_ro h.mutex (fun () -> List.rev h.delete_log)

  let now_s h =
    match h.clock with Some c -> Eio.Time.now c | None -> Unix.gettimeofday ()

  let service h =
    let put_stream_with_op ~op ~key ~content_type ?max_bytes source =
      match validate_key key with
      | Error (`Invalid_key k) -> Error (`Invalid_key k)
      | Ok valid_key -> (
          let fault =
            Eio.Mutex.use_rw ~protect:true h.mutex (fun () ->
                consume_fake_fault h op)
          in
          match fault with
          | Some err -> Error err
          | None -> (
              let buf = Buffer.create 256 in
              let chunk = Cstruct.create 16384 in
              let total = ref 0L in
              let exceeded = ref None in
              let rec read_loop () =
                match Eio.Flow.single_read source chunk with
                | n -> (
                    let next_total = Int64.add !total (Int64.of_int n) in
                    match max_bytes with
                    | Some limit when Int64.compare next_total limit > 0 ->
                        exceeded := Some limit
                    | _ ->
                        Buffer.add_string buf (Cstruct.to_string ~len:n chunk);
                        total := next_total;
                        read_loop ())
                | exception End_of_file -> ()
              in
              read_loop ();
              match !exceeded with
              | Some limit -> Error (`Quota_exceeded limit)
              | None ->
                  let data = Buffer.contents buf in
                  let meta =
                    {
                      key = valid_key;
                      size_bytes = Int64.of_int (String.length data);
                      content_type;
                      sha256_hex =
                        Digestif.SHA256.(digest_string data |> to_hex);
                      updated_at_s = now_s h;
                    }
                  in
                  Eio.Mutex.use_rw ~protect:true h.mutex (fun () ->
                      Hashtbl.replace h.objects valid_key (data, meta));
                  Ok meta))
    in
    let put_stream ~key ~content_type ?max_bytes source =
      put_stream_with_op ~op:`Put_stream ~key ~content_type ?max_bytes source
    in
    let put ~key ~content_type data =
      let src = Eio.Flow.string_source data in
      put_stream_with_op ~op:`Put ~key ~content_type
        (src :> Eio.Flow.source_ty Eio.Resource.t)
    in
    let get_with_op ~op ~key =
      match validate_key key with
      | Error (`Invalid_key k) -> Error (`Invalid_key k)
      | Ok valid_key ->
          Eio.Mutex.use_rw ~protect:true h.mutex (fun () ->
              match consume_fake_fault h op with
              | Some err -> Error err
              | None -> (
                  match Hashtbl.find_opt h.objects valid_key with
                  | Some pair -> Ok pair
                  | None -> Error (`Not_found valid_key)))
    in
    let get ~key = get_with_op ~op:`Get ~key in
    let with_stream :
        'a.
        key:string ->
        (Eio.Flow.source_ty Eio.Resource.t -> object_meta -> 'a) ->
        ('a, error) result =
     fun ~key fn ->
      match get_with_op ~op:`With_stream ~key with
      | Error _ as err -> err
      | Ok (data, meta) ->
          let src = Eio.Flow.string_source data in
          Ok (fn (src :> Eio.Flow.source_ty Eio.Resource.t) meta)
    in
    let exists ~key =
      match validate_key key with
      | Error (`Invalid_key k) -> Error (`Invalid_key k)
      | Ok valid_key ->
          Eio.Mutex.use_rw ~protect:true h.mutex (fun () ->
              match consume_fake_fault h `Exists with
              | Some err -> Error err
              | None -> Ok (Hashtbl.mem h.objects valid_key))
    in
    let delete ~key =
      match validate_key key with
      | Error (`Invalid_key k) -> Error (`Invalid_key k)
      | Ok valid_key ->
          Eio.Mutex.use_rw ~protect:true h.mutex (fun () ->
              h.delete_log <- valid_key :: h.delete_log;
              match consume_fake_fault h `Delete with
              | Some err -> Error err
              | None ->
                  Hashtbl.remove h.objects valid_key;
                  Ok ())
    in
    let svc =
      {
        driver_name = "fake";
        put;
        put_stream;
        get;
        with_stream;
        exists;
        delete;
      }
    in
    register_backend svc (Fake_backend h);
    svc
end

let pp_error fmt = function
  | `Not_found k -> Format.fprintf fmt "storage object not found: %s" k
  | `Invalid_key k -> Format.fprintf fmt "invalid storage key: %S" k
  | `Quota_exceeded limit ->
      Format.fprintf fmt "storage upload exceeded quota of %Ld bytes" limit
  | `Io_error msg -> Format.fprintf fmt "storage I/O error: %s" msg

type presign_method = [ `GET | `PUT ]

type presigned_url = {
  url : string;
  http_method : presign_method;
  expires_at_s : float;
  required_headers : (string * string) list;
}

type presign_error =
  [ error | `Invalid_presign_ttl of int | `Unsupported_by_driver of string ]

let pp_presign_error fmt = function
  | #error as e -> pp_error fmt e
  | `Invalid_presign_ttl ttl ->
      Format.fprintf fmt
        "invalid presign TTL %d seconds (must be between 1 and 604800)" ttl
  | `Unsupported_by_driver driver ->
      Format.fprintf fmt "storage driver %S does not support presigned URLs"
        driver

type presigner =
  key:string ->
  http_method:presign_method ->
  expires_in_s:int ->
  ?content_type:string ->
  unit ->
  (presigned_url, presign_error) result

module Storage_identity_table = Ephemeron.K1.Make (struct
  type nonrec t = t

  let equal a b = a == b
  let hash svc = Hashtbl.hash svc.driver_name
end)

let presign_mutex = Mutex.create ()

let presign_registry : presigner Storage_identity_table.t =
  Storage_identity_table.create 16

let register_presigner svc fn =
  Mutex.lock presign_mutex;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock presign_mutex)
    (fun () -> Storage_identity_table.replace presign_registry svc fn)

let lookup_presigner svc =
  Mutex.lock presign_mutex;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock presign_mutex)
    (fun () -> Storage_identity_table.find_opt presign_registry svc)

module Driver = struct
  module type S = sig
    type driver

    val driver_name : string
    val to_storage : driver -> t
  end

  let make ~driver_name ~put ~put_stream ~get
      ~(with_stream :
         'a.
         key:string ->
         (Eio.Flow.source_ty Eio.Resource.t -> object_meta -> 'a) ->
         ('a, error) result) ~exists ~delete ?presign () =
    let checked_put ~key ~content_type data =
      match validate_key key with
      | Error (`Invalid_key k) -> Error (`Invalid_key k)
      | Ok valid_key -> put ~key:valid_key ~content_type data
    in
    let checked_put_stream ~key ~content_type ?max_bytes source =
      match validate_key key with
      | Error (`Invalid_key k) -> Error (`Invalid_key k)
      | Ok valid_key ->
          put_stream ~key:valid_key ~content_type ?max_bytes source
    in
    let checked_get ~key =
      match validate_key key with
      | Error (`Invalid_key k) -> Error (`Invalid_key k)
      | Ok valid_key -> get ~key:valid_key
    in
    let checked_with_stream :
        'a.
        key:string ->
        (Eio.Flow.source_ty Eio.Resource.t -> object_meta -> 'a) ->
        ('a, error) result =
     fun ~key fn ->
      match validate_key key with
      | Error (`Invalid_key k) -> Error (`Invalid_key k)
      | Ok valid_key -> with_stream ~key:valid_key fn
    in
    let checked_exists ~key =
      match validate_key key with
      | Error (`Invalid_key k) -> Error (`Invalid_key k)
      | Ok valid_key -> exists ~key:valid_key
    in
    let checked_delete ~key =
      match validate_key key with
      | Error (`Invalid_key k) -> Error (`Invalid_key k)
      | Ok valid_key -> delete ~key:valid_key
    in
    let svc =
      {
        driver_name;
        put = checked_put;
        put_stream = checked_put_stream;
        get = checked_get;
        with_stream = checked_with_stream;
        exists = checked_exists;
        delete = checked_delete;
      }
    in
    Option.iter (register_presigner svc) presign;
    svc

  let presign svc ~key ~http_method ~expires_in_s ?content_type () =
    match validate_key key with
    | Error (`Invalid_key k) -> Error (`Invalid_key k)
    | Ok valid_key -> (
        match lookup_presigner svc with
        | Some fn ->
            fn ~key:valid_key ~http_method ~expires_in_s ?content_type ()
        | None -> Error (`Unsupported_by_driver svc.driver_name))
end
