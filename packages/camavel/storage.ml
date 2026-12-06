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

let tmp_counter = Atomic.make 0

let next_tmp_suffix () =
  let n = Atomic.fetch_and_add tmp_counter 1 + 1 in
  Printf.sprintf "%d_%d" (Unix.getpid ()) n

let validate_key raw =
  if raw = "" then Error (`Invalid_key raw)
  else if
    raw.[0] = '/'
    || raw.[String.length raw - 1] = '/'
    || String.contains raw '\\' || String.contains raw '\000'
  then Error (`Invalid_key raw)
  else
    let segments = String.split_on_char '/' raw in
    let bad =
      List.exists (fun seg -> seg = "" || seg = "." || seg = "..") segments
    in
    if bad then Error (`Invalid_key raw) else Ok raw

let meta_path_for root_path key =
  let hash = Digestif.SHA256.(digest_string key |> to_hex) in
  Eio.Path.(root_path / ".camavel_meta" / (hash ^ ".json"))

let write_meta root_path (meta : object_meta) =
  let meta_dir = Eio.Path.(root_path / ".camavel_meta") in
  Eio.Path.mkdirs ~exists_ok:true ~perm:0o755 meta_dir;
  let json =
    `Assoc
      [
        ("key", `String meta.key);
        ("sizeBytes", `String (Int64.to_string meta.size_bytes));
        ("contentType", `String meta.content_type);
        ("sha256Hex", `String meta.sha256_hex);
        ("updatedAtSeconds", `Float meta.updated_at_s);
      ]
  in
  let final_meta = meta_path_for root_path meta.key in
  let tmp_meta =
    Eio.Path.(meta_dir / (".tmp_" ^ next_tmp_suffix () ^ ".json"))
  in
  Eio.Path.save ~create:(`Or_truncate 0o644) tmp_meta
    (Yojson.Safe.to_string json);
  Eio.Path.rename tmp_meta final_meta

let read_meta_opt root_path key =
  let path = meta_path_for root_path key in
  if not (Eio.Path.is_file path) then None
  else
    try
      match Yojson.Safe.from_string (Eio.Path.load path) with
      | `Assoc kvs -> (
          let str k =
            match List.assoc_opt k kvs with
            | Some (`String s) -> Some s
            | _ -> None
          in
          let flt k =
            match List.assoc_opt k kvs with
            | Some (`Float f) -> Some f
            | Some (`Int n) -> Some (float_of_int n)
            | _ -> None
          in
          match
            ( str "key",
              str "sizeBytes" |> Option.map Int64.of_string_opt |> Option.join,
              str "contentType",
              str "sha256Hex",
              flt "updatedAtSeconds" )
          with
          | ( Some k,
              Some size_bytes,
              Some content_type,
              Some sha256_hex,
              Some updated_at_s ) ->
              Some
                { key = k; size_bytes; content_type; sha256_hex; updated_at_s }
          | _ -> None)
      | _ -> None
    with _ -> None

let compute_fallback_meta ~clock ~key file_path =
  let data = Eio.Path.load file_path in
  let sha256_hex = Digestif.SHA256.(digest_string data |> to_hex) in
  {
    key;
    size_bytes = Int64.of_int (String.length data);
    content_type = "application/octet-stream";
    sha256_hex;
    updated_at_s = Eio.Time.now clock;
  }

let local_disk ~fs ~clock ~root =
  let root_path = Eio.Path.(fs / root) in
  let put_stream ~key ~content_type ?max_bytes source =
    match validate_key key with
    | Error (`Invalid_key k) -> Error (`Invalid_key k)
    | Ok valid_key -> (
        try
          let target = Eio.Path.(root_path / valid_key) in
          let parent_dir =
            match Eio.Path.split target with
            | Some (dir, _) -> dir
            | None -> root_path
          in
          Eio.Path.mkdirs ~exists_ok:true ~perm:0o755 parent_dir;
          let tmp_name = ".camavel_tmp_" ^ next_tmp_suffix () in
          let tmp_path = Eio.Path.(parent_dir / tmp_name) in
          let cleanup_tmp () =
            try Eio.Path.unlink ~missing_ok:true tmp_path with _ -> ()
          in
          let stream_result =
            Fun.protect ~finally:cleanup_tmp (fun () ->
                let ctx = ref (Digestif.SHA256.init ()) in
                let total = ref 0L in
                let exceeded = ref None in
                Eio.Path.with_open_out ~create:(`Exclusive 0o644) tmp_path
                  (fun sink ->
                    let buf = Cstruct.create 16384 in
                    let rec copy_loop () =
                      match Eio.Flow.single_read source buf with
                      | n -> (
                          let next_total = Int64.add !total (Int64.of_int n) in
                          match max_bytes with
                          | Some limit when Int64.compare next_total limit > 0
                            ->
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
                    let sha256_hex = Digestif.SHA256.(get !ctx |> to_hex) in
                    let meta =
                      {
                        key = valid_key;
                        size_bytes = !total;
                        content_type;
                        sha256_hex;
                        updated_at_s = Eio.Time.now clock;
                      }
                    in
                    Eio.Path.rename tmp_path target;
                    write_meta root_path meta;
                    Ok meta)
          in
          stream_result
        with exn -> Error (`Io_error (Printexc.to_string exn)))
  in
  let put ~key ~content_type data =
    let src = Eio.Flow.string_source data in
    put_stream ~key ~content_type (src :> Eio.Flow.source_ty Eio.Resource.t)
  in
  let get ~key =
    match validate_key key with
    | Error (`Invalid_key k) -> Error (`Invalid_key k)
    | Ok valid_key -> (
        try
          let target = Eio.Path.(root_path / valid_key) in
          if not (Eio.Path.is_file target) then Error (`Not_found valid_key)
          else
            let data = Eio.Path.load target in
            let meta =
              match read_meta_opt root_path valid_key with
              | Some m -> m
              | None ->
                  {
                    key = valid_key;
                    size_bytes = Int64.of_int (String.length data);
                    content_type = "application/octet-stream";
                    sha256_hex = Digestif.SHA256.(digest_string data |> to_hex);
                    updated_at_s = Eio.Time.now clock;
                  }
            in
            Ok (data, meta)
        with exn -> Error (`Io_error (Printexc.to_string exn)))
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
          let target = Eio.Path.(root_path / valid_key) in
          if not (Eio.Path.is_file target) then Error (`Not_found valid_key)
          else
            let meta =
              match read_meta_opt root_path valid_key with
              | Some m -> m
              | None -> compute_fallback_meta ~clock ~key:valid_key target
            in
            let result =
              Eio.Path.with_open_in target (fun flow ->
                  fn (flow :> Eio.Flow.source_ty Eio.Resource.t) meta)
            in
            Ok result
        with exn -> Error (`Io_error (Printexc.to_string exn)))
  in
  let exists ~key =
    match validate_key key with
    | Error (`Invalid_key k) -> Error (`Invalid_key k)
    | Ok valid_key -> (
        try Ok (Eio.Path.is_file Eio.Path.(root_path / valid_key))
        with exn -> Error (`Io_error (Printexc.to_string exn)))
  in
  let delete ~key =
    match validate_key key with
    | Error (`Invalid_key k) -> Error (`Invalid_key k)
    | Ok valid_key -> (
        try
          let target = Eio.Path.(root_path / valid_key) in
          Eio.Path.unlink ~missing_ok:true target;
          Eio.Path.unlink ~missing_ok:true (meta_path_for root_path valid_key);
          Ok ()
        with exn -> Error (`Io_error (Printexc.to_string exn)))
  in
  {
    driver_name = "local_disk";
    put;
    put_stream;
    get;
    with_stream;
    exists;
    delete;
  }

module Fake = struct
  type handle = {
    clock : float Eio.Time.clock_ty Eio.Resource.t option;
    mutex : Eio.Mutex.t;
    objects : (string, string * object_meta) Hashtbl.t;
    mutable next_error : error option;
  }

  let make ?clock () =
    {
      clock;
      mutex = Eio.Mutex.create ();
      objects = Hashtbl.create 32;
      next_error = None;
    }

  let fail_next h err =
    Eio.Mutex.use_rw ~protect:true h.mutex (fun () -> h.next_error <- Some err)

  let clear h =
    Eio.Mutex.use_rw ~protect:true h.mutex (fun () ->
        Hashtbl.clear h.objects;
        h.next_error <- None)

  let keys h =
    Eio.Mutex.use_ro h.mutex (fun () ->
        Hashtbl.to_seq_keys h.objects |> List.of_seq |> List.sort String.compare)

  let inspect h ~key =
    Eio.Mutex.use_ro h.mutex (fun () -> Hashtbl.find_opt h.objects key)

  let consume_fault h =
    match h.next_error with
    | Some err ->
        h.next_error <- None;
        Some err
    | None -> None

  let now_s h =
    match h.clock with Some c -> Eio.Time.now c | None -> Unix.gettimeofday ()

  let service h =
    let put_stream ~key ~content_type ?max_bytes source =
      match validate_key key with
      | Error (`Invalid_key k) -> Error (`Invalid_key k)
      | Ok valid_key -> (
          let fault =
            Eio.Mutex.use_rw ~protect:true h.mutex (fun () -> consume_fault h)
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
    let put ~key ~content_type data =
      let src = Eio.Flow.string_source data in
      put_stream ~key ~content_type (src :> Eio.Flow.source_ty Eio.Resource.t)
    in
    let get ~key =
      match validate_key key with
      | Error (`Invalid_key k) -> Error (`Invalid_key k)
      | Ok valid_key ->
          Eio.Mutex.use_rw ~protect:true h.mutex (fun () ->
              match consume_fault h with
              | Some err -> Error err
              | None -> (
                  match Hashtbl.find_opt h.objects valid_key with
                  | Some pair -> Ok pair
                  | None -> Error (`Not_found valid_key)))
    in
    let with_stream :
        'a.
        key:string ->
        (Eio.Flow.source_ty Eio.Resource.t -> object_meta -> 'a) ->
        ('a, error) result =
     fun ~key fn ->
      match get ~key with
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
              match consume_fault h with
              | Some err -> Error err
              | None -> Ok (Hashtbl.mem h.objects valid_key))
    in
    let delete ~key =
      match validate_key key with
      | Error (`Invalid_key k) -> Error (`Invalid_key k)
      | Ok valid_key ->
          Eio.Mutex.use_rw ~protect:true h.mutex (fun () ->
              match consume_fault h with
              | Some err -> Error err
              | None ->
                  Hashtbl.remove h.objects valid_key;
                  Ok ())
    in
    { driver_name = "fake"; put; put_stream; get; with_stream; exists; delete }
end

let pp_error fmt = function
  | `Not_found k -> Format.fprintf fmt "storage object not found: %s" k
  | `Invalid_key k -> Format.fprintf fmt "invalid storage key: %S" k
  | `Quota_exceeded limit ->
      Format.fprintf fmt "storage upload exceeded quota of %Ld bytes" limit
  | `Io_error msg -> Format.fprintf fmt "storage I/O error: %s" msg
