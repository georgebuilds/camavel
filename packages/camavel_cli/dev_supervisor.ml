module H = Camavel.Html
module Http = Camavel_http

let strip_prefix pfx s =
  let plen = String.length pfx in
  if String.length s >= plen && String.sub s 0 plen = pfx then
    String.sub s plen (String.length s - plen)
  else s

let normalize_source_path ~dune_root raw_path =
  let root_pfx =
    if String.ends_with ~suffix:"/" dune_root then dune_root
    else dune_root ^ "/"
  in
  let cwd_pfx = Sys.getcwd () ^ "/" in
  raw_path |> strip_prefix root_pfx |> strip_prefix cwd_pfx
  |> strip_prefix "_build/default/"

let watch_exclusions =
  [
    "^_opam";
    "/_opam";
    "^\\.#.*";
    "/\\.#.*";
    "~$";
    "^#[^#]*#$";
    "/#[^#]*#$";
    "^4913$";
    "/4913$";
    "/\\.git";
    "^storage";
    "/storage";
    "^node_modules";
    "/node_modules";
  ]

module Diagnostic = struct
  type severity = Error | Warning

  type location = {
    path : string;
    start_line : int;
    start_col : int;
    stop_line : int;
    stop_col : int;
  }

  type t = {
    id : int;
    severity : severity;
    loc : location option;
    message : string;
    related : string list;
  }

  let severity_to_string = function Error -> "error" | Warning -> "warning"

  let to_yojson (d : t) : Yojson.Safe.t =
    let loc_fields =
      match d.loc with
      | None ->
          [
            ("path", `Null);
            ("startLine", `Null);
            ("startCol", `Null);
            ("stopLine", `Null);
            ("stopCol", `Null);
          ]
      | Some loc ->
          [
            ("path", `String loc.path);
            ("startLine", `Int loc.start_line);
            ("startCol", `Int loc.start_col);
            ("stopLine", `Int loc.stop_line);
            ("stopCol", `Int loc.stop_col);
          ]
    in
    `Assoc
      ([
         ("id", `Int d.id);
         ("severity", `String (severity_to_string d.severity));
         ("message", `String d.message);
         ("related", `List (List.map (fun s -> `String s) d.related));
       ]
      @ loc_fields)
end

type transport_mode = Proxy_unix_fd | Direct_fd
type rpc_backend = Dune_rpc_v1 | Direct_csexp_fallback

type config = {
  dune_root : string;
  app_root : string;
  frontend : Project_context.frontend;
  host : string;
  port : int;
  mode : transport_mode;
  worker_target : string;
  extra_watch_targets : string list;
  socket_dir : string;
  drain_timeout_s : float;
  ready_timeout_s : float;
  swap_park_timeout_s : float;
  vite_enabled : bool;
  vite_port : int;
  json_events : bool;
}

type state =
  | Starting
  | Healthy of { generation : int; pid : int; socket_path : string option }
  | Swapping of { previous_generation : int option; next_generation : int }
  | Build_failed of { diagnostics : Diagnostic.t list; failed_at_s : float }
  | Worker_crashed of {
      generation : int;
      exit_status : string;
      stderr_tail : string;
    }

let now_ms () = Unix.gettimeofday () *. 1000.0

let mode_to_string = function
  | Proxy_unix_fd -> "proxy-unix-fd"
  | Direct_fd -> "direct-fd"

let rpc_backend_to_string = function
  | Dune_rpc_v1 -> "dune-rpc-v1"
  | Direct_csexp_fallback -> "direct-csexp-fallback"

let severity_to_string = function
  | Diagnostic.Error -> "error"
  | Diagnostic.Warning -> "warning"

let read_source_excerpt ?(base_dir = Sys.getcwd ()) ~(loc : Diagnostic.location)
    () : (int * string) list =
  let candidate =
    if Filename.is_relative loc.path then Filename.concat base_dir loc.path
    else loc.path
  in
  let path =
    if Sys.file_exists candidate then candidate
    else if Sys.file_exists loc.path then loc.path
    else candidate
  in
  if not (Sys.file_exists path && not (Sys.is_directory path)) then []
  else
    try
      let ic = open_in path in
      Fun.protect
        ~finally:(fun () -> close_in_noerr ic)
        (fun () ->
          let first_line = max 1 (loc.start_line - 3) in
          let last_line = max loc.stop_line loc.start_line + 3 in
          let acc = ref [] in
          let line_no = ref 1 in
          (try
             while !line_no <= last_line do
               let line = input_line ic in
               if !line_no >= first_line then acc := (!line_no, line) :: !acc;
               incr line_no
             done
           with End_of_file -> ());
          List.rev !acc)
    with _ -> []

module Overlay = struct
  let overlay_css =
    "body{margin:0;background:#111318;color:#f3f4f6;font-family:ui-sans-serif,system-ui,-apple-system,sans-serif;line-height:1.5}"
    ^ ".wrap{max-width:960px;margin:0 auto;padding:32px 24px}"
    ^ ".hdr{display:flex;align-items:center;justify-content:space-between;border-bottom:1px \
       solid #2a2f3a;padding-bottom:16px;margin-bottom:24px}"
    ^ ".badge{background:#7f1d1d;color:#fecaca;padding:4px \
       10px;border-radius:999px;font-size:12px;font-weight:600;letter-spacing:.03em;text-transform:uppercase}"
    ^ ".card{background:#181c24;border:1px solid \
       #2e3440;border-radius:10px;padding:18px 20px;margin-bottom:18px}"
    ^ ".loc{font-family:ui-monospace,SFMono-Regular,Menlo,monospace;font-size:13px;color:#fbbf24;margin-bottom:8px}"
    ^ "pre.msg,pre.src{background:#0d1017;border:1px solid \
       #252a36;border-radius:8px;padding:12px \
       14px;overflow-x:auto;font-family:ui-monospace,SFMono-Regular,Menlo,monospace;font-size:12.5px;margin:10px \
       0 0}"
    ^ ".ln{color:#6b7280;user-select:none;display:inline-block;width:42px}"
    ^ ".hl{background:#3f1d24;display:block;margin:0 -14px;padding:0 \
       14px;color:#fecdd3}"
    ^ ".hint{font-size:13px;color:#9ca3af;margin-top:20px}"

  let sse_reload_js =
    "(function(){if(typeof EventSource==='undefined')return;"
    ^ "var es=new EventSource('/_dev/events');"
    ^ "es.addEventListener('healthy',function(){es.close();window.location.reload();});"
    ^ "})();"

  let render_diagnostic_card ?base_dir (d : Diagnostic.t) =
    let loc_header =
      match d.loc with
      | None ->
          H.div [ H.class_ "loc" ] [ H.text (severity_to_string d.severity) ]
      | Some loc ->
          H.div
            [ H.class_ "loc" ]
            [
              H.text
                (Printf.sprintf "%s:%d:%d (%s)" loc.path loc.start_line
                   loc.start_col
                   (severity_to_string d.severity));
            ]
    in
    let excerpt_node =
      match d.loc with
      | None -> H.empty
      | Some loc -> (
          match read_source_excerpt ?base_dir ~loc () with
          | [] -> H.empty
          | lines ->
              let line_nodes =
                List.map
                  (fun (n, text_line) ->
                    let is_err_line =
                      n >= loc.start_line
                      && n <= max loc.start_line loc.stop_line
                    in
                    H.span
                      (if is_err_line then [ H.class_ "hl" ] else [])
                      [
                        H.span
                          [ H.class_ "ln" ]
                          [ H.text (Printf.sprintf "%4d " n) ];
                        H.text (text_line ^ "\n");
                      ])
                  lines
              in
              H.pre [ H.class_ "src" ] line_nodes)
    in
    let related_node =
      match d.related with
      | [] -> H.empty
      | items -> H.ul [] (List.map (fun r -> H.li [] [ H.text r ]) items)
    in
    H.div
      [ H.class_ "card" ]
      [
        loc_header;
        H.pre [ H.class_ "msg" ] [ H.text d.message ];
        excerpt_node;
        related_node;
      ]

  let render_html_with_root ?base_dir (st : state) : string =
    let title_text, badge_text, body_cards =
      match st with
      | Build_failed { diagnostics; _ } ->
          let cards =
            match diagnostics with
            | [] ->
                [
                  H.div
                    [ H.class_ "card" ]
                    [
                      H.text
                        "Compilation failed without structured diagnostics.";
                    ];
                ]
            | ds -> List.map (render_diagnostic_card ?base_dir) ds
          in
          ("Compilation error", "Build failed", cards)
      | Worker_crashed { generation; exit_status; stderr_tail } ->
          let card =
            H.div
              [ H.class_ "card" ]
              [
                H.div
                  [ H.class_ "loc" ]
                  [
                    H.text
                      (Printf.sprintf "Worker generation %d exited (%s)"
                         generation exit_status);
                  ];
                H.pre
                  [ H.class_ "msg" ]
                  [
                    H.text
                      (if String.trim stderr_tail = "" then "(stderr was empty)"
                       else stderr_tail);
                  ];
              ]
          in
          ("Worker startup failure", "Worker crashed", [ card ])
      | Starting ->
          ( "Starting development server",
            "Starting",
            [
              H.div
                [ H.class_ "card" ]
                [ H.text "Initial build and worker startup are in progress." ];
            ] )
      | Swapping { next_generation; _ } ->
          ( "Reloading worker",
            "Swapping",
            [
              H.div
                [ H.class_ "card" ]
                [
                  H.text
                    (Printf.sprintf "Waiting for worker generation %d."
                       next_generation);
                ];
            ] )
      | Healthy { generation; pid; _ } ->
          ( "Healthy",
            "Healthy",
            [
              H.div
                [ H.class_ "card" ]
                [
                  H.text
                    (Printf.sprintf "Worker generation %d (PID %d) is active."
                       generation pid);
                ];
            ] )
    in
    H.document
      (H.html
         [ H.lang "en" ]
         [
           H.head []
             [
               H.meta [ H.charset "utf-8" ];
               H.meta
                 [
                   H.name "viewport";
                   H.content "width=device-width, initial-scale=1";
                 ];
               H.title [] [ H.text title_text ];
               H.el "style" [] [ H.raw_trusted overlay_css ];
             ];
           H.body []
             [
               H.div
                 [ H.class_ "wrap" ]
                 ([
                    H.div
                      [ H.class_ "hdr" ]
                      [
                        H.h1
                          [ H.style "margin:0;font-size:20px" ]
                          [ H.text title_text ];
                        H.span [ H.class_ "badge" ] [ H.text badge_text ];
                      ];
                  ]
                 @ body_cards
                 @ [
                     H.p
                       [ H.class_ "hint" ]
                       [
                         H.text
                           "Listening on /_dev/events for the next healthy \
                            build; this page reloads automatically when \
                            compilation succeeds.";
                       ];
                   ]);
               H.script [] [ H.raw_trusted sse_reload_js ];
             ];
         ])

  let render_html (st : state) : string = render_html_with_root st

  let render_json (st : state) : string =
    let payload =
      match st with
      | Build_failed { diagnostics; failed_at_s } ->
          `Assoc
            [
              ("schemaVersion", `Int Cli_json.schema_version);
              ("status", `Int 500);
              ("state", `String "build_failed");
              ("failedAt", `Float failed_at_s);
              ("diagnostics", `List (List.map Diagnostic.to_yojson diagnostics));
            ]
      | Worker_crashed { generation; exit_status; stderr_tail } ->
          `Assoc
            [
              ("schemaVersion", `Int Cli_json.schema_version);
              ("status", `Int 500);
              ("state", `String "worker_crashed");
              ("generation", `Int generation);
              ("exitStatus", `String exit_status);
              ("stderrTail", `String stderr_tail);
            ]
      | Starting ->
          `Assoc
            [
              ("schemaVersion", `Int Cli_json.schema_version);
              ("status", `Int 503);
              ("state", `String "starting");
            ]
      | Swapping { previous_generation; next_generation } ->
          `Assoc
            [
              ("schemaVersion", `Int Cli_json.schema_version);
              ("status", `Int 503);
              ("state", `String "swapping");
              ( "previousGeneration",
                match previous_generation with
                | Some g -> `Int g
                | None -> `Null );
              ("nextGeneration", `Int next_generation);
            ]
      | Healthy { generation; pid; socket_path } ->
          `Assoc
            [
              ("schemaVersion", `Int Cli_json.schema_version);
              ("status", `Int 200);
              ("state", `String "healthy");
              ("generation", `Int generation);
              ("pid", `Int pid);
              ( "socketPath",
                match socket_path with Some p -> `String p | None -> `Null );
            ]
    in
    Yojson.Safe.to_string payload
end

(* Suspended thunk Eio adapter for Dune_rpc.V1.Where and Dune_rpc.V1.Client *)
module Eio_fiber = struct
  type 'a t = unit -> 'a

  let return x () = x

  module O = struct
    let ( let* ) m f () = f (m ()) ()
    let ( let+ ) m f () = f (m ())
  end

  let fork_and_join_unit (f : unit -> unit t) (g : unit -> 'a t) : 'a t =
   fun () ->
    let result = ref None in
    Eio.Fiber.both (fun () -> f () ()) (fun () -> result := Some (g () ()));
    Option.get !result

  let parallel_iter (next : unit -> 'a option t) ~(f : 'a -> unit t) : unit t =
   fun () ->
    Eio.Switch.run @@ fun sw ->
    let rec loop () =
      match next () () with
      | None -> ()
      | Some item ->
          Eio.Fiber.fork ~sw (fun () -> f item ());
          loop ()
    in
    loop ()

  let finalize (f : unit -> 'a t) ~(finally : unit -> unit t) : 'a t =
   fun () -> Fun.protect ~finally:(fun () -> finally () ()) (fun () -> f () ())

  let collect_errors (f : unit -> 'a t) : ('a, exn list) result t =
   fun () ->
    try Ok (f () ()) with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | exn -> Error [ exn ]

  module Ivar = struct
    type 'a t = 'a Eio.Promise.t * 'a Eio.Promise.u

    let create () = Eio.Promise.create ()
    let read (p, _) () = Eio.Promise.await p

    let fill (p, u) v () =
      if not (Eio.Promise.is_resolved p) then Eio.Promise.resolve u v
  end
end

module Eio_chan = struct
  type t = {
    flow : [ `Generic | `Unix ] Eio.Net.stream_socket_ty Eio.Resource.t;
    reader : Eio.Buf_read.t;
    write_mutex : Eio.Mutex.t;
    mutable closed : bool;
  }

  let create flow =
    {
      flow;
      reader = Eio.Buf_read.of_flow ~max_size:(16 * 1024 * 1024) flow;
      write_mutex = Eio.Mutex.create ();
      closed = false;
    }

  let read_one_csexp (reader : Eio.Buf_read.t) : Csexp.t option =
    let open Csexp.Parser in
    let lexer = Lexer.create () in
    let rec loop stack started =
      match Eio.Buf_read.any_char reader with
      | exception End_of_file ->
          if not started then None
          else raise (Parse_error premature_end_of_input)
      | ch -> (
          let stack =
            match Lexer.feed lexer ch with
            | Atom atom_len ->
                let atom = Eio.Buf_read.take atom_len reader in
                Stack.add_atom atom stack
            | (Await | Lparen | Rparen) as tok -> Stack.add_token tok stack
          in
          match stack with
          | Stack.Sexp (sexp, Stack.Empty) -> Some sexp
          | _ -> loop stack true)
    in
    try loop Stack.Empty false with Parse_error _ | End_of_file -> None

  let read t () =
    if t.closed then None
    else
      try read_one_csexp t.reader with
      | Eio.Cancel.Cancelled _ as exn -> raise exn
      | _ -> None

  let write t sexps () =
    if not t.closed then (
      let buf = Buffer.create 256 in
      List.iter (Csexp.to_buffer buf) sexps;
      let payload = Buffer.contents buf in
      Eio.Mutex.lock t.write_mutex;
      Fun.protect
        ~finally:(fun () -> Eio.Mutex.unlock t.write_mutex)
        (fun () -> Eio.Flow.copy_string payload t.flow))

  let close t () =
    if not t.closed then (
      t.closed <- true;
      try Eio.Flow.close t.flow with _ -> ())
end

module Dune_where =
  Dune_rpc.V1.Where.Make
    (Eio_fiber)
    (struct
      let read_file path () =
        try
          let ic = open_in_bin path in
          Fun.protect
            ~finally:(fun () -> close_in_noerr ic)
            (fun () ->
              let len = in_channel_length ic in
              Ok (really_input_string ic len))
        with exn -> Error exn

      let analyze_path path () =
        try
          match (Unix.stat path).st_kind with
          | Unix.S_SOCK -> Ok `Unix_socket
          | Unix.S_REG -> Ok `Normal_file
          | _ -> Ok `Other
        with exn -> Error exn
    end)

module Dune_client = Dune_rpc.V1.Client.Make (Eio_fiber) (Eio_chan)

let convert_dune_diagnostic ~dune_root (d : Dune_rpc.V1.Diagnostic.t) :
    Diagnostic.t =
  let module D = Dune_rpc.V1.Diagnostic in
  let severity =
    match D.severity d with
    | Some D.Warning -> Diagnostic.Warning
    | Some D.Error | None -> Diagnostic.Error
  in
  let loc =
    match D.loc d with
    | None -> None
    | Some l ->
        let s = Dune_rpc.V1.Loc.start l in
        let e = Dune_rpc.V1.Loc.stop l in
        Some
          {
            Diagnostic.path = normalize_source_path ~dune_root s.pos_fname;
            start_line = s.pos_lnum;
            start_col = max 0 (s.pos_cnum - s.pos_bol);
            stop_line = e.pos_lnum;
            stop_col = max 0 (e.pos_cnum - e.pos_bol);
          }
  in
  let message = String.trim (Format.asprintf "%a" Pp.to_fmt (D.message d)) in
  let related =
    List.map
      (fun rel ->
        let rl = D.Related.loc rel in
        let rs = Dune_rpc.V1.Loc.start rl in
        let rmsg =
          String.trim (Format.asprintf "%a" Pp.to_fmt (D.Related.message rel))
        in
        Printf.sprintf "%s:%d: %s"
          (normalize_source_path ~dune_root rs.pos_fname)
          rs.pos_lnum rmsg)
      (D.related d)
  in
  { Diagnostic.id = D.Id.hash (D.id d); severity; loc; message; related }

let emit_json_event ~(enabled : bool) (fields : (string * Yojson.Safe.t) list) =
  if enabled then (
    let json = `Assoc (fields @ [ ("tsMs", `Float (now_ms ())) ]) in
    prerr_endline (Yojson.Safe.to_string json);
    flush stderr)

let rec mkdir_p mode path =
  if String.equal path "" || String.equal path "." || String.equal path "/" then
    ()
  else if Sys.file_exists path then ()
  else (
    mkdir_p mode (Filename.dirname path);
    try Unix.mkdir path mode with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

let resolve_socket_dir ~app_root (requested : string) : string =
  let base =
    let trimmed = String.trim requested in
    if String.equal trimmed "" then Filename.concat app_root "storage/dev"
    else if Filename.is_relative trimmed then Filename.concat app_root trimmed
    else trimmed
  in
  let probe = Filename.concat base "worker-9999.sock" in
  if String.length probe <= 92 then (
    mkdir_p 0o700 base;
    (try Unix.chmod base 0o700 with Unix.Unix_error _ -> ());
    base)
  else
    let tmp =
      match Sys.getenv_opt "TMPDIR" with
      | Some d when String.length (String.trim d) > 0 ->
          let clean = String.trim d in
          if Filename.check_suffix clean "/" && String.length clean > 1 then
            String.sub clean 0 (String.length clean - 1)
          else clean
      | _ -> "/tmp"
    in
    let hash8 =
      String.sub Digestif.SHA256.(digest_string app_root |> to_hex) 0 8
    in
    let fallback = Filename.concat tmp ("cmv-" ^ hash8) in
    mkdir_p 0o700 fallback;
    (try Unix.chmod fallback 0o700 with Unix.Unix_error _ -> ());
    fallback

let run_capture_first_line cmd =
  try
    let ic = Unix.open_process_in cmd in
    let line =
      try Some (String.trim (input_line ic)) with End_of_file -> None
    in
    let _ = Unix.close_process_in ic in
    line
  with _ -> None

let rec collect_build_stublib_dirs dir acc =
  if not (Sys.file_exists dir) then acc
  else
    match Sys.readdir dir with
    | exception _ -> acc
    | entries ->
        let has_dll =
          Array.exists
            (fun name ->
              String.starts_with ~prefix:"dll" name
              && (Filename.check_suffix name ".so"
                 || Filename.check_suffix name ".dylib"))
            entries
        in
        let acc = if has_dll then dir :: acc else acc in
        Array.fold_left
          (fun a name ->
            let full = Filename.concat dir name in
            match (Unix.lstat full).st_kind with
            | Unix.S_DIR -> collect_build_stublib_dirs full a
            | _ -> a
            | exception _ -> a)
          acc entries

let resolve_stublibs_path ~dune_root () : string =
  let existing =
    match Sys.getenv_opt "CAML_LD_LIBRARY_PATH" with
    | Some s when String.length (String.trim s) > 0 ->
        String.split_on_char ':' s |> List.filter (fun p -> p <> "")
    | _ -> []
  in
  let opam_stublibs =
    match Sys.getenv_opt "OPAM_SWITCH_PREFIX" with
    | Some prefix when String.length (String.trim prefix) > 0 ->
        let cand = Filename.concat (String.trim prefix) "lib/stublibs" in
        if Sys.file_exists cand then [ cand ] else []
    | _ -> (
        match run_capture_first_line "opam var stublibs 2>/dev/null" with
        | Some s when s <> "" && Sys.file_exists s -> [ s ]
        | _ -> [])
  in
  let local_build_dirs =
    collect_build_stublib_dirs (Filename.concat dune_root "_build/default") []
  in
  let dedup dirs =
    List.fold_left
      (fun acc d -> if List.mem d acc then acc else acc @ [ d ])
      [] dirs
  in
  String.concat ":" (dedup (existing @ opam_stublibs @ local_build_dirs))

let resolve_ocamlrun () : string option =
  match Sys.getenv_opt "OPAM_SWITCH_PREFIX" with
  | Some prefix when String.length (String.trim prefix) > 0 ->
      let cand = Filename.concat (String.trim prefix) "bin/ocamlrun" in
      if Sys.file_exists cand then Some cand else None
  | _ -> (
      match run_capture_first_line "opam var bin 2>/dev/null" with
      | Some b when b <> "" ->
          let cand = Filename.concat b "ocamlrun" in
          if Sys.file_exists cand then Some cand else None
      | _ -> (
          match run_capture_first_line "command -v ocamlrun 2>/dev/null" with
          | Some s when s <> "" && Sys.file_exists s -> Some s
          | _ -> None))

let sample_rss_kb (pid : int) : int option =
  match
    run_capture_first_line (Printf.sprintf "ps -o rss= -p %d 2>/dev/null" pid)
  with
  | Some s -> int_of_string_opt (String.trim s)
  | None -> None

let rng_mutex = Mutex.create ()
let rng_ready = Atomic.make false

let ensure_rng () =
  if not (Atomic.get rng_ready) then (
    Mutex.lock rng_mutex;
    Fun.protect
      ~finally:(fun () -> Mutex.unlock rng_mutex)
      (fun () ->
        if not (Atomic.get rng_ready) then (
          Mirage_crypto_rng_unix.use_default ();
          Atomic.set rng_ready true)))

let resolve_bind_addr host =
  let trimmed = String.trim host in
  let len = String.length trimmed in
  let bare =
    if len >= 2 && trimmed.[0] = '[' && trimmed.[len - 1] = ']' then
      String.sub trimmed 1 (len - 2)
    else trimmed
  in
  if String.equal bare "" then
    Error
      "HOST cannot be empty; pass 127.0.0.1, localhost, or a valid IP literal."
  else if String.equal (String.lowercase_ascii bare) "localhost" then
    Ok Unix.inet_addr_loopback
  else if String.equal bare "::1" then Ok Unix.inet6_addr_loopback
  else if String.equal bare "::" then Ok Unix.inet6_addr_any
  else
    match Unix.inet_addr_of_string bare with
    | addr -> Ok addr
    | exception Failure _ ->
        Error
          (Printf.sprintf
             "Invalid bind host %S; expected localhost or an IPv4/IPv6 literal."
             host)

let generate_hex_app_key () =
  ensure_rng ();
  let bytes = Mirage_crypto_rng.generate 32 in
  let buf = Buffer.create 64 in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    bytes;
  Buffer.contents buf

let dotenv_has_app_key path =
  if not (Sys.file_exists path && not (Sys.is_directory path)) then false
  else
    try
      let ic = open_in_bin path in
      let content =
        Fun.protect
          ~finally:(fun () -> close_in_noerr ic)
          (fun () ->
            let len = in_channel_length ic in
            really_input_string ic len)
      in
      match Camavel.Dotenv.parse_string content with
      | Ok pairs -> (
          match List.assoc_opt "APP_KEY" pairs with
          | Some v when String.length (String.trim v) > 0 -> true
          | _ -> false)
      | Error _ -> false
    with _ -> false

let native_env_overrides () =
  let res = Native_env.detect () in
  let base =
    Unix.environment () |> Array.to_list
    |> List.filter_map (fun entry ->
        match String.index_opt entry '=' with
        | None -> None
        | Some i ->
            Some
              ( String.sub entry 0 i,
                String.sub entry (i + 1) (String.length entry - i - 1) ))
  in
  let merged = Native_env.apply_to_env res base in
  let keys = [ "LIBRARY_PATH"; "PKG_CONFIG_PATH"; "C_INCLUDE_PATH"; "PATH" ] in
  List.filter_map
    (fun k -> Option.map (fun v -> (k, Some v)) (List.assoc_opt k merged))
    keys

type live_worker = {
  generation : int;
  pid : int;
  proc : Eio_unix.Process.ty Eio.Resource.t;
  socket_path : string option;
  exited_p : Eio.Process.exit_status Eio.Promise.t;
  stderr_lines : string Queue.t;
  stderr_mutex : Eio.Mutex.t;
  retired : bool Atomic.t;
}

let format_exit_status = function
  | `Exited code -> Printf.sprintf "exited(%d)" code
  | `Signaled sig_num -> Printf.sprintf "signaled(%d)" sig_num

let snapshot_stderr_tail (w : live_worker) : string =
  Eio.Mutex.use_ro w.stderr_mutex (fun () ->
      let items = List.of_seq (Queue.to_seq w.stderr_lines) in
      String.concat "\n" items)

module Sse_hub = struct
  type subscriber = { id : int; stream : string Eio.Stream.t }

  type t = {
    mutex : Eio.Mutex.t;
    mutable next_id : int;
    mutable subs : subscriber list;
    mutable closed : bool;
  }

  let create () =
    { mutex = Eio.Mutex.create (); next_id = 1; subs = []; closed = false }

  let subscribe t =
    Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
        if t.closed then None
        else
          let id = t.next_id in
          t.next_id <- id + 1;
          let stream = Eio.Stream.create 32 in
          t.subs <- { id; stream } :: t.subs;
          Some (id, stream))

  let unsubscribe t id =
    Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
        t.subs <- List.filter (fun s -> s.id <> id) t.subs)

  let broadcast t ~event ~data =
    let frame = Printf.sprintf "event: %s\ndata: %s\n\n" event data in
    let streams =
      Eio.Mutex.use_ro t.mutex (fun () -> List.map (fun s -> s.stream) t.subs)
    in
    List.iter
      (fun st -> if Eio.Stream.length st < 28 then Eio.Stream.add st frame)
      streams

  let close_all t =
    let streams =
      Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
          t.closed <- true;
          let s = List.map (fun sub -> sub.stream) t.subs in
          t.subs <- [];
          s)
    in
    List.iter (fun st -> Eio.Stream.add st "") streams
end

let wants_json_response (req : Http.Request.t) : bool =
  let is_inertia =
    match Http.Request.header req "X-Inertia" with
    | Some v -> String.equal (String.lowercase_ascii (String.trim v)) "true"
    | None -> false
  in
  if is_inertia then true
  else if String.starts_with ~prefix:"/api/" (Http.Request.path req) then true
  else
    match Http.Request.header req "Accept" with
    | None -> false
    | Some accept ->
        let low = String.lowercase_ascii accept in
        let contains sub =
          let slen = String.length sub in
          let len = String.length low in
          let rec scan i =
            if i + slen > len then false
            else if String.sub low i slen = sub then true
            else scan (i + 1)
          in
          scan 0
        in
        contains "application/json" && not (contains "text/html")

let strip_cr s =
  let len = String.length s in
  if len > 0 && s.[len - 1] = '\r' then String.sub s 0 (len - 1) else s

let read_chunked_body (reader : Eio.Buf_read.t) : string =
  let buf = Buffer.create 4096 in
  let rec loop () =
    let size_line = strip_cr (Eio.Buf_read.line reader) in
    let hex_part =
      match String.index_opt size_line ';' with
      | Some idx -> String.trim (String.sub size_line 0 idx)
      | None -> String.trim size_line
    in
    let chunk_len =
      match int_of_string_opt ("0x" ^ hex_part) with
      | Some n when n >= 0 -> n
      | _ -> 0
    in
    if chunk_len = 0 then (
      let rec drain_trailers () =
        let tr = strip_cr (Eio.Buf_read.line reader) in
        if tr <> "" then drain_trailers ()
      in
      drain_trailers ();
      Buffer.contents buf)
    else
      let chunk = Eio.Buf_read.take chunk_len reader in
      Buffer.add_string buf chunk;
      let _crlf = Eio.Buf_read.line reader in
      loop ()
  in
  loop ()

let has_unsafe_header_wire_chars s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else
      let c = Char.code s.[i] in
      if c = 0x00 || c = 0x0d || c = 0x0a || c = 0x7f || (c < 0x20 && c <> 0x09)
      then true
      else loop (i + 1)
  in
  loop 0

let forward_over_unix_socket ~net ~(socket_path : string) ~(meth_s : string)
    ~(raw_target : string) ~(req_headers : (string * string) list)
    ~(body_bytes : string) : (Http.Response.t, exn) result =
  try
    if
      has_unsafe_header_wire_chars meth_s
      || has_unsafe_header_wire_chars raw_target
    then invalid_arg "Camavel_cli.Dev_supervisor: unsafe request line bytes";
    Eio.Switch.run @@ fun hop_sw ->
    let flow = Eio.Net.connect ~sw:hop_sw net (`Unix socket_path) in
    let req_buf = Buffer.create (256 + String.length body_bytes) in
    Buffer.add_string req_buf
      (Printf.sprintf "%s %s HTTP/1.1\r\n" meth_s raw_target);
    let has_host = ref false in
    List.iter
      (fun (k, v) ->
        if has_unsafe_header_wire_chars k || has_unsafe_header_wire_chars v then
          invalid_arg "Camavel_cli.Dev_supervisor: unsafe header wire bytes";
        let kl = String.lowercase_ascii k in
        if kl = "host" then has_host := true;
        if
          kl <> "connection" && kl <> "transfer-encoding"
          && kl <> "content-length"
        then Buffer.add_string req_buf (Printf.sprintf "%s: %s\r\n" k v))
      req_headers;
    if not !has_host then Buffer.add_string req_buf "Host: localhost\r\n";
    if
      String.length body_bytes > 0
      || meth_s = "POST" || meth_s = "PUT" || meth_s = "PATCH"
    then
      Buffer.add_string req_buf
        (Printf.sprintf "Content-Length: %d\r\n" (String.length body_bytes));
    Buffer.add_string req_buf "Connection: close\r\n\r\n";
    Buffer.add_string req_buf body_bytes;
    Eio.Flow.copy_string (Buffer.contents req_buf) flow;
    let reader = Eio.Buf_read.of_flow ~max_size:(32 * 1024 * 1024) flow in
    let status_line = strip_cr (Eio.Buf_read.line reader) in
    let status_code =
      match String.split_on_char ' ' status_line with
      | _http :: code_s :: _ ->
          Option.value (int_of_string_opt code_s) ~default:502
      | _ -> 502
    in
    let resp_headers_rev = ref [] in
    let content_length = ref None in
    let is_chunked = ref false in
    let rec read_headers () =
      let line = strip_cr (Eio.Buf_read.line reader) in
      if line <> "" then (
        (match String.index_opt line ':' with
        | None -> ()
        | Some idx ->
            let name = String.trim (String.sub line 0 idx) in
            let value =
              String.trim
                (String.sub line (idx + 1) (String.length line - idx - 1))
            in
            let low = String.lowercase_ascii name in
            if
              low = "transfer-encoding"
              && String.lowercase_ascii value = "chunked"
            then is_chunked := true
            else if low = "content-length" then (
              content_length := int_of_string_opt value;
              resp_headers_rev := (name, value) :: !resp_headers_rev)
            else if low <> "connection" && low <> "transfer-encoding" then
              resp_headers_rev := (name, value) :: !resp_headers_rev);
        read_headers ())
    in
    read_headers ();
    let resp_body =
      if meth_s = "HEAD" || status_code = 204 || status_code = 304 then ""
      else if !is_chunked then read_chunked_body reader
      else
        match !content_length with
        | Some n when n >= 0 -> Eio.Buf_read.take n reader
        | _ -> Eio.Buf_read.take_all reader
    in
    let parsed_headers = List.rev !resp_headers_rev in
    (* RFC 9112 section 6.3: Transfer-Encoding overrides Content-Length. The
       worker framing is already decoded, so never forward a conflicting
       Content-Length alongside a de-chunked body. *)
    let parsed_headers =
      if !is_chunked then
        List.filter
          (fun (name, _) ->
            not (String.equal (String.lowercase_ascii name) "content-length"))
          parsed_headers
      else parsed_headers
    in
    let headers = Http.Headers.of_list parsed_headers in
    Ok (Http.Response.make ~headers status_code (Http.Body.String resp_body))
  with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | exn -> Error exn

let connect_dune_where ~sw ~net (where : Dune_rpc.V1.Where.t) =
  match where with
  | `Unix path -> Eio.Net.connect ~sw net (`Unix path)
  | `Ip (`Host host, `Port port) ->
      let ip =
        if host = "127.0.0.1" || host = "localhost" then
          Eio.Net.Ipaddr.V4.loopback
        else Unix.inet_addr_of_string host |> Eio_unix.Net.Ipaddr.of_unix
      in
      Eio.Net.connect ~sw net (`Tcp (ip, port))

type build_signal =
  | Signal_none
  | Signal_failed of Diagnostic.t list
  | Signal_ready of { seq : int; build_ms : float }

let run_direct_csexp_fallback ~sw ~net ~clock ~(where : Dune_rpc.V1.Where.t)
    ~(stop_p : unit Eio.Promise.t) ~(on_in_progress : int -> int -> int -> unit)
    ~(on_failed : Diagnostic.t list -> unit) ~(on_success : unit -> unit) =
  let flow = connect_dune_where ~sw ~net where in
  let chan = Eio_chan.create flow in
  let send_packet sexp = Eio_chan.write chan [ sexp ] () in
  let open Csexp in
  send_packet
    (List
       [
         Atom "request";
         List [ Atom "initialize" ];
         List
           [
             List [ Atom "dune_version"; List [ Atom "3"; Atom "25" ] ];
             List [ Atom "protocol_version"; Atom "0" ];
             List [ Atom "id"; Atom "camavel-csexp-fallback" ];
           ];
       ]);
  let _init_resp = Eio_chan.read chan () in
  send_packet
    (List
       [
         Atom "request";
         List [ Atom "version_menu" ];
         List
           [
             List
               [
                 Atom "version_menu";
                 List
                   [
                     List [ Atom "poll/progress"; Atom "1" ];
                     List [ Atom "diagnostics"; Atom "1" ];
                   ];
               ];
           ];
       ]);
  let _menu_resp = Eio_chan.read chan () in
  let seq_id = ref 0 in
  let rec poll_loop () =
    if Eio.Promise.is_resolved stop_p then Eio_chan.close chan ()
    else (
      incr seq_id;
      send_packet
        (List
           [
             Atom "request";
             List [ Atom "poll"; Atom (string_of_int !seq_id) ];
             List
               [
                 List [ Atom "sub"; Atom "progress" ];
                 List [ Atom "id"; Atom "p1" ];
               ];
           ]);
      match Eio_chan.read chan () with
      | None -> ()
      | Some sexp ->
          let raw = Csexp.to_string sexp in
          if String.contains raw 'I' && raw <> "" then on_in_progress 0 1 0;
          let contains_pat pat =
            let plen = String.length pat in
            let rlen = String.length raw in
            let rec has i =
              i + plen <= rlen && (String.sub raw i plen = pat || has (i + 1))
            in
            has 0
          in
          if contains_pat "7:Success" then on_success ()
          else if contains_pat "6:Failed" then on_failed [];
          Eio.Time.sleep clock 0.05;
          poll_loop ())
  in
  poll_loop ()

let run ~sw:_ ~env ~(config : config) : unit =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let clock = (env#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let net = (env#net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t) in
  let proc_mgr = env#process_mgr in
  let fs = env#fs in
  let dune_root = config.dune_root in
  let app_root = config.app_root in
  let build_dir = Filename.concat dune_root "_build" in
  let socket_dir = resolve_socket_dir ~app_root config.socket_dir in
  let stublibs_path = resolve_stublibs_path ~dune_root () in
  let ocamlrun_bin = resolve_ocamlrun () in
  let native_overrides = native_env_overrides () in
  let dotenv_path_opt =
    let cand1 = Filename.concat app_root ".env" in
    let cand2 = Filename.concat dune_root ".env" in
    if Sys.file_exists cand1 then Some cand1
    else if Sys.file_exists cand2 then Some cand2
    else None
  in
  let session_dev_app_key =
    let has_env_key =
      match Sys.getenv_opt "APP_KEY" with
      | Some v when String.length (String.trim v) > 0 -> true
      | _ -> false
    in
    let has_dotenv_key =
      match dotenv_path_opt with
      | Some p -> dotenv_has_app_key p
      | None -> false
    in
    if has_env_key || has_dotenv_key then None
    else Some (generate_hex_app_key ())
  in
  let rpc_backend =
    match Sys.getenv_opt "CAMAVEL_RPC_BACKEND" with
    | Some "csexp-fallback" -> Direct_csexp_fallback
    | _ -> Dune_rpc_v1
  in
  emit_json_event ~enabled:config.json_events
    [
      ("event", `String "supervisor_started");
      ("mode", `String (mode_to_string config.mode));
      ("frontend", `String (Project_context.frontend_to_string config.frontend));
      ( "extraWatchTargets",
        `List (List.map (fun s -> `String s) config.extra_watch_targets) );
      ("rpcBackend", `String (rpc_backend_to_string rpc_backend));
      ("host", `String config.host);
      ("port", `Int config.port);
      ("vitePort", `Int config.vite_port);
      ("socketDir", `String socket_dir);
      ("duneRoot", `String dune_root);
      ("appRoot", `String app_root);
      ("ocamlrun", match ocamlrun_bin with Some p -> `String p | None -> `Null);
    ];

  let clean_stale_sockets () =
    try
      Array.iter
        (fun name ->
          if
            (String.starts_with ~prefix:"worker-" name
            || String.starts_with ~prefix:"w-" name)
            && Filename.check_suffix name ".sock"
          then try Unix.unlink (Filename.concat socket_dir name) with _ -> ())
        (Sys.readdir socket_dir)
    with _ -> ()
  in
  clean_stale_sockets ();

  let stop_p, stop_u = Eio.Promise.create () in
  let stop_flag = Atomic.make false in
  let sig_r, sig_w = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock sig_w;
  let prev_sigterm =
    Sys.signal Sys.sigterm
      (Sys.Signal_handle
         (fun _ ->
           Atomic.set stop_flag true;
           try ignore (Unix.single_write_substring sig_w "x" 0 1) with _ -> ()))
  in
  let prev_sigint =
    Sys.signal Sys.sigint
      (Sys.Signal_handle
         (fun _ ->
           Atomic.set stop_flag true;
           try ignore (Unix.single_write_substring sig_w "x" 0 1) with _ -> ()))
  in

  let state_mutex = Eio.Mutex.create () in
  let state_cond = Eio.Condition.create () in
  let current_state = ref Starting in
  let active_worker : live_worker option ref = ref None in
  let retiring_workers : live_worker list ref = ref [] in
  let sse_hub = Sse_hub.create () in

  let build_mutex = Eio.Mutex.create () in
  let build_cond = Eio.Condition.create () in
  let latest_signal = ref Signal_none in
  let build_seq = ref 0 in
  let next_worker_gen = ref 0 in

  let direct_tcp_fd =
    match config.mode with
    | Proxy_unix_fd -> None
    | Direct_fd ->
        let bind_addr =
          match resolve_bind_addr config.host with
          | Ok addr -> addr
          | Error msg -> invalid_arg ("Camavel_cli.Dev_supervisor: " ^ msg)
        in
        let domain =
          Unix.domain_of_sockaddr (Unix.ADDR_INET (bind_addr, config.port))
        in
        let fd = Unix.socket ~cloexec:true domain Unix.SOCK_STREAM 0 in
        Unix.setsockopt fd Unix.SO_REUSEADDR true;
        Unix.bind fd (Unix.ADDR_INET (bind_addr, config.port));
        Unix.listen fd 128;
        Some fd
  in

  let direct_overlay_cancel : (unit -> unit) option ref = ref None in
  let stop_direct_overlay () =
    match !direct_overlay_cancel with
    | None -> ()
    | Some cancel ->
        direct_overlay_cancel := None;
        cancel ()
  in
  let start_direct_overlay ~sup_sw =
    match direct_tcp_fd with
    | None -> ()
    | Some tcp_fd ->
        if Option.is_none !direct_overlay_cancel then (
          let ov_stop_p, ov_stop_u = Eio.Promise.create () in
          direct_overlay_cancel :=
            Some
              (fun () ->
                if not (Eio.Promise.is_resolved ov_stop_p) then
                  Eio.Promise.resolve ov_stop_u ());
          Eio.Fiber.fork ~sw:sup_sw (fun () ->
              try
                Eio.Switch.run @@ fun ov_sw ->
                let eio_env =
                  object
                    method net = net
                    method clock = clock
                  end
                in
                let ov_cfg =
                  { Http.Server.Config.default with shutdown_drain_s = 0.2 }
                in
                Http.Server.serve ~sw:ov_sw ~env:eio_env ~config:ov_cfg
                  ~bind:(`Inherited_fd tcp_fd) ~stop:ov_stop_p (fun req ->
                    let st =
                      Eio.Mutex.use_ro state_mutex (fun () -> !current_state)
                    in
                    if wants_json_response req then
                      let headers =
                        Http.Headers.of_list
                          [
                            ("Content-Type", "application/json; charset=utf-8");
                            ("Cache-Control", "no-store");
                          ]
                      in
                      Http.Response.make ~headers
                        Http.Status.internal_server_error
                        (Http.Body.String (Overlay.render_json st))
                    else
                      let headers =
                        Http.Headers.of_list
                          [
                            ("Content-Type", "text/html; charset=utf-8");
                            ("Cache-Control", "no-store");
                          ]
                      in
                      Http.Response.make ~headers
                        Http.Status.internal_server_error
                        (Http.Body.String
                           (Overlay.render_html_with_root ~base_dir:dune_root st)))
              with
              | Eio.Cancel.Cancelled _ as exn -> raise exn
              | _ -> ()))
  in

  let retire_worker (w : live_worker) : float =
    if Atomic.compare_and_set w.retired false true then (
      Eio.Mutex.use_rw ~protect:true state_mutex (fun () ->
          retiring_workers := w :: !retiring_workers);
      let t0 = now_ms () in
      (try Eio.Process.signal w.proc Sys.sigterm with _ -> ());
      let escalated = ref false in
      (match
         Eio.Time.with_timeout clock config.drain_timeout_s (fun () ->
             ignore (Eio.Promise.await w.exited_p);
             Ok ())
       with
      | Ok () -> ()
      | Error `Timeout -> (
          escalated := true;
          (try Eio.Process.signal w.proc Sys.sigkill with _ -> ());
          try ignore (Eio.Promise.await w.exited_p) with _ -> ()));
      let drain_ms = max 0.0 (now_ms () -. t0) in
      Option.iter
        (fun sp -> try Unix.unlink sp with Unix.Unix_error _ -> ())
        w.socket_path;
      Eio.Mutex.use_rw ~protect:true state_mutex (fun () ->
          retiring_workers :=
            List.filter
              (fun r -> r.generation <> w.generation)
              !retiring_workers);
      emit_json_event ~enabled:config.json_events
        [
          ("event", `String "worker_drained");
          ("generation", `Int w.generation);
          ("pid", `Int w.pid);
          ("drainMs", `Float drain_ms);
          ("escalated", `Bool !escalated);
        ];
      drain_ms)
    else 0.0
  in

  Fun.protect
    ~finally:(fun () ->
      Sys.set_signal Sys.sigterm prev_sigterm;
      Sys.set_signal Sys.sigint prev_sigint;
      (try Unix.close sig_r with _ -> ());
      (try Unix.close sig_w with _ -> ());
      Option.iter (fun fd -> try Unix.close fd with _ -> ()) direct_tcp_fd;
      clean_stale_sockets ())
    (fun () ->
      Eio.Switch.run @@ fun sup_sw ->
      Eio.Fiber.fork_daemon ~sw:sup_sw (fun () ->
          let rec wait_sig () =
            if Atomic.get stop_flag || Eio.Promise.is_resolved stop_p then ()
            else
              match
                Eio.Time.with_timeout clock 0.05 (fun () ->
                    Eio_unix.await_readable sig_r;
                    Ok ())
              with
              | Ok () -> ()
              | Error `Timeout -> wait_sig ()
          in
          wait_sig ();
          if not (Eio.Promise.is_resolved stop_p) then
            Eio.Promise.resolve stop_u ();
          Sse_hub.close_all sse_hub;
          Eio.Condition.broadcast state_cond;
          Eio.Condition.broadcast build_cond;
          `Stop_daemon);

      let warn_vite ~event fields message =
        prerr_endline ("camavel dev: " ^ message);
        emit_json_event ~enabled:config.json_events
          ((("event", `String event) :: fields)
          @ [ ("message", `String message) ])
      in

      (* Optional Vite companion process *)
      let vite_proc =
        if not config.vite_enabled then None
        else
          let vite_bin = Filename.concat app_root "node_modules/.bin/vite" in
          if not (Sys.file_exists vite_bin) then (
            warn_vite ~event:"vite_unavailable" []
              "Vite is not installed (node_modules/.bin/vite is missing), so \
               frontend assets will not hot-reload. Run npm install and \
               restart camavel dev. The backend continues without Vite.";
            None)
          else
            let dev_null = Unix.openfile "/dev/null" [ Unix.O_WRONLY ] 0o644 in
            let null_sink =
              Eio_unix.Fd.of_unix ~sw:sup_sw ~close_unix:true dev_null
            in
            let vite_cwd = Eio.Path.(fs / app_root) in
            let vite_env =
              Eio.Process.Env.override native_overrides
                (Eio.Process.environment proc_mgr)
            in
            let p =
              Eio_unix.Process.spawn_unix ~sw:sup_sw proc_mgr ~cwd:vite_cwd
                ~env:vite_env
                ~fds:
                  [
                    (0, Eio_unix.Fd.stdin, `Preserve_blocking);
                    (1, null_sink, `Preserve_blocking);
                    (2, null_sink, `Preserve_blocking);
                  ]
                ~executable:vite_bin
                [
                  vite_bin;
                  "--host";
                  "127.0.0.1";
                  "--port";
                  string_of_int config.vite_port;
                  "--strictPort";
                ]
            in
            Eio_unix.Fd.close null_sink;
            emit_json_event ~enabled:config.json_events
              [
                ("event", `String "vite_started");
                ("pid", `Int (Eio.Process.pid p));
                ("port", `Int config.vite_port);
              ];
            Eio.Fiber.fork_daemon ~sw:sup_sw (fun () ->
                let status = Eio.Process.await p in
                if not (Atomic.get stop_flag || Eio.Promise.is_resolved stop_p)
                then
                  warn_vite ~event:"vite_exited"
                    [ ("port", `Int config.vite_port) ]
                    (Format.asprintf
                       "Vite stopped (%a), so frontend assets are unavailable. \
                        Check that port %d is free, run npx vite to see its \
                        error, and restart camavel dev. The backend continues \
                        without Vite."
                       Eio.Process.pp_status status config.vite_port);
                `Stop_daemon);
            Some p
      in

      (* Check whether an external Dune watch RPC server is already active *)
      let existing_where =
        match Dune_where.get ~env:Sys.getenv_opt ~build_dir () with
        | Ok (Some w) -> (
            try
              Eio.Switch.run @@ fun probe_sw ->
              let flow = connect_dune_where ~sw:probe_sw ~net w in
              Eio.Flow.close flow;
              Some w
            with _ -> None)
        | _ -> None
      in

      let dune_proc =
        match existing_where with
        | Some _ ->
            prerr_endline
              "camavel dev: attached to an existing dune build --watch session.";
            None
        | None ->
            let dev_null = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0o600 in
            let null_fd =
              Eio_unix.Fd.of_unix ~sw:sup_sw ~close_unix:true dev_null
            in
            let exclusion_flags =
              List.concat_map
                (fun pat -> [ "--watch-exclusions"; pat ])
                watch_exclusions
            in
            let dune_args =
              [ "dune"; "build"; "--watch"; "--terminal-persistence=preserve" ]
              @ exclusion_flags
              @ (config.worker_target :: config.extra_watch_targets)
            in
            let dune_cwd = Eio.Path.(fs / dune_root) in
            let dune_env =
              Eio.Process.Env.override native_overrides
                (Eio.Process.environment proc_mgr)
            in
            let p =
              Eio_unix.Process.spawn_unix ~sw:sup_sw proc_mgr ~cwd:dune_cwd
                ~env:dune_env
                ~fds:
                  [
                    (0, null_fd, `Preserve_blocking);
                    (1, null_fd, `Preserve_blocking);
                    (2, null_fd, `Preserve_blocking);
                  ]
                dune_args
            in
            Eio_unix.Fd.close null_fd;
            Some p
      in

      (* Dune RPC watcher fiber *)
      Eio.Fiber.fork ~sw:sup_sw (fun () ->
          let rec wait_for_rpc deadline =
            if Eio.Promise.is_resolved stop_p then None
            else
              match Dune_where.get ~env:Sys.getenv_opt ~build_dir () with
              | Ok (Some w) -> (
                  try
                    Eio.Switch.run @@ fun test_sw ->
                    let f = connect_dune_where ~sw:test_sw ~net w in
                    Eio.Flow.close f;
                    Some w
                  with _ ->
                    if Unix.gettimeofday () >= deadline then None
                    else (
                      Eio.Time.sleep clock 0.025;
                      wait_for_rpc deadline))
              | _ ->
                  if Unix.gettimeofday () >= deadline then None
                  else (
                    Eio.Time.sleep clock 0.025;
                    wait_for_rpc deadline)
          in
          match wait_for_rpc (Unix.gettimeofday () +. 15.0) with
          | None ->
              if not (Eio.Promise.is_resolved stop_p) then
                let diag : Diagnostic.t =
                  {
                    id = 0;
                    severity = Diagnostic.Error;
                    loc = None;
                    message =
                      "Timed out waiting for Dune RPC socket at \
                       _build/.rpc/dune. Check whether another non-watch dune \
                       process holds _build/.lock.";
                    related = [];
                  }
                in
                Eio.Mutex.use_rw ~protect:true build_mutex (fun () ->
                    latest_signal := Signal_failed [ diag ];
                    Eio.Condition.broadcast build_cond)
          | Some where -> (
              emit_json_event ~enabled:config.json_events
                [
                  ("event", `String "dune_rpc_connected");
                  ( "where",
                    `String
                      (match where with
                      | `Unix p -> "unix:" ^ p
                      | `Ip (`Host h, `Port pt) ->
                          Printf.sprintf "tcp:%s:%d" h pt) );
                  ("externalDune", `Bool (Option.is_some existing_where));
                ];
              let build_start_ms : float option ref = ref (Some (now_ms ())) in
              let saw_initial = ref false in
              let mark_in_progress complete remaining failed =
                if Option.is_none !build_start_ms then
                  build_start_ms := Some (now_ms ());
                emit_json_event ~enabled:config.json_events
                  [
                    ("event", `String "build_in_progress");
                    ("complete", `Int complete);
                    ("remaining", `Int remaining);
                    ("failed", `Int failed);
                  ]
              in
              let mark_success () =
                let should_fire =
                  (not !saw_initial) || Option.is_some !build_start_ms
                in
                if should_fire then (
                  saw_initial := true;
                  let elapsed =
                    match !build_start_ms with
                    | Some t0 -> max 0.0 (now_ms () -. t0)
                    | None -> 0.0
                  in
                  build_start_ms := None;
                  emit_json_event ~enabled:config.json_events
                    [
                      ("event", `String "build_succeeded");
                      ("buildMs", `Float elapsed);
                    ];
                  Eio.Mutex.use_rw ~protect:true build_mutex (fun () ->
                      incr build_seq;
                      latest_signal :=
                        Signal_ready { seq = !build_seq; build_ms = elapsed };
                      Eio.Condition.broadcast build_cond))
              in
              let mark_failed diags =
                saw_initial := true;
                build_start_ms := Some (now_ms ());
                emit_json_event ~enabled:config.json_events
                  [
                    ("event", `String "build_failed");
                    ("diagnosticCount", `Int (List.length diags));
                    ("diagnostics", `List (List.map Diagnostic.to_yojson diags));
                  ];
                Eio.Mutex.use_rw ~protect:true build_mutex (fun () ->
                    latest_signal := Signal_failed diags;
                    Eio.Condition.broadcast build_cond)
              in
              try
                match rpc_backend with
                | Direct_csexp_fallback ->
                    run_direct_csexp_fallback ~sw:sup_sw ~net ~clock ~where
                      ~stop_p ~on_in_progress:mark_in_progress
                      ~on_failed:mark_failed ~on_success:mark_success
                | Dune_rpc_v1 ->
                    Eio.Switch.run @@ fun rpc_sw ->
                    let flow = connect_dune_where ~sw:rpc_sw ~net where in
                    let chan = Eio_chan.create flow in
                    Eio.Fiber.fork ~sw:rpc_sw (fun () ->
                        Eio.Promise.await stop_p;
                        Eio_chan.close chan ());
                    let init =
                      Dune_rpc.V1.Request.Initialize.create
                        ~id:
                          (Dune_rpc.V1.Request.Id.make
                             (Csexp.Atom "camavel-dev-supervisor"))
                    in
                    Dune_client.connect chan init
                      ~f:(fun client () ->
                        let diag_tbl : (int, Diagnostic.t) Hashtbl.t =
                          Hashtbl.create 16
                        in
                        let diag_mu = Eio.Mutex.create () in
                        let diag_req_opt =
                          match
                            Dune_client.Versioned.prepare_request client
                              Dune_rpc.V1.Request.diagnostics ()
                          with
                          | Ok r -> Some r
                          | Error _ -> None
                        in
                        let fetch_current_diagnostics () =
                          let from_req =
                            match diag_req_opt with
                            | None -> []
                            | Some req -> (
                                match Dune_client.request client req () () with
                                | Ok ds ->
                                    List.map
                                      (convert_dune_diagnostic ~dune_root)
                                      ds
                                | Error _ -> [])
                          in
                          if from_req <> [] then from_req
                          else
                            Eio.Mutex.use_ro diag_mu (fun () ->
                                Hashtbl.to_seq_values diag_tbl |> List.of_seq)
                        in
                        Eio.Fiber.both
                          (fun () ->
                            match
                              Dune_client.poll client Dune_rpc.V1.Sub.diagnostic
                                ()
                            with
                            | Error _ -> ()
                            | Ok stream ->
                                let rec loop_diag () =
                                  if Eio.Promise.is_resolved stop_p then ()
                                  else
                                    match Dune_client.Stream.next stream () with
                                    | None -> ()
                                    | Some events ->
                                        Eio.Mutex.use_rw ~protect:true diag_mu
                                          (fun () ->
                                            List.iter
                                              (function
                                                | Dune_rpc.V1.Diagnostic.Event
                                                  .Add
                                                    d ->
                                                    let cd =
                                                      convert_dune_diagnostic
                                                        ~dune_root d
                                                    in
                                                    Hashtbl.replace diag_tbl
                                                      cd.id cd
                                                | Dune_rpc.V1.Diagnostic.Event
                                                  .Remove
                                                    d ->
                                                    let id =
                                                      Dune_rpc.V1.Diagnostic.Id
                                                      .hash
                                                        (Dune_rpc.V1.Diagnostic
                                                         .id d)
                                                    in
                                                    Hashtbl.remove diag_tbl id)
                                              events);
                                        loop_diag ()
                                in
                                loop_diag ())
                          (fun () ->
                            match
                              Dune_client.poll client Dune_rpc.V1.Sub.progress
                                ()
                            with
                            | Error _ -> ()
                            | Ok stream ->
                                let rec loop_prog () =
                                  if Eio.Promise.is_resolved stop_p then ()
                                  else
                                    match Dune_client.Stream.next stream () with
                                    | None -> ()
                                    | Some ev ->
                                        (match ev with
                                        | Dune_rpc.V1.Progress.In_progress
                                            { complete; remaining; failed } ->
                                            mark_in_progress complete remaining
                                              failed
                                        | Dune_rpc.V1.Progress.Success ->
                                            mark_success ()
                                        | Dune_rpc.V1.Progress.Waiting ->
                                            let exe_path =
                                              Filename.concat
                                                (Filename.concat dune_root
                                                   "_build/default")
                                                config.worker_target
                                            in
                                            if
                                              (not !saw_initial)
                                              && Sys.file_exists exe_path
                                            then mark_success ()
                                        | Dune_rpc.V1.Progress.Failed ->
                                            let ds =
                                              fetch_current_diagnostics ()
                                            in
                                            mark_failed ds
                                        | Dune_rpc.V1.Progress.Interrupted ->
                                            if Option.is_none !build_start_ms
                                            then
                                              build_start_ms := Some (now_ms ()));
                                        loop_prog ()
                                in
                                loop_prog ()))
                      ()
              with
              | Eio.Cancel.Cancelled _ as exn -> raise exn
              | _ -> ()));

      (* Worker spawn / swap coordinator fiber *)
      Eio.Fiber.fork ~sw:sup_sw (fun () ->
          let last_handled_seq = ref 0 in
          let last_handled_failed = ref false in
          let last_worker_digest : string option ref = ref None in
          let sha256_file_opt path =
            if not (Sys.file_exists path && not (Sys.is_directory path)) then
              None
            else
              try
                let data = In_channel.with_open_bin path In_channel.input_all in
                Some Digestif.SHA256.(digest_string data |> to_hex)
              with _ -> None
          in
          let worker_exe_path =
            Filename.concat
              (Filename.concat dune_root "_build/default")
              config.worker_target
          in
          let spawn_generation ~gen ~build_ms =
            last_worker_digest := sha256_file_opt worker_exe_path;
            stop_direct_overlay ();
            let prev_worker =
              Eio.Mutex.use_rw ~protect:true state_mutex (fun () ->
                  let prev = !active_worker in
                  (match prev with
                  | None ->
                      current_state :=
                        Swapping
                          { previous_generation = None; next_generation = gen };
                      Eio.Condition.broadcast state_cond
                  | Some pw ->
                      current_state :=
                        Swapping
                          {
                            previous_generation = Some pw.generation;
                            next_generation = gen;
                          });
                  prev)
            in
            let socket_path, listen_raw_fd, close_listen_in_parent =
              match config.mode with
              | Proxy_unix_fd ->
                  let sp =
                    Filename.concat socket_dir
                      (Printf.sprintf "worker-%d.sock" gen)
                  in
                  (try Unix.unlink sp with Unix.Unix_error _ -> ());
                  let fd =
                    Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0
                  in
                  Unix.bind fd (Unix.ADDR_UNIX sp);
                  (try Unix.chmod sp 0o600 with Unix.Unix_error _ -> ());
                  Unix.listen fd 128;
                  (Some sp, fd, true)
              | Direct_fd -> (None, Option.get direct_tcp_fd, false)
            in
            let ready_r, ready_w = Unix.pipe ~cloexec:true () in
            let err_r, err_w = Unix.pipe ~cloexec:true () in
            let t_spawn0 = now_ms () in
            let worker_exe =
              Filename.concat
                (Filename.concat dune_root "_build/default")
                config.worker_target
            in
            let env_overrides =
              let base_overrides =
                [
                  ("CAMAVEL_LISTEN_FD", Some "3");
                  ("CAMAVEL_READY_FD", Some "4");
                  ("CAMAVEL_DEV_GEN", Some (string_of_int gen));
                  ( "SHUTDOWN_DRAIN_SECONDS",
                    Some (Printf.sprintf "%.2f" config.drain_timeout_s) );
                ]
              in
              let dotenv_override =
                match dotenv_path_opt with
                | Some p -> [ ("CAMAVEL_DOTENV_PATH", Some p) ]
                | None -> []
              in
              let app_key_override =
                match session_dev_app_key with
                | Some k -> [ ("APP_KEY", Some k) ]
                | None -> []
              in
              let stub_override =
                let live_stublibs = resolve_stublibs_path ~dune_root () in
                let path =
                  if live_stublibs <> "" then live_stublibs else stublibs_path
                in
                if path <> "" then [ ("CAML_LD_LIBRARY_PATH", Some path) ]
                else []
              in
              let app_name_override =
                match Sys.getenv_opt "DB_APPLICATION_NAME" with
                | Some s when String.trim s <> "" -> []
                | _ ->
                    [
                      ( "DB_APPLICATION_NAME",
                        Some (Printf.sprintf "camavel_dev_g%d" gen) );
                    ]
              in
              let vite_override =
                if Option.is_some vite_proc then
                  let origin =
                    Printf.sprintf "http://127.0.0.1:%d" config.vite_port
                  in
                  [ ("CAMAVEL_VITE_ORIGIN", Some origin) ]
                else []
              in
              Eio.Process.Env.override
                (native_overrides @ base_overrides @ dotenv_override
               @ app_key_override @ stub_override @ app_name_override
               @ vite_override)
                (Eio.Process.environment proc_mgr)
            in
            let proc_res =
              try
                Eio.Switch.run @@ fun fd_sw ->
                let listen_eio =
                  Eio_unix.Fd.of_unix ~sw:fd_sw
                    ~close_unix:close_listen_in_parent listen_raw_fd
                in
                let ready_w_eio =
                  Eio_unix.Fd.of_unix ~sw:fd_sw ~close_unix:true ready_w
                in
                let err_w_eio =
                  Eio_unix.Fd.of_unix ~sw:fd_sw ~close_unix:true err_w
                in
                let spawn_exec, spawn_argv =
                  match ocamlrun_bin with
                  | Some run_bin when Filename.check_suffix worker_exe ".bc" ->
                      (run_bin, [ run_bin; worker_exe ])
                  | _ -> (worker_exe, [ worker_exe ])
                in
                let worker_cwd = Eio.Path.(fs / app_root) in
                let p =
                  Eio_unix.Process.spawn_unix ~sw:sup_sw proc_mgr
                    ~cwd:worker_cwd ~env:env_overrides
                    ~fds:
                      [
                        (0, Eio_unix.Fd.stdin, `Preserve_blocking);
                        (1, Eio_unix.Fd.stdout, `Preserve_blocking);
                        (2, err_w_eio, `Blocking);
                        (3, listen_eio, `Nonblocking);
                        (4, ready_w_eio, `Blocking);
                      ]
                    ~executable:spawn_exec spawn_argv
                in
                Ok p
              with
              | Eio.Cancel.Cancelled _ as exn ->
                  (if close_listen_in_parent then
                     try Unix.close listen_raw_fd with _ -> ());
                  (try Unix.close ready_w with _ -> ());
                  (try Unix.close err_w with _ -> ());
                  raise exn
              | exn ->
                  (if close_listen_in_parent then
                     try Unix.close listen_raw_fd with _ -> ());
                  (try Unix.close ready_w with _ -> ());
                  (try Unix.close err_w with _ -> ());
                  Error exn
            in
            match proc_res with
            | Error exn ->
                (try Unix.close ready_r with _ -> ());
                (try Unix.close err_r with _ -> ());
                Option.iter
                  (fun sp -> try Unix.unlink sp with _ -> ())
                  socket_path;
                let msg = Printexc.to_string exn in
                Eio.Mutex.use_rw ~protect:true state_mutex (fun () ->
                    active_worker := None;
                    current_state :=
                      Worker_crashed
                        {
                          generation = gen;
                          exit_status = "spawn_error";
                          stderr_tail = msg;
                        };
                    Eio.Condition.broadcast state_cond);
                Option.iter (fun pw -> ignore (retire_worker pw)) prev_worker;
                if config.mode = Direct_fd then start_direct_overlay ~sup_sw
            | Ok proc -> (
                let pid = Eio.Process.pid proc in
                emit_json_event ~enabled:config.json_events
                  [
                    ("event", `String "worker_spawned");
                    ("generation", `Int gen);
                    ("pid", `Int pid);
                    ( "socketPath",
                      match socket_path with
                      | Some s -> `String s
                      | None -> `Null );
                  ];
                let stderr_lines = Queue.create () in
                let stderr_mutex = Eio.Mutex.create () in
                Eio.Fiber.fork ~sw:sup_sw (fun () ->
                    Fun.protect
                      ~finally:(fun () -> try Unix.close err_r with _ -> ())
                      (fun () ->
                        try
                          Eio.Switch.run @@ fun err_sw ->
                          let err_source =
                            Eio_unix.Net.import_socket_stream ~sw:err_sw
                              ~close_unix:false err_r
                          in
                          let rdr =
                            Eio.Buf_read.of_flow ~max_size:(1024 * 1024)
                              err_source
                          in
                          let rec loop_err () =
                            match Eio.Buf_read.line rdr with
                            | exception End_of_file -> ()
                            | line ->
                                Eio.Mutex.use_rw ~protect:true stderr_mutex
                                  (fun () ->
                                    if Queue.length stderr_lines >= 64 then
                                      ignore (Queue.take_opt stderr_lines);
                                    Queue.add line stderr_lines);
                                loop_err ()
                          in
                          loop_err ()
                        with
                        | Eio.Cancel.Cancelled _ as exn -> raise exn
                        | _ -> ()));
                let exited_p, exited_u = Eio.Promise.create () in
                let w_rec =
                  {
                    generation = gen;
                    pid;
                    proc;
                    socket_path;
                    exited_p;
                    stderr_lines;
                    stderr_mutex;
                    retired = Atomic.make false;
                  }
                in
                Eio.Fiber.fork ~sw:sup_sw (fun () ->
                    let st = Eio.Process.await proc in
                    if not (Eio.Promise.is_resolved exited_p) then
                      Eio.Promise.resolve exited_u st;
                    if
                      (not (Atomic.get w_rec.retired))
                      && not (Eio.Promise.is_resolved stop_p)
                    then
                      let tail = snapshot_stderr_tail w_rec in
                      let crashed_active =
                        Eio.Mutex.use_rw ~protect:true state_mutex (fun () ->
                            match !active_worker with
                            | Some aw when aw.generation = gen ->
                                active_worker := None;
                                current_state :=
                                  Worker_crashed
                                    {
                                      generation = gen;
                                      exit_status = format_exit_status st;
                                      stderr_tail = tail;
                                    };
                                Eio.Condition.broadcast state_cond;
                                true
                            | _ -> false)
                      in
                      if crashed_active then (
                        Option.iter
                          (fun sp -> try Unix.unlink sp with _ -> ())
                          socket_path;
                        emit_json_event ~enabled:config.json_events
                          [
                            ("event", `String "worker_crashed");
                            ("generation", `Int gen);
                            ("pid", `Int pid);
                            ("exitStatus", `String (format_exit_status st));
                          ];
                        if config.mode = Direct_fd then
                          start_direct_overlay ~sup_sw));

                let ready_result =
                  Fun.protect
                    ~finally:(fun () -> try Unix.close ready_r with _ -> ())
                    (fun () ->
                      Eio.Time.with_timeout clock config.ready_timeout_s
                        (fun () ->
                          try
                            Eio.Switch.run @@ fun r_sw ->
                            let r_flow =
                              Eio_unix.Net.import_socket_stream ~sw:r_sw
                                ~close_unix:false ready_r
                            in
                            let rdr =
                              Eio.Buf_read.of_flow ~max_size:1024 r_flow
                            in
                            match Eio.Buf_read.line rdr with
                            | line when String.starts_with ~prefix:"READY" line
                              ->
                                Ok `Ready
                            | other -> Ok (`Unexpected other)
                            | exception End_of_file -> Ok `Eof
                          with
                          | Eio.Cancel.Cancelled _ as exn -> raise exn
                          | exn -> Ok (`Exn exn)))
                in
                match ready_result with
                | Ok `Ready ->
                    let spawn_to_ready_ms = max 0.0 (now_ms () -. t_spawn0) in
                    Eio.Mutex.use_rw ~protect:true state_mutex (fun () ->
                        active_worker := Some w_rec;
                        current_state :=
                          Healthy { generation = gen; pid; socket_path };
                        Eio.Condition.broadcast state_cond);
                    Sse_hub.broadcast sse_hub ~event:"healthy"
                      ~data:(Printf.sprintf "{\"generation\":%d}" gen);
                    let rss_kb =
                      if config.json_events then sample_rss_kb pid else None
                    in
                    emit_json_event ~enabled:config.json_events
                      [
                        ("event", `String "worker_ready");
                        ("generation", `Int gen);
                        ("pid", `Int pid);
                        ("buildMs", `Float build_ms);
                        ("spawnToReadyMs", `Float spawn_to_ready_ms);
                        ( "rssKb",
                          match rss_kb with Some k -> `Int k | None -> `Null );
                      ];
                    Option.iter
                      (fun pw ->
                        Eio.Fiber.fork ~sw:sup_sw (fun () ->
                            ignore (retire_worker pw)))
                      prev_worker
                | Ok (`Eof | `Unexpected _ | `Exn _) | Error `Timeout ->
                    Atomic.set w_rec.retired true;
                    (try Eio.Process.signal proc Sys.sigkill with _ -> ());
                    let exit_st =
                      match
                        Eio.Time.with_timeout clock 1.0 (fun () ->
                            Ok (Eio.Promise.await exited_p))
                      with
                      | Ok s -> format_exit_status s
                      | Error `Timeout -> "ready_timeout"
                    in
                    Option.iter
                      (fun sp -> try Unix.unlink sp with _ -> ())
                      socket_path;
                    let tail = snapshot_stderr_tail w_rec in
                    Eio.Mutex.use_rw ~protect:true state_mutex (fun () ->
                        active_worker := None;
                        current_state :=
                          Worker_crashed
                            {
                              generation = gen;
                              exit_status = exit_st;
                              stderr_tail = tail;
                            };
                        Eio.Condition.broadcast state_cond);
                    Option.iter
                      (fun pw -> ignore (retire_worker pw))
                      prev_worker;
                    emit_json_event ~enabled:config.json_events
                      [
                        ("event", `String "worker_crashed");
                        ("generation", `Int gen);
                        ("pid", `Int pid);
                        ("exitStatus", `String exit_st);
                      ];
                    if config.mode = Direct_fd then start_direct_overlay ~sup_sw
                )
          in

          let rec swap_loop () =
            if Eio.Promise.is_resolved stop_p then ()
            else
              let action =
                Eio.Mutex.use_rw ~protect:true build_mutex (fun () ->
                    let rec wait_next () =
                      if Eio.Promise.is_resolved stop_p then `Stop
                      else
                        match !latest_signal with
                        | Signal_none ->
                            Eio.Condition.await build_cond build_mutex;
                            wait_next ()
                        | Signal_failed diags ->
                            if !last_handled_failed then (
                              Eio.Mutex.use_rw ~protect:true state_mutex
                                (fun () ->
                                  current_state :=
                                    Build_failed
                                      {
                                        diagnostics = diags;
                                        failed_at_s = Unix.gettimeofday ();
                                      });
                              Eio.Condition.await build_cond build_mutex;
                              wait_next ())
                            else (
                              last_handled_failed := true;
                              `Fail diags)
                        | Signal_ready { seq; build_ms } ->
                            if seq > !last_handled_seq then (
                              last_handled_seq := seq;
                              last_handled_failed := false;
                              `Spawn build_ms)
                            else (
                              Eio.Condition.await build_cond build_mutex;
                              wait_next ())
                    in
                    wait_next ())
              in
              match action with
              | `Stop -> ()
              | `Fail diags ->
                  let prev =
                    Eio.Mutex.use_rw ~protect:true state_mutex (fun () ->
                        let p = !active_worker in
                        active_worker := None;
                        current_state :=
                          Build_failed
                            {
                              diagnostics = diags;
                              failed_at_s = Unix.gettimeofday ();
                            };
                        Eio.Condition.broadcast state_cond;
                        p)
                  in
                  Sse_hub.broadcast sse_hub ~event:"build_failed" ~data:"{}";
                  Option.iter (fun pw -> ignore (retire_worker pw)) prev;
                  if config.mode = Direct_fd then start_direct_overlay ~sup_sw;
                  swap_loop ()
              | `Spawn build_ms ->
                  let has_live_worker =
                    Eio.Mutex.use_ro state_mutex (fun () ->
                        Option.is_some !active_worker)
                  in
                  let current_digest = sha256_file_opt worker_exe_path in
                  let worker_unchanged =
                    has_live_worker
                    && config.extra_watch_targets <> []
                    &&
                    match (!last_worker_digest, current_digest) with
                    | Some a, Some b -> String.equal a b
                    | _ -> false
                  in
                  if worker_unchanged then (
                    emit_json_event ~enabled:config.json_events
                      [
                        ("event", `String "melange_rebuilt");
                        ("buildMs", `Float build_ms);
                      ];
                    swap_loop ())
                  else (
                    incr next_worker_gen;
                    spawn_generation ~gen:!next_worker_gen ~build_ms;
                    swap_loop ())
          in
          swap_loop ());

      (match config.mode with
      | Direct_fd -> Eio.Promise.await stop_p
      | Proxy_unix_fd ->
          let serve_sse () =
            let headers =
              Http.Headers.of_list
                [
                  ("Content-Type", "text/event-stream; charset=utf-8");
                  ("Cache-Control", "no-cache, no-store");
                  ("X-Accel-Buffering", "no");
                ]
            in
            Http.Response.make ~headers Http.Status.ok
              (Http.Body.Stream
                 {
                   length = None;
                   write =
                     (fun sink ->
                       match Sse_hub.subscribe sse_hub with
                       | None -> ()
                       | Some (sub_id, stream) ->
                           Fun.protect
                             ~finally:(fun () ->
                               Sse_hub.unsubscribe sse_hub sub_id)
                             (fun () ->
                               Eio.Flow.copy_string ": connected\n\n" sink;
                               let rec pump () =
                                 if Eio.Promise.is_resolved stop_p then ()
                                 else
                                   match
                                     Eio.Time.with_timeout clock 15.0 (fun () ->
                                         Ok (Eio.Stream.take stream))
                                   with
                                   | Ok "" -> ()
                                   | Ok frame ->
                                       Eio.Flow.copy_string frame sink;
                                       pump ()
                                   | Error `Timeout ->
                                       Eio.Flow.copy_string ": keepalive\n\n"
                                         sink;
                                       pump ()
                               in
                               try pump () with
                               | Eio.Cancel.Cancelled _ as exn -> raise exn
                               | _ -> ()));
                 })
          in

          let render_overlay_response (req : Http.Request.t) (st : state) =
            if wants_json_response req then
              let headers =
                Http.Headers.of_list
                  [
                    ("Content-Type", "application/json; charset=utf-8");
                    ("Cache-Control", "no-store");
                  ]
              in
              Http.Response.make ~headers Http.Status.internal_server_error
                (Http.Body.String (Overlay.render_json st))
            else
              let headers =
                Http.Headers.of_list
                  [
                    ("Content-Type", "text/html; charset=utf-8");
                    ("Cache-Control", "no-store");
                  ]
              in
              Http.Response.make ~headers Http.Status.internal_server_error
                (Http.Body.String
                   (Overlay.render_html_with_root ~base_dir:dune_root st))
          in

          let resolve_route_target ~(exclude_gen : int option) () =
            let deadline = Unix.gettimeofday () +. config.swap_park_timeout_s in
            let rec wait_target () =
              let decision =
                Eio.Mutex.use_rw ~protect:true state_mutex (fun () ->
                    match (!active_worker, !current_state) with
                    | Some w, _
                      when Option.fold ~none:true
                             ~some:(fun ex -> w.generation <> ex)
                             exclude_gen
                           && Option.is_some w.socket_path ->
                        `Worker (w.generation, Option.get w.socket_path)
                    | _, (Build_failed _ as st) | _, (Worker_crashed _ as st) ->
                        `Overlay st
                    | _ ->
                        if Eio.Promise.is_resolved stop_p then
                          `Overlay !current_state
                        else `Wait)
              in
              match decision with
              | `Worker (g, sp) -> `Worker (g, sp)
              | `Overlay st -> `Overlay st
              | `Wait ->
                  let rem = deadline -. Unix.gettimeofday () in
                  if rem <= 0.0 then
                    let st =
                      Eio.Mutex.use_ro state_mutex (fun () -> !current_state)
                    in
                    `Overlay st
                  else (
                    (match
                       Eio.Time.with_timeout clock (min 0.05 rem) (fun () ->
                           Eio.Mutex.use_rw ~protect:true state_mutex (fun () ->
                               Eio.Condition.await state_cond state_mutex);
                           Ok ())
                     with
                    | Ok () | Error `Timeout -> ());
                    wait_target ())
            in
            wait_target ()
          in

          let proxy_handler (req : Http.Request.t) : Http.Response.t =
            if String.equal (Http.Request.path req) "/_dev/events" then
              serve_sse ()
            else
              match
                Http.Request.read_body ~max_bytes:(20 * 1024 * 1024) req
              with
              | Error (`Payload_too_large _) ->
                  Http.Response.empty Http.Status.payload_too_large
              | Ok body_bytes ->
                  let meth_s =
                    Camavel_shared.Route.Method.to_string
                      (Http.Request.meth req)
                  in
                  let raw_target = Http.Request.raw_target req in
                  let req_headers =
                    Http.Headers.to_list (Http.Request.headers req)
                  in
                  let rec attempt ~retries_left ~exclude_gen =
                    match resolve_route_target ~exclude_gen () with
                    | `Overlay st -> render_overlay_response req st
                    | `Worker (gen, sock_path) -> (
                        match
                          forward_over_unix_socket ~net ~socket_path:sock_path
                            ~meth_s ~raw_target ~req_headers ~body_bytes
                        with
                        | Ok resp -> resp
                        | Error _ when retries_left > 0 ->
                            Eio.Time.sleep clock 0.005;
                            attempt ~retries_left:(retries_left - 1)
                              ~exclude_gen:(Some gen)
                        | Error exn ->
                            let crash_st =
                              Worker_crashed
                                {
                                  generation = gen;
                                  exit_status = "proxy_connect_error";
                                  stderr_tail = Printexc.to_string exn;
                                }
                            in
                            render_overlay_response req crash_st)
                  in
                  attempt ~retries_left:3 ~exclude_gen:None
          in

          let eio_env =
            object
              method net = net
              method clock = clock
            end
          in
          let srv_cfg =
            {
              Http.Server.Config.default with
              idle_keepalive_timeout_s = 60.0;
              shutdown_drain_s = 2.0;
            }
          in
          Http.Server.serve ~sw:sup_sw ~env:eio_env ~config:srv_cfg
            ~bind:(`Tcp (config.host, config.port))
            ~stop:stop_p proxy_handler);

      stop_direct_overlay ();
      let to_retire =
        Eio.Mutex.use_rw ~protect:true state_mutex (fun () ->
            let aw = !active_worker in
            active_worker := None;
            let rws = !retiring_workers in
            match aw with Some w -> w :: rws | None -> rws)
      in
      List.iter (fun w -> ignore (retire_worker w)) to_retire;
      let stop_child proc_opt =
        match proc_opt with
        | None -> ()
        | Some p -> (
            (try Eio.Process.signal p Sys.sigterm with _ -> ());
            match
              Eio.Time.with_timeout clock 2.0 (fun () ->
                  ignore (Eio.Process.await p);
                  Ok ())
            with
            | Ok () -> ()
            | Error `Timeout -> (
                (try Eio.Process.signal p Sys.sigkill with _ -> ());
                try ignore (Eio.Process.await p) with _ -> ()))
      in
      stop_child vite_proc;
      stop_child dune_proc;
      emit_json_event ~enabled:config.json_events
        [ ("event", `String "supervisor_stopped") ])

(** Deterministic seams for the development-supervisor test suite. These helpers
    are implementation details of {!run}, not a stable public API. *)
module For_tests = struct
  type sse_hub = Sse_hub.t
  type eio_chan = Eio_chan.t

  let read_source_excerpt = read_source_excerpt

  let render_html_with_root : base_dir:string -> state -> string =
   fun ~base_dir st -> Overlay.render_html_with_root ~base_dir st

  let strip_prefix = strip_prefix
  let mkdir_p = mkdir_p
  let resolve_socket_dir = resolve_socket_dir
  let run_capture_first_line = run_capture_first_line
  let collect_build_stublib_dirs = collect_build_stublib_dirs
  let resolve_stublibs_path = resolve_stublibs_path
  let resolve_ocamlrun = resolve_ocamlrun
  let sample_rss_kb = sample_rss_kb
  let generate_hex_app_key = generate_hex_app_key
  let dotenv_has_app_key = dotenv_has_app_key
  let native_env_overrides = native_env_overrides
  let format_exit_status = format_exit_status
  let wants_json_response = wants_json_response
  let read_chunked_body = read_chunked_body
  let has_unsafe_header_wire_chars = has_unsafe_header_wire_chars
  let forward_over_unix_socket = forward_over_unix_socket
  let connect_dune_where = connect_dune_where
  let convert_dune_diagnostic = convert_dune_diagnostic
  let dune_where_get = Dune_where.get
  let run_direct_csexp_fallback = run_direct_csexp_fallback
  let sse_create = Sse_hub.create
  let sse_subscribe = Sse_hub.subscribe
  let sse_unsubscribe = Sse_hub.unsubscribe
  let sse_broadcast = Sse_hub.broadcast
  let sse_close_all = Sse_hub.close_all
  let eio_chan_create = Eio_chan.create
  let eio_chan_read = Eio_chan.read
  let eio_chan_write = Eio_chan.write
  let eio_chan_close = Eio_chan.close
end
