type kind =
  | Controller of { resource : bool; html : bool }
  | Request
  | Model of { with_migration : bool }
  | Job of { queue : string }
  | Policy
  | Mail

type registration_snippet = { file : string; snippet : string }

let ocaml_keywords =
  [
    "and";
    "as";
    "assert";
    "asr";
    "begin";
    "class";
    "constraint";
    "do";
    "done";
    "downto";
    "else";
    "end";
    "exception";
    "external";
    "false";
    "for";
    "fun";
    "function";
    "functor";
    "if";
    "in";
    "include";
    "inherit";
    "initializer";
    "land";
    "lazy";
    "let";
    "lor";
    "lsl";
    "lsr";
    "lxor";
    "match";
    "method";
    "mod";
    "module";
    "mutable";
    "new";
    "nonrec";
    "object";
    "of";
    "open";
    "or";
    "private";
    "rec";
    "sig";
    "struct";
    "then";
    "to";
    "true";
    "try";
    "type";
    "val";
    "virtual";
    "when";
    "while";
    "with";
  ]

let contains_sub haystack needle =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 then true
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub haystack i nlen = needle then true
      else loop (i + 1)
    in
    loop 0

let camel_to_snake s =
  let buf = Buffer.create (String.length s + 4) in
  let len = String.length s in
  for i = 0 to len - 1 do
    let c = s.[i] in
    if c >= 'A' && c <= 'Z' then (
      (if i > 0 then
         let prev = s.[i - 1] in
         if (prev >= 'a' && prev <= 'z') || (prev >= '0' && prev <= '9') then
           Buffer.add_char buf '_');
      Buffer.add_char buf (Char.lowercase_ascii c))
    else Buffer.add_char buf c
  done;
  Buffer.contents buf

let validate_module_name raw =
  let len = String.length raw in
  if len = 0 then Error (`Invalid_name "Generator name must not be empty.")
  else if
    String.contains raw '/' || String.contains raw '\\' || contains_sub raw ".."
    || String.contains raw '\x00'
  then
    Error
      (`Path_traversal
         (Printf.sprintf
            "Generator name '%s' must not contain path separators or '..' \
             segments."
            raw))
  else if String.contains raw '.' then
    Error
      (`Path_traversal
         (Printf.sprintf "Generator name '%s' must not contain '.' characters."
            raw))
  else if not (raw.[0] >= 'A' && raw.[0] <= 'Z') then
    Error
      (`Invalid_name
         (Printf.sprintf
            "Generator name '%s' must begin with an uppercase ASCII letter \
             (PascalCase OCaml module name)."
            raw))
  else
    let valid_chars = ref true in
    for i = 0 to len - 1 do
      match raw.[i] with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' -> ()
      | _ -> valid_chars := false
    done;
    if not !valid_chars then
      Error
        (`Invalid_name
           (Printf.sprintf
              "Generator name '%s' may only contain ASCII letters, digits, and \
               underscores."
              raw))
    else
      let snake = camel_to_snake raw in
      let pascal = String.capitalize_ascii snake in
      if
        List.mem snake ocaml_keywords
        || List.mem (String.lowercase_ascii raw) ocaml_keywords
      then
        Error
          (`Invalid_name
             (Printf.sprintf
                "Generator name '%s' collides with an OCaml reserved keyword."
                raw))
      else Ok (pascal, snake)

let rec mkdir_p mode path =
  if String.equal path "" || String.equal path "." || String.equal path "/" then
    ()
  else if Sys.file_exists path then ()
  else (
    mkdir_p mode (Filename.dirname path);
    try Unix.mkdir path mode with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

let read_all ic =
  let buf = Buffer.create 512 in
  (try
     while true do
       Buffer.add_string buf (input_line ic);
       Buffer.add_char buf '\n'
     done
   with End_of_file -> ());
  Buffer.contents buf

let format_with_ocamlformat ~(dune_root : string) ~(rel_path : string) content =
  let env = Native_env.subprocess_env () in
  let ocamlformat_cfg = Filename.concat dune_root ".ocamlformat" in
  let argv =
    if Sys.file_exists ocamlformat_cfg then
      [|
        "ocamlformat";
        "--enable-outside-detected-project";
        "--name=" ^ Filename.concat dune_root rel_path;
        "-";
      |]
    else
      [|
        "ocamlformat";
        "--enable-outside-detected-project";
        "--profile=default";
        "--name=" ^ rel_path;
        "-";
      |]
  in
  try
    let ic_out, oc_in, ic_err =
      Unix.open_process_args_full "ocamlformat" argv env
    in
    output_string oc_in content;
    close_out oc_in;
    let formatted = read_all ic_out in
    let err_s = read_all ic_err in
    let status = Unix.close_process_full (ic_out, oc_in, ic_err) in
    match status with
    | Unix.WEXITED 0 -> Ok formatted
    | _ ->
        Error
          (Printf.sprintf "ocamlformat failed for %s: %s" rel_path
             (String.trim err_s))
  with exn ->
    Error
      (Printf.sprintf "Failed to invoke ocamlformat for %s: %s" rel_path
         (Printexc.to_string exn))

let write_file_atomic path content =
  mkdir_p 0o755 (Filename.dirname path);
  let tmp =
    Printf.sprintf "%s.tmp.%d.%d" path (Unix.getpid ())
      (int_of_float (Unix.gettimeofday () *. 1000.0) mod 100_000)
  in
  let oc = open_out_bin tmp in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () -> output_string oc content);
  Unix.rename tmp path

let strip_suffix_if ~suffix s =
  if String.ends_with ~suffix s && String.length s > String.length suffix then
    String.sub s 0 (String.length s - String.length suffix)
  else s

let to_ts_pascal snake =
  snake |> String.split_on_char '_'
  |> List.filter (fun seg -> String.length seg > 0)
  |> List.map String.capitalize_ascii
  |> String.concat ""

let is_ascii_vowel = function 'a' | 'e' | 'i' | 'o' | 'u' -> true | _ -> false

let pluralize_word word =
  match word with
  | "" -> ""
  | "person" -> "people"
  | "child" -> "children"
  | "man" -> "men"
  | "woman" -> "women"
  | "foot" -> "feet"
  | "tooth" -> "teeth"
  | "mouse" -> "mice"
  | "index" -> "indices"
  | "quiz" -> "quizzes"
  | "status" | "bus" | "alias" | "campus" | "virus" | "lens" | "gas" | "canvas"
    ->
      word ^ "es"
  | _ ->
      let len = String.length word in
      if
        String.ends_with ~suffix:"ss" word
        || String.ends_with ~suffix:"sh" word
        || String.ends_with ~suffix:"ch" word
        || String.ends_with ~suffix:"x" word
        || String.ends_with ~suffix:"z" word
      then word ^ "es"
      else if String.ends_with ~suffix:"s" word then word
      else if len > 1 && word.[len - 1] = 'y' then
        if is_ascii_vowel word.[len - 2] then word ^ "s"
        else String.sub word 0 (len - 1) ^ "ies"
      else word ^ "s"

let pluralize snake =
  let parts = String.split_on_char '_' snake in
  match List.rev parts with
  | [] -> ""
  | last :: rev_prefix ->
      String.concat "_" (List.rev (pluralize_word last :: rev_prefix))

let render_controller ~pascal ~snake ~resource ~html =
  let ts_pascal = to_ts_pascal snake in
  let mli, ml =
    if html then
      let mli =
        if resource then
          Printf.sprintf
            "val index :\n\
            \  Context.t ->\n\
            \  Camavel_http.Session.Principal.t ->\n\
            \  unit ->\n\
            \  Camavel_http.Request.t ->\n\
            \  Camavel_http.Response.t\n\n\
             val create :\n\
            \  Context.t ->\n\
            \  Camavel_http.Session.Principal.t ->\n\
            \  unit ->\n\
            \  Camavel_http.Request.t ->\n\
            \  Camavel_http.Response.t\n\n\
             val store :\n\
            \  Context.t ->\n\
            \  Camavel_http.Session.Principal.t ->\n\
            \  unit ->\n\
            \  Camavel_http.Request.t ->\n\
            \  Camavel_http.Response.t\n\n\
             val edit :\n\
            \  Context.t ->\n\
            \  Camavel_http.Session.Principal.t ->\n\
            \  string ->\n\
            \  Camavel_http.Request.t ->\n\
            \  Camavel_http.Response.t\n\n\
             val update :\n\
            \  Context.t ->\n\
            \  Camavel_http.Session.Principal.t ->\n\
            \  string ->\n\
            \  Camavel_http.Request.t ->\n\
            \  Camavel_http.Response.t\n\n\
             val destroy :\n\
            \  Context.t ->\n\
            \  Camavel_http.Session.Principal.t ->\n\
            \  string ->\n\
            \  Camavel_http.Request.t ->\n\
            \  Camavel_http.Response.t\n"
        else
          "val index :\n\
          \  Context.t ->\n\
          \  Camavel_http.Session.Principal.t ->\n\
          \  unit ->\n\
          \  Camavel_http.Request.t ->\n\
          \  Camavel_http.Response.t\n"
      in
      let ml_base =
        Printf.sprintf
          "module Http = Camavel_http\n\
           module Html = Camavel_html\n\n\
           let render_page ~title heading =\n\
          \  Html.document\n\
          \    (Html.html\n\
          \       [ Html.lang \"en\" ]\n\
          \       [\n\
          \         Html.head [] [ Html.title [] [ Html.text title ] ];\n\
          \         Html.body [] [ Html.main [] [ Html.h1 [] [ Html.text \
           heading ] ] ];\n\
          \       ])\n\n\
           let index (_ctx : Context.t) _principal () _req =\n\
          \  Http.Response.html Http.Status.ok\n\
          \    (render_page ~title:%S %S)\n"
          ts_pascal ts_pascal
      in
      let ml_extra =
        if not resource then ""
        else
          Printf.sprintf
            "\n\
             let create (_ctx : Context.t) _principal () _req =\n\
            \  Http.Response.html Http.Status.ok\n\
            \    (render_page ~title:%S %S)\n\n\
             let store (_ctx : Context.t) _principal () _req =\n\
            \  Http.Response.redirect ~status:Http.Status.see_other \"/%s\"\n\n\
             let edit (_ctx : Context.t) _principal id _req =\n\
            \  Http.Response.html Http.Status.ok\n\
            \    (render_page ~title:(\"Edit \" ^ id) (\"Edit %s \" ^ id))\n\n\
             let update (_ctx : Context.t) _principal id _req =\n\
            \  Http.Response.redirect ~status:Http.Status.see_other\n\
            \    (Printf.sprintf \"/%s/%%s/edit\" id)\n\n\
             let destroy (_ctx : Context.t) _principal _id _req =\n\
            \  Http.Response.redirect ~status:Http.Status.see_other \"/%s\"\n"
            ("Create " ^ ts_pascal) ("Create " ^ ts_pascal) snake ts_pascal
            snake snake
      in
      (mli, ml_base ^ ml_extra)
    else
      let mli =
        if resource then
          "val index :\n\
          \  Context.t ->\n\
          \  Camavel_http.Session.Principal.t ->\n\
          \  unit ->\n\
          \  Camavel_http.Request.t ->\n\
          \  Camavel_http.Response.t\n\n\
           val create :\n\
          \  Context.t ->\n\
          \  Camavel_http.Session.Principal.t ->\n\
          \  unit ->\n\
          \  Camavel_http.Request.t ->\n\
          \  Camavel_http.Response.t\n\n\
           val store :\n\
          \  Context.t ->\n\
          \  Camavel_http.Session.Principal.t ->\n\
          \  unit ->\n\
          \  Camavel_http.Request.t ->\n\
          \  Camavel_http.Response.t\n\n\
           val edit :\n\
          \  Context.t ->\n\
          \  Camavel_http.Session.Principal.t ->\n\
          \  string ->\n\
          \  Camavel_http.Request.t ->\n\
          \  Camavel_http.Response.t\n\n\
           val update :\n\
          \  Context.t ->\n\
          \  Camavel_http.Session.Principal.t ->\n\
          \  string ->\n\
          \  Camavel_http.Request.t ->\n\
          \  Camavel_http.Response.t\n\n\
           val destroy :\n\
          \  Context.t ->\n\
          \  Camavel_http.Session.Principal.t ->\n\
          \  string ->\n\
          \  Camavel_http.Request.t ->\n\
          \  Camavel_http.Response.t\n"
        else
          "val index :\n\
          \  Context.t ->\n\
          \  Camavel_http.Session.Principal.t ->\n\
          \  unit ->\n\
          \  Camavel_http.Request.t ->\n\
          \  Camavel_http.Response.t\n"
      in
      let ml_base =
        Printf.sprintf
          "module Inertia = Camavel_inertia\n\
           module Contract = Camavel_shared.Contract\n\n\
           type index_props = { heading : string }\n\n\
           let index_props_contract : index_props Contract.t =\n\
          \  Contract.object_ ~name:%S\n\
          \    (Contract.Obj.make (fun heading -> { heading })\n\
          \    |> Contract.Obj.field \"heading\" Contract.string (fun p -> \
           p.heading))\n\n\
           let index_page =\n\
          \  Inertia.Page.make ~component:%S ~props:index_props_contract\n\n\
           let index (ctx : Context.t) _principal () req =\n\
          \  let session = Context.session_exn req in\n\
          \  Inertia.render ~config:ctx.inertia ~session ~req ~title:%S \
           index_page\n\
          \    { heading = %S }\n"
          (ts_pascal ^ "IndexProps") (ts_pascal ^ "/Index") ts_pascal ts_pascal
      in
      let ml_extra =
        if not resource then ""
        else
          Printf.sprintf
            "\n\
             let create (ctx : Context.t) _principal () req =\n\
            \  let session = Context.session_exn req in\n\
            \  Inertia.render ~config:ctx.inertia ~session ~req ~title:%S \
             index_page\n\
            \    { heading = %S }\n\n\
             let store (_ctx : Context.t) _principal () req =\n\
            \  Inertia.redirect ~req ~location:\"/%s\"\n\n\
             let edit (ctx : Context.t) _principal id req =\n\
            \  let session = Context.session_exn req in\n\
            \  Inertia.render ~config:ctx.inertia ~session ~req ~title:(\"Edit \
             \" ^ id)\n\
            \    index_page { heading = \"Edit %s \" ^ id }\n\n\
             let update (_ctx : Context.t) _principal id req =\n\
            \  Inertia.redirect ~req ~location:(Printf.sprintf \
             \"/%s/%%s/edit\" id)\n\n\
             let destroy (_ctx : Context.t) _principal _id req =\n\
            \  Inertia.redirect ~req ~location:\"/%s\"\n"
            ("Create " ^ ts_pascal) ("Create " ^ ts_pascal) snake ts_pascal
            snake snake
      in
      (mli, ml_base ^ ml_extra)
  in
  let snippets =
    [
      {
        file = "app/routes/web.ml";
        snippet =
          Printf.sprintf
            "Camavel_http.Router.authenticated Web_paths.%s_index \
             Http.Controllers.%s.index"
            snake pascal;
      };
    ]
  in
  (Printf.sprintf "app/http/controllers/%s" snake, mli, ml, snippets)

let render_request ~pascal ~snake =
  let mli =
    "type t = { name : string; description : string option }\n\n\
     val max_body_bytes : int\n\n\
     val validate_raw :\n\
    \  Camavel.Form_request.Raw_input.t -> t Camavel.Validation.t\n\n\
     val decode_request :\n\
    \  Camavel_http.Request.t ->\n\
    \  ( t,\n\
    \    [ `Payload_too_large of int\n\
    \    | `Unsupported_media_type of string option\n\
    \    | `Invalid of Camavel.Validation.Field_errors.t ] )\n\
    \  result\n"
  in
  let ml =
    "module V = Camavel.Validation\n\
     module Fr = Camavel.Form_request\n\n\
     type t = { name : string; description : string option }\n\n\
     let max_body_bytes = 65_536\n\n\
     let validate_raw (raw : Fr.Raw_input.t) : t V.t =\n\
    \  let open V.Syntax in\n\
    \  let ( let>= ) = V.and_then in\n\
    \  let+ name =\n\
    \    let>= raw_opt = Fr.Raw_input.field_opt raw \"name\" in\n\
    \    let>= trimmed = V.trimmed_non_empty ~field:\"name\" raw_opt in\n\
    \    V.max_chars ~field:\"name\" ~max:200 trimmed\n\
    \  and+ description =\n\
    \    let>= raw_opt = Fr.Raw_input.field_opt raw \"description\" in\n\
    \    V.optional_trimmed ~field:\"description\"\n\
    \      (fun ~field s -> V.max_chars ~field ~max:500 s)\n\
    \      raw_opt\n\
    \  in\n\
    \  { name; description }\n\n\
     let decode_request req =\n\
    \  Fr.validate_raw ~max_bytes:max_body_bytes req validate_raw\n"
  in
  let snippets =
    [
      {
        file = "app/http/controllers/";
        snippet = Printf.sprintf "Requests.%s.decode_request req" pascal;
      };
    ]
  in
  (Printf.sprintf "app/http/requests/%s" snake, mli, ml, snippets)

let render_model ~app_module ~pascal ~snake =
  let table = pluralize snake in
  let mli =
    "type t = { id : string; created_at : string }\n\n\
     val find_by_id : Camavel_db.Pool.t -> string -> t option\n\n\
     val find_or_fail :\n\
    \  Camavel_db.Pool.t ->\n\
    \  string ->\n\
    \  (t, [> `Not_found of Camavel_db.Error.not_found ]) result\n\n\
     val load_by_ids : Camavel_db.Pool.t -> string list -> (string * t) list\n\
     val ensure_registered : unit -> unit\n"
  in
  let ml =
    Printf.sprintf
      "type t = { id : string; created_at : string }\n\n\
       let row_type = Caqti_type.(t2 string string)\n\
       let decode_row (id, created_at) = { id; created_at }\n\n\
       let find_by_id_req =\n\
      \  Camavel_db.Query_registry.register\n\
      \    ~name:\"%s.Models.%s.find_by_id\"\n\
      \    ~module_path:\"app/models/%s.ml\"\n\
      \    Caqti_request.Infix.(\n\
      \      (Caqti_type.string ->? row_type)\n\
      \      @@ \"SELECT id, created_at FROM %s WHERE id = ?\")\n\n\
       let find_by_id pool id =\n\
      \  Camavel_db.Query.On_pool.find_opt ~name:\"%s.find_by_id\" pool\n\
      \    find_by_id_req id\n\
      \  |> Option.map decode_row\n\n\
       let find_or_fail pool id =\n\
      \  Camavel_db.Query.On_pool.find_or_fail ~name:\"%s.find_or_fail\"\n\
      \    ~resource:%S ~id pool find_by_id_req id\n\
      \  |> Result.map decode_row\n\n\
       let load_by_ids pool ids =\n\
      \  match\n\
      \    Camavel_db.Query.Batch_loader.in_clause_request\n\
      \      ~select_prefix:\"SELECT id, created_at FROM %s\" ~in_column:\"id\"\n\
      \      ~row_type ids ()\n\
      \  with\n\
      \  | None -> []\n\
      \  | Some (Camavel_db.Query.Batch_loader.In_clause (req, params)) ->\n\
      \      Camavel_db.Query.On_pool.collect_list ~name:\"%s.load_by_ids\" \
       pool req\n\
      \        params\n\
      \      |> List.map (fun row ->\n\
      \          let item = decode_row row in\n\
      \          (item.id, item))\n\n\
       let ensure_registered () = ignore find_by_id_req\n"
      app_module pascal snake table snake snake table table snake
  in
  let snippets =
    [
      {
        file = "app/kernel.ml";
        snippet = Printf.sprintf "Models.%s.ensure_registered ()" pascal;
      };
    ]
  in
  (Printf.sprintf "app/models/%s" snake, mli, ml, snippets)

let render_job ~pascal ~snake ~queue =
  let ts_pascal = to_ts_pascal snake in
  let mli =
    "type payload = { subject_id : string }\n\n\
     val contract : payload Camavel_shared.Contract.t\n\
     val spec : payload Camavel_db.Jobs.spec\n"
  in
  let ml =
    Printf.sprintf
      "type payload = { subject_id : string }\n\n\
       let contract : payload Camavel_shared.Contract.t =\n\
      \  let open Camavel_shared.Contract in\n\
      \  object_ ~name:%S\n\
      \    (Obj.make (fun subject_id -> { subject_id })\n\
      \    |> Obj.field \"subject_id\" string (fun p -> p.subject_id))\n\n\
       let format_decode_errors\n\
      \    (errs : Camavel_http.Contract_yojson.decode_error list) =\n\
      \  errs\n\
      \  |> List.map (fun (e : Camavel_http.Contract_yojson.decode_error) ->\n\
      \      let p = String.concat \".\" e.path in\n\
      \      if p = \"\" then e.message else p ^ \": \" ^ e.message)\n\
      \  |> String.concat \"; \"\n\n\
       let handler (_pool : Camavel_db.Pool.t) (_payload : payload) = Ok ()\n\n\
       let spec : payload Camavel_db.Jobs.spec =\n\
      \  {\n\
      \    name = %S;\n\
      \    queue = %S;\n\
      \    payload_version = 1;\n\
      \    upcasters = [];\n\
      \    contract;\n\
      \    encode_json = Camavel_http.Contract_yojson.encode contract;\n\
      \    decode_json =\n\
      \      (fun json ->\n\
      \        Camavel_http.Contract_yojson.decode contract json\n\
      \        |> Result.map_error format_decode_errors);\n\
      \    max_attempts = 5;\n\
      \    lease_s = 30.0;\n\
      \    backoff =\n\
      \      Camavel_db.Jobs.Exponential { base_s = 0.5; max_s = 30.0; jitter \
       = false };\n\
      \    handler;\n\
      \  }\n"
      (ts_pascal ^ "Payload") ("jobs." ^ snake) queue
  in
  let snippets =
    [
      {
        file = "app/http/controllers/";
        snippet =
          Printf.sprintf
            "Camavel_db.Jobs.enqueue tx Jobs.%s.spec { subject_id }" pascal;
      };
    ]
  in
  (Printf.sprintf "app/jobs/%s" snake, mli, ml, snippets)

let render_policy ~pascal ~snake =
  let base_snake = strip_suffix_if ~suffix:"_policy" snake in
  let file_stem = base_snake ^ "_policy" in
  let mod_name = String.capitalize_ascii file_stem in
  let mli =
    "open Camavel_http.Session\n\n\
     val view :\n\
    \  principal:Principal.t option ->\n\
    \  owner_id:Camavel_shared.Ids.User_id.t ->\n\
    \  Camavel.Gate.decision\n\n\
     val create : principal:Principal.t -> Camavel.Gate.decision\n\n\
     val update :\n\
    \  principal:Principal.t ->\n\
    \  owner_id:Camavel_shared.Ids.User_id.t ->\n\
    \  Camavel.Gate.decision\n\n\
     val delete :\n\
    \  principal:Principal.t ->\n\
    \  owner_id:Camavel_shared.Ids.User_id.t ->\n\
    \  Camavel.Gate.decision\n"
  in
  let ml =
    Printf.sprintf
      "open Camavel_http.Session\n\n\
       let view ~(principal : Principal.t option) ~owner_id =\n\
      \  match principal with\n\
      \  | Some p ->\n\
      \      Camavel.Gate.allow_if\n\
      \        (Camavel_shared.Ids.User_id.equal p.user_id owner_id)\n\
      \        ~reason:%S\n\
      \  | None -> Camavel.Gate.deny %S\n\n\
       let create ~(principal : Principal.t) =\n\
      \  ignore principal;\n\
      \  Camavel.Gate.allow\n\n\
       let update ~(principal : Principal.t) ~owner_id =\n\
      \  Camavel.Gate.allow_if\n\
      \    (Camavel_shared.Ids.User_id.equal principal.user_id owner_id)\n\
      \    ~reason:%S\n\n\
       let delete ~(principal : Principal.t) ~owner_id =\n\
      \  Camavel.Gate.allow_if\n\
      \    (Camavel_shared.Ids.User_id.equal principal.user_id owner_id)\n\
      \    ~reason:%S\n"
      (Printf.sprintf "You are not allowed to view this %s." pascal)
      (Printf.sprintf "Authentication is required to view this %s." pascal)
      (Printf.sprintf "You are not allowed to update this %s." pascal)
      (Printf.sprintf "You are not allowed to delete this %s." pascal)
  in
  let snippets =
    [
      {
        file = "app/http/controllers/";
        snippet =
          Printf.sprintf
            "Camavel.Gate.authorize (Policies.%s.update ~principal ~owner_id)"
            mod_name;
      };
    ]
  in
  (Printf.sprintf "app/policies/%s" file_stem, mli, ml, snippets)

let render_mail ~pascal:_ ~snake =
  let base_snake = strip_suffix_if ~suffix:"_mail" snake in
  let file_stem = base_snake ^ "_mail" in
  let mod_name = String.capitalize_ascii file_stem in
  let ts_base = to_ts_pascal base_snake in
  let mli =
    "type payload = {\n\
    \  recipient_email : string;\n\
    \  recipient_name : string option;\n\
    \  reference_id : string;\n\
     }\n\n\
     val contract : payload Camavel_shared.Contract.t\n\
     val mailable : payload Camavel.Mail.Mailable.t\n"
  in
  let ml =
    Printf.sprintf
      "module Html = Camavel_html\n\
       module Contract = Camavel_shared.Contract\n\n\
       type payload = {\n\
      \  recipient_email : string;\n\
      \  recipient_name : string option;\n\
      \  reference_id : string;\n\
       }\n\n\
       let contract : payload Contract.t =\n\
      \  Contract.object_ ~name:%S\n\
      \    (Contract.Obj.make (fun recipient_email recipient_name reference_id \
       ->\n\
      \         { recipient_email; recipient_name; reference_id })\n\
      \    |> Contract.Obj.field \"recipient_email\" Contract.string (fun p ->\n\
      \           p.recipient_email)\n\
      \    |> Contract.Obj.field \"recipient_name\"\n\
      \         (Contract.option Contract.string) (fun p -> p.recipient_name)\n\
      \    |> Contract.Obj.field \"reference_id\" Contract.string (fun p ->\n\
      \           p.reference_id))\n\n\
       let mailable : payload Camavel.Mail.Mailable.t =\n\
      \  Camavel.Mail.Mailable.make ~name:%S ~contract\n\
      \    ~idempotency_key:(fun p -> %S ^ \":\" ^ p.reference_id)\n\
      \    ~envelope:(fun p ->\n\
      \      match\n\
      \        Camavel.Mail.Address.make ?name:p.recipient_name \
       p.recipient_email\n\
      \      with\n\
      \      | Error (`Invalid_recipient r) -> Error (`Invalid_recipient r)\n\
      \      | Ok recipient ->\n\
      \          Camavel.Mail.Envelope.make ~to_:[ recipient ]\n\
      \            ~subject:(Printf.sprintf \"[%s] Reference %%s\" \
       p.reference_id)\n\
      \            ())\n\
      \    ~render_html:(fun ctx p ->\n\
      \      Html.html\n\
      \        [ Html.lang \"en\" ]\n\
      \        [\n\
      \          Html.head []\n\
      \            [\n\
      \              Html.meta [ Html.charset \"utf-8\" ];\n\
      \              Html.title [] [ Html.text (%S ^ \" - \" ^ ctx.app_name) ];\n\
      \            ];\n\
      \          Html.body []\n\
      \            [\n\
      \              Html.h1 [] [ Html.text %S ];\n\
      \              Html.p []\n\
      \                [\n\
      \                  Html.text\n\
      \                    (Printf.sprintf \"Reference %%s is ready in %%s.\"\n\
      \                       p.reference_id ctx.app_name);\n\
      \                ];\n\
      \            ];\n\
      \        ])\n\
      \    ~render_text:(fun ctx p ->\n\
      \      Printf.sprintf \"%s\\n\\nReference %%s is ready in %%s.\\n\"\n\
      \        p.reference_id ctx.app_name)\n\
      \    ()\n"
      (ts_base ^ "MailPayload") ("mail." ^ base_snake) base_snake ts_base
      ts_base ts_base ts_base
  in
  let snippets =
    [
      {
        file = "app/mail/mail_registry.ml";
        snippet =
          Printf.sprintf
            "Camavel.Mail.Outbox.register registry ~config ~mail %s.mailable"
            mod_name;
      };
      {
        file = "app/services/";
        snippet =
          Printf.sprintf
            "Camavel.Mail.queue tx Mail.%s.mailable { recipient_email; \
             recipient_name = None; reference_id }"
            mod_name;
      };
    ]
  in
  (Printf.sprintf "app/mail/%s" file_stem, mli, ml, snippets)

let command_name_of_kind = function
  | Controller _ -> "make:controller"
  | Request -> "make:request"
  | Model _ -> "make:model"
  | Job _ -> "make:job"
  | Policy -> "make:policy"
  | Mail -> "make:mail"

let is_under_dir ~dir path =
  let norm_dir = if String.ends_with ~suffix:"/" dir then dir else dir ^ "/" in
  String.starts_with ~prefix:norm_dir path

let validate_queue_option = function
  | Job { queue } -> (
      try
        Camavel_db.Jobs.validate_queue_name queue;
        Ok ()
      with Invalid_argument msg -> Error msg)
  | _ -> Ok ()

let run_make ?root_override ~kind ~raw_name ~force ~json:_ () =
  let command = command_name_of_kind kind in
  match validate_queue_option kind with
  | Error msg ->
      let err_item =
        { Cli_json.code = "invalid_queue_name"; message = msg; details = None }
      in
      let envelope = Cli_json.error_envelope ~command ~errors:[ err_item ] () in
      (Exit_code.Usage_error, envelope, [ msg ])
  | Ok () -> (
      match validate_module_name raw_name with
      | Error (`Path_traversal msg) ->
          let err_item =
            {
              Cli_json.code = "path_traversal_rejected";
              message = msg;
              details = Some (`Assoc [ ("input", `String raw_name) ]);
            }
          in
          let envelope =
            Cli_json.error_envelope ~command ~errors:[ err_item ] ()
          in
          (Exit_code.Usage_error, envelope, [ msg ])
      | Error (`Invalid_name msg) ->
          let err_item =
            {
              Cli_json.code = "invalid_generator_name";
              message = msg;
              details = Some (`Assoc [ ("input", `String raw_name) ]);
            }
          in
          let envelope =
            Cli_json.error_envelope ~command ~errors:[ err_item ] ()
          in
          (Exit_code.Usage_error, envelope, [ msg ])
      | Ok (pascal, snake) -> (
          match Project_context.detect ?start_dir:root_override () with
          | Error msg ->
              let err_item =
                {
                  Cli_json.code = "project_not_found";
                  message = msg;
                  details = None;
                }
              in
              let envelope =
                Cli_json.error_envelope ~command ~errors:[ err_item ] ()
              in
              (Exit_code.Usage_error, envelope, [ msg ])
          | Ok ctx -> (
              let rel_stem, raw_mli, raw_ml, snippets =
                match kind with
                | Controller { resource; html } ->
                    render_controller ~pascal ~snake ~resource ~html
                | Request -> render_request ~pascal ~snake
                | Model _ ->
                    render_model ~app_module:ctx.app_module ~pascal ~snake
                | Job { queue } -> render_job ~pascal ~snake ~queue
                | Policy -> render_policy ~pascal ~snake
                | Mail -> render_mail ~pascal ~snake
              in
              let rel_mli = rel_stem ^ ".mli" in
              let rel_ml = rel_stem ^ ".ml" in
              let abs_mli = Filename.concat ctx.app_root rel_mli in
              let abs_ml = Filename.concat ctx.app_root rel_ml in
              let app_dir = Filename.concat ctx.app_root "app" in
              if
                (not (is_under_dir ~dir:app_dir abs_mli))
                || not (is_under_dir ~dir:app_dir abs_ml)
              then
                let msg =
                  Printf.sprintf "Resolved generator target escapes %s." app_dir
                in
                let err_item =
                  {
                    Cli_json.code = "path_traversal_rejected";
                    message = msg;
                    details = Some (`Assoc [ ("input", `String raw_name) ]);
                  }
                in
                let envelope =
                  Cli_json.error_envelope ~command ~errors:[ err_item ] ()
                in
                (Exit_code.Usage_error, envelope, [ msg ])
              else
                let existing =
                  List.filter Sys.file_exists [ abs_mli; abs_ml ]
                in
                if existing <> [] && not force then
                  let rel_existing =
                    List.map
                      (fun p ->
                        let pfx = ctx.app_root ^ "/" in
                        if String.starts_with ~prefix:pfx p then
                          String.sub p (String.length pfx)
                            (String.length p - String.length pfx)
                        else p)
                      existing
                  in
                  let msg =
                    Printf.sprintf
                      "Target file(s) already exist (%s). Pass --force to \
                       overwrite."
                      (String.concat ", " rel_existing)
                  in
                  let err_item =
                    {
                      Cli_json.code = "target_already_exists";
                      message = msg;
                      details =
                        Some
                          (`Assoc
                             [
                               ( "existingFiles",
                                 `List
                                   (List.map (fun s -> `String s) rel_existing)
                               );
                             ]);
                    }
                  in
                  let envelope =
                    Cli_json.error_envelope ~command ~errors:[ err_item ] ()
                  in
                  (Exit_code.Validation_failed, envelope, [ msg ])
                else
                  let dune_rel_mli =
                    match ctx.layout with
                    | Project_context.Monorepo_starter -> "starter/" ^ rel_mli
                    | Project_context.Standalone_app -> rel_mli
                  in
                  let dune_rel_ml =
                    match ctx.layout with
                    | Project_context.Monorepo_starter -> "starter/" ^ rel_ml
                    | Project_context.Standalone_app -> rel_ml
                  in
                  match
                    ( format_with_ocamlformat ~dune_root:ctx.dune_root
                        ~rel_path:dune_rel_mli raw_mli,
                      format_with_ocamlformat ~dune_root:ctx.dune_root
                        ~rel_path:dune_rel_ml raw_ml )
                  with
                  | Error msg, _ | _, Error msg ->
                      let err_item =
                        {
                          Cli_json.code = "ocamlformat_failed";
                          message = msg;
                          details = None;
                        }
                      in
                      let envelope =
                        Cli_json.error_envelope ~command ~errors:[ err_item ] ()
                      in
                      (Exit_code.Runtime_io_error, envelope, [ msg ])
                  | Ok fmt_mli, Ok fmt_ml -> (
                      let migration_res =
                        match kind with
                        | Model { with_migration = true } -> (
                            let mig_name = "create_" ^ pluralize snake in
                            let opts : Camavel_migrations.Generator.options =
                              {
                                migrations_dir = ctx.migrations_dir;
                                name = mig_name;
                                tx_mode =
                                  Camavel_migrations.Splitter.Transactional;
                                numbering =
                                  Camavel_migrations.Generator.Utc_timestamp;
                                sqlite_override = true;
                                postgres_override = false;
                                now = None;
                              }
                            in
                            match Camavel_migrations.Generator.create opts with
                            | Ok gen ->
                                let pfx = ctx.app_root ^ "/" in
                                let rels =
                                  List.map
                                    (fun p ->
                                      if String.starts_with ~prefix:pfx p then
                                        String.sub p (String.length pfx)
                                          (String.length p - String.length pfx)
                                      else p)
                                    gen.created_files
                                in
                                Ok rels
                            | Error e -> Error e)
                        | _ -> Ok []
                      in
                      match migration_res with
                      | Error msg ->
                          let err_item =
                            {
                              Cli_json.code = "migration_generation_failed";
                              message = msg;
                              details = None;
                            }
                          in
                          let envelope =
                            Cli_json.error_envelope ~command
                              ~errors:[ err_item ] ()
                          in
                          (Exit_code.Runtime_io_error, envelope, [ msg ])
                      | Ok mig_files ->
                          write_file_atomic abs_mli fmt_mli;
                          write_file_atomic abs_ml fmt_ml;
                          let created_files = [ rel_mli; rel_ml ] @ mig_files in
                          let extra_fields =
                            match kind with
                            | Policy ->
                                [
                                  ("usesGate", `String "Camavel.Gate.decision");
                                ]
                            | _ -> []
                          in
                          let data =
                            `Assoc
                              ([
                                 ("moduleName", `String pascal);
                                 ( "createdFiles",
                                   `List
                                     (List.map
                                        (fun s -> `String s)
                                        created_files) );
                                 ("formattedWith", `String "ocamlformat 0.30.0");
                                 ( "registrationSnippets",
                                   `List
                                     (List.map
                                        (fun (s : registration_snippet) ->
                                          `Assoc
                                            [
                                              ("file", `String s.file);
                                              ("snippet", `String s.snippet);
                                            ])
                                        snippets) );
                               ]
                              @ extra_fields)
                          in
                          let envelope = Cli_json.ok_envelope ~command ~data in
                          let human =
                            List.map
                              (fun f -> Printf.sprintf "Created %s" f)
                              created_files
                          in
                          (Exit_code.Ok, envelope, human)))))

let json_flag =
  Cmdliner.Arg.(
    value & flag
    & info [ "json" ] ~doc:"Emit deterministic schemaVersion 1 JSON on stdout.")

let force_flag =
  Cmdliner.Arg.(
    value & flag
    & info [ "force" ] ~doc:"Overwrite existing target files if present.")

let root_arg =
  Cmdliner.Arg.(
    value
    & opt (some string) None
    & info [ "root" ] ~docv:"DIR"
        ~doc:"Project root directory override (defaults to cwd walk-up).")

let name_arg =
  Cmdliner.Arg.(
    required
    & pos 0 (some string) None
    & info [] ~docv:"NAME" ~doc:"PascalCase OCaml module name.")

let make_controller_entry : Subcommand_registry.entry =
  let name = "make:controller" in
  let synopsis = "Generate a new HTTP controller module." in
  let resource_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "resource" ]
          ~doc:
            "Generate full CRUD resource handlers \
             (index/create/store/edit/update/destroy).")
  in
  let html_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "html" ]
          ~doc:"Render responses with Camavel_html instead of Inertia v3.")
  in
  let action json force root_override raw_name resource html =
    run_make ?root_override
      ~kind:(Controller { resource; html })
      ~raw_name ~force ~json ()
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ force_flag $ root_arg $ name_arg
        $ resource_flag $ html_flag)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }

let make_request_entry : Subcommand_registry.entry =
  let name = "make:request" in
  let synopsis = "Generate a new request validation module." in
  let action json force root_override raw_name =
    run_make ?root_override ~kind:Request ~raw_name ~force ~json ()
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ force_flag $ root_arg $ name_arg)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }

let make_model_entry : Subcommand_registry.entry =
  let name = "make:model" in
  let synopsis = "Generate a new domain model module." in
  let migration_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "migration" ]
          ~doc:
            "Also generate a companion SQL migration and .sqlite.sql override.")
  in
  let action json force root_override raw_name with_migration =
    run_make ?root_override
      ~kind:(Model { with_migration })
      ~raw_name ~force ~json ()
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ force_flag $ root_arg $ name_arg
        $ migration_flag)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }

let make_job_entry : Subcommand_registry.entry =
  let name = "make:job" in
  let synopsis = "Generate a new background job module." in
  let queue_arg =
    Cmdliner.Arg.(
      value & opt string "default"
      & info [ "queue" ] ~docv:"QUEUE" ~doc:"Target background job queue name.")
  in
  let action json force root_override raw_name queue =
    run_make ?root_override ~kind:(Job { queue }) ~raw_name ~force ~json ()
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ force_flag $ root_arg $ name_arg $ queue_arg)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }

let make_policy_entry : Subcommand_registry.entry =
  let name = "make:policy" in
  let synopsis = "Generate a new authorization policy module." in
  let action json force root_override raw_name =
    run_make ?root_override ~kind:Policy ~raw_name ~force ~json ()
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ force_flag $ root_arg $ name_arg)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }

let make_mail_entry : Subcommand_registry.entry =
  let name = "make:mail" in
  let synopsis = "Generate a new mailable module." in
  let action json force root_override raw_name =
    run_make ?root_override ~kind:Mail ~raw_name ~force ~json ()
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ force_flag $ root_arg $ name_arg)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }

let subcommands =
  [
    make_controller_entry;
    make_request_entry;
    make_model_entry;
    make_job_entry;
    make_policy_entry;
    make_mail_entry;
  ]
