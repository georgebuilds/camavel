module Fe = Validation.Field_errors
module Patch = Camavel_shared.Patch

let default_max_bytes = 65_536

let contains_ci ~needle haystack =
  let h = String.lowercase_ascii haystack in
  let n = String.lowercase_ascii needle in
  let hlen = String.length h in
  let nlen = String.length n in
  if nlen = 0 then true
  else if nlen > hlen then false
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub h i nlen = n then true
      else loop (i + 1)
    in
    loop 0

let media_type_of_content_type raw =
  let main =
    match String.index_opt raw ';' with
    | Some idx -> String.sub raw 0 idx
    | None -> raw
  in
  String.lowercase_ascii (String.trim main)

let is_json_media_type mt =
  String.equal mt "application/json" || String.ends_with ~suffix:"+json" mt

let is_form_media_type mt = String.equal mt "application/x-www-form-urlencoded"

let humanize_key key =
  let len = String.length key in
  if len = 0 then "Field"
  else
    let buf = Buffer.create len in
    for i = 0 to len - 1 do
      let c = key.[i] in
      if c = '_' || c = '.' then Buffer.add_char buf ' '
      else if i = 0 then Buffer.add_char buf (Char.uppercase_ascii c)
      else Buffer.add_char buf c
    done;
    Buffer.contents buf

module Raw_input = struct
  type format = Json_object | Form_urlencoded

  type t =
    | Json of (string * Yojson.Safe.t) list
    | Form of (string * string list) list

  let of_json_assoc kvs = Json kvs
  let of_form_fields fields = Form fields
  let format = function Json _ -> Json_object | Form _ -> Form_urlencoded

  let has_key raw key =
    match raw with
    | Json kvs -> List.mem_assoc key kvs
    | Form fields -> List.mem_assoc key fields

  let form_first fields key =
    match List.assoc_opt key fields with Some (v :: _) -> Some v | _ -> None

  let field_opt raw key =
    match raw with
    | Json kvs -> (
        match List.assoc_opt key kvs with
        | None | Some `Null -> Ok None
        | Some (`String s) -> Ok (Some s)
        | Some _ ->
            Validation.error key
              (Printf.sprintf "%s must be a string." (humanize_key key)))
    | Form fields -> Ok (form_first fields key)

  let bool_field raw ?(default = false) key =
    match raw with
    | Json kvs -> (
        match List.assoc_opt key kvs with
        | None | Some `Null -> Ok default
        | Some (`Bool b) -> Ok b
        | Some (`String s) ->
            if String.trim s = "" then Ok default
            else Validation.bool_string ~field:key s
        | Some _ ->
            Validation.error key
              (Printf.sprintf "%s must be a boolean." (humanize_key key)))
    | Form fields -> (
        match form_first fields key with
        | None -> Ok default
        | Some s when String.trim s = "" -> Ok default
        | Some s -> Validation.bool_string ~field:key s)

  let int32_count_field raw key =
    match raw with
    | Json kvs -> (
        match List.assoc_opt key kvs with
        | None | Some `Null ->
            Validation.error key
              (Printf.sprintf "%s is required." (humanize_key key))
        | Some (`Int n) ->
            if n < 1 || Int64.of_int n > Int64.of_int32 Int32.max_int then
              Validation.error key
                (Printf.sprintf "%s must be a positive integer."
                   (humanize_key key))
            else
              Validation.of_result ~field:key
                (Camavel_shared.Id.Int32_count.of_int32 (Int32.of_int n))
        | Some (`Intlit s) | Some (`String s) ->
            Validation.int32_positive ~field:key s
        | Some _ ->
            Validation.error key
              (Printf.sprintf "%s must be a positive integer."
                 (humanize_key key)))
    | Form fields -> (
        match form_first fields key with
        | None ->
            Validation.error key
              (Printf.sprintf "%s is required." (humanize_key key))
        | Some s -> Validation.int32_positive ~field:key s)

  let patch_string_field raw key =
    match raw with
    | Json kvs -> (
        match List.assoc_opt key kvs with
        | None -> Ok Patch.Keep
        | Some `Null -> Ok Patch.Clear
        | Some (`String s) -> Ok (Patch.Set s)
        | Some _ ->
            Validation.error key
              (Printf.sprintf "%s must be a string or null." (humanize_key key))
        )
    | Form fields -> (
        let mode_raw = form_first fields (key ^ "_mode") in
        let value_raw = form_first fields key in
        match mode_raw with
        | Some _ ->
            Ok (Camavel_html.Forms.parse_patch_mode ~mode_raw ~value_raw)
        | None -> (
            match value_raw with
            | Some v -> Ok (Patch.Set v)
            | None -> Ok Patch.Keep))
end

type parse_failure =
  | Payload_too_large of int
  | Unsupported_media_type of string option
  | Malformed_body of Fe.t

let decode_raw ?(max_bytes = default_max_bytes) req =
  let ct_opt = Camavel_http.Request.header req "Content-Type" in
  match ct_opt with
  | None -> Error (Unsupported_media_type None)
  | Some raw_ct ->
      let mt = media_type_of_content_type raw_ct in
      if is_json_media_type mt then
        match Camavel_http.Request.read_body ~max_bytes req with
        | Error (`Payload_too_large observed) ->
            Error (Payload_too_large observed)
        | Ok body -> (
            match Yojson.Safe.from_string body with
            | `Assoc kvs -> Ok (Raw_input.of_json_assoc kvs)
            | _ ->
                Error
                  (Malformed_body
                     (Fe.singleton "_body" "Expected a JSON object payload."))
            | exception Yojson.Json_error msg ->
                Error
                  (Malformed_body
                     (Fe.singleton "_body" ("Malformed JSON payload: " ^ msg))))
      else if is_form_media_type mt then
        match Camavel_http.Request.read_body ~max_bytes req with
        | Error (`Payload_too_large observed) ->
            Error (Payload_too_large observed)
        | Ok body ->
            let fields = Uri.query_of_encoded body in
            Ok (Raw_input.of_form_fields fields)
      else Error (Unsupported_media_type (Some raw_ct))

let validate_raw ?max_bytes req validator =
  match decode_raw ?max_bytes req with
  | Error (Payload_too_large n) -> Error (`Payload_too_large n)
  | Error (Unsupported_media_type ct) -> Error (`Unsupported_media_type ct)
  | Error (Malformed_body errs) -> Error (`Invalid errs)
  | Ok raw -> (
      match validator raw with
      | Ok v -> Ok v
      | Error errs -> Error (`Invalid errs))

let field_errors_of_contract_errors
    (errs : Camavel_http.Contract_yojson.decode_error list) : Fe.t =
  List.fold_left
    (fun acc (e : Camavel_http.Contract_yojson.decode_error) ->
      let field =
        match e.path with [] -> "_body" | parts -> String.concat "." parts
      in
      Fe.add field e.message acc)
    Fe.empty errs

let validate_contract ?(max_bytes = default_max_bytes) contract validator req =
  match Camavel_http.Request.header req "Content-Type" with
  | None -> Error (`Unsupported_media_type None)
  | Some raw_ct -> (
      let mt = media_type_of_content_type raw_ct in
      if not (is_json_media_type mt) then
        Error (`Unsupported_media_type (Some raw_ct))
      else
        match Camavel_http.Request.read_body ~max_bytes req with
        | Error (`Payload_too_large observed) ->
            Error (`Payload_too_large observed)
        | Ok body -> (
            match Yojson.Safe.from_string body with
            | exception Yojson.Json_error msg ->
                Error
                  (`Invalid
                     (Fe.singleton "_body" ("Malformed JSON payload: " ^ msg)))
            | json -> (
                match Camavel_http.Contract_yojson.decode contract json with
                | Error errs ->
                    Error (`Invalid (field_errors_of_contract_errors errs))
                | Ok raw_val -> (
                    match validator raw_val with
                    | Ok domain_val -> Ok domain_val
                    | Error errs -> Error (`Invalid errs)))))

let expects_json_api req =
  let path = Camavel_http.Request.path req in
  if String.starts_with ~prefix:"/api/" path || String.equal path "/api" then
    true
  else if Camavel_inertia.is_inertia_request req || Camavel_html.is_htmx req
  then false
  else
    match Camavel_http.Request.header req "Accept" with
    | Some accept -> contains_ci ~needle:"application/json" accept
    | None -> false

let validation_json_envelope (errs : Fe.t) : Yojson.Safe.t =
  let assoc = Fe.to_assoc errs in
  let fields_json =
    `Assoc
      (List.map
         (fun (field, msgs) ->
           (field, `List (List.map (fun m -> `String m) msgs)))
         assoc)
  in
  let first_errors_json =
    `Assoc
      (List.filter_map
         (fun (field, msgs) ->
           match msgs with hd :: _ -> Some (field, `String hd) | [] -> None)
         assoc)
  in
  `Assoc
    [
      ("error", `String "validation_failed");
      ("message", `String "The given data was invalid.");
      ("fields", fields_json);
      ("firstErrors", first_errors_json);
    ]

let invalid_response ?session ?(fallback_url = "/") ?htmx_render req errs =
  if expects_json_api req then
    Camavel_http.Response.json Camavel_http.Status.unprocessable
      (validation_json_envelope errs)
  else if Camavel_html.is_htmx_fragment req then
    let node =
      match htmx_render with
      | Some render -> render errs
      | None -> Camavel_html.Forms.error_summary (Fe.to_assoc errs)
    in
    Camavel_http.Response.html Camavel_http.Status.unprocessable
      (Camavel_html.to_string node)
    |> Camavel_html.Hx.with_reswap `Outer_html
  else
    match session with
    | Some s ->
        Camavel_inertia.redirect_with_errors ~session:s ~req
          ~fallback:fallback_url (Fe.to_assoc errs)
    | None ->
        Camavel_http.Response.json Camavel_http.Status.unprocessable
          (validation_json_envelope errs)

type version_conflict = {
  resource : string;
  id : string;
  expected_version : Camavel_shared.Id.Int32_count.t;
  actual_version : Camavel_shared.Id.Int32_count.t;
  latest_json : Yojson.Safe.t;
  message : string;
}

let conflict_json_envelope (c : version_conflict) : Yojson.Safe.t =
  let expected_v =
    Int32.to_int (Camavel_shared.Id.Int32_count.to_int32 c.expected_version)
  in
  let actual_v =
    Int32.to_int (Camavel_shared.Id.Int32_count.to_int32 c.actual_version)
  in
  `Assoc
    [
      ("error", `String "version_conflict");
      ("message", `String c.message);
      ("resource", `String c.resource);
      ("id", `String c.id);
      ("expectedVersion", `Int expected_v);
      ("actualVersion", `Int actual_v);
      ("latest", c.latest_json);
    ]

let default_conflict_html (c : version_conflict) =
  Camavel_html.div
    [
      Camavel_html.role "alert";
      Camavel_html.class_ "cm-error-summary";
      Camavel_html.data "state" "conflict";
    ]
    [ Camavel_html.p [] [ Camavel_html.txt c.message ] ]

let conflict_response ?session ?(fallback_url = "/") ?htmx_render req
    (c : version_conflict) =
  if expects_json_api req then
    Camavel_http.Response.json Camavel_http.Status.conflict
      (conflict_json_envelope c)
  else if Camavel_html.is_htmx_fragment req then
    let node =
      match htmx_render with
      | Some render -> render c
      | None -> default_conflict_html c
    in
    Camavel_http.Response.html Camavel_http.Status.conflict
      (Camavel_html.to_string node)
    |> Camavel_html.Hx.with_reswap `Outer_html
  else
    match session with
    | Some s ->
        let expected_v =
          Int32.to_int
            (Camavel_shared.Id.Int32_count.to_int32 c.expected_version)
        in
        let actual_v =
          Int32.to_int (Camavel_shared.Id.Int32_count.to_int32 c.actual_version)
        in
        Camavel_http.Session.put_flash s ~key:"conflict"
          (`Assoc
             [
               ("resource", `String c.resource);
               ("id", `String c.id);
               ("expectedVersion", `Int expected_v);
               ("actualVersion", `Int actual_v);
             ]);
        Camavel_inertia.redirect_with_errors ~session:s ~req
          ~fallback:fallback_url
          [ ("version", [ c.message ]) ]
    | None ->
        Camavel_http.Response.json Camavel_http.Status.conflict
          (conflict_json_envelope c)

let unsupported_media_type_response ct_opt =
  let msg =
    match ct_opt with
    | Some ct -> Printf.sprintf "Unsupported Content-Type: %s." ct
    | None -> "Missing Content-Type header."
  in
  Camavel_http.Response.json Camavel_http.Status.unsupported_media_type
    (`Assoc
       [ ("error", `String "unsupported_media_type"); ("message", `String msg) ])

let finish_precognition_or_run ?max_bytes ?session ?fallback_url ?htmx_render
    ?check_readonly ~req ~on_submit validated =
  let is_precog = Camavel_inertia.Precognition.is_precognition_request req in
  match validated with
  | Error (`Payload_too_large _) ->
      let resp =
        Camavel_http.Response.content_too_large_for_request ?max_bytes req
      in
      if is_precog then Camavel_inertia.Precognition.mark_response resp
      else resp
  | Error (`Unsupported_media_type ct_opt) ->
      let resp = unsupported_media_type_response ct_opt in
      if is_precog then Camavel_inertia.Precognition.mark_response resp
      else resp
  | Error (`Invalid errs) ->
      if is_precog then Camavel_inertia.Precognition.respond ~req (Error errs)
      else invalid_response ?session ?fallback_url ?htmx_render req errs
  | Ok domain -> (
      let checked =
        match check_readonly with
        | None -> Ok domain
        | Some check -> (
            match check domain with
            | Ok () -> Ok domain
            | Error errs -> Error errs)
      in
      if is_precog then Camavel_inertia.Precognition.respond ~req checked
      else
        match checked with
        | Ok valid_domain -> on_submit valid_domain
        | Error errs ->
            invalid_response ?session ?fallback_url ?htmx_render req errs)

let precognition_or_run_raw ?max_bytes ?session ?fallback_url ?htmx_render
    ?check_readonly ~req ~validate ~on_submit () =
  let validated = validate_raw ?max_bytes req validate in
  finish_precognition_or_run ?max_bytes ?session ?fallback_url ?htmx_render
    ?check_readonly ~req ~on_submit validated

let precognition_or_run_contract ?max_bytes ?session ?fallback_url ?htmx_render
    ?check_readonly ~req ~contract ~validate ~on_submit () =
  let validated = validate_contract ?max_bytes contract validate req in
  finish_precognition_or_run ?max_bytes ?session ?fallback_url ?htmx_render
    ?check_readonly ~req ~on_submit validated
