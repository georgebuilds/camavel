(* MIT License. Inertia v3 Precognition header negotiation and response helpers. *)

module Http = Camavel_http

let is_precognition_request req =
  match Http.Request.header req "Precognition" with
  | Some v -> String.equal (String.lowercase_ascii (String.trim v)) "true"
  | None -> false

let validate_only_fields req =
  match Http.Request.header req "Precognition-Validate-Only" with
  | None -> None
  | Some raw ->
      let fields =
        String.split_on_char ',' raw
        |> List.map String.trim
        |> List.filter (fun s -> String.length s > 0)
      in
      Some fields

let matches_validate_only_key names key =
  String.equal key "_body"
  || List.exists
       (fun p -> String.equal key p || String.starts_with ~prefix:(p ^ ".") key)
       names

let filter_field_errors ~only errs =
  match only with
  | None -> errs
  | Some names ->
      Http.Field_errors.to_assoc errs
      |> List.filter (fun (k, _) -> matches_validate_only_key names k)
      |> Http.Field_errors.of_assoc

let mark_response resp =
  resp
  |> Http.Response.with_header "Precognition" "true"
  |> Http.Response.add_vary "Precognition"

let success_response () =
  Http.Response.empty Http.Status.no_content
  |> Http.Response.with_header "Precognition" "true"
  |> Http.Response.with_header "Precognition-Success" "true"
  |> Http.Response.add_vary "Precognition"

let default_summary_message errs =
  match Http.Field_errors.to_assoc errs with
  | (_, first :: _) :: _ -> first
  | _ -> "The given data was invalid."

let validation_error_response ?message errs =
  let msg =
    match message with Some m -> m | None -> default_summary_message errs
  in
  let errors_json =
    `Assoc
      (Http.Field_errors.to_assoc errs
      |> List.map (fun (field, msgs) ->
          (field, `List (List.map (fun m -> `String m) msgs))))
  in
  let body = `Assoc [ ("message", `String msg); ("errors", errors_json) ] in
  Http.Response.json Http.Status.unprocessable body |> mark_response

let respond ~req res =
  match res with
  | Ok _ -> success_response ()
  | Error errs ->
      let filtered =
        filter_field_errors ~only:(validate_only_fields req) errs
      in
      if Http.Field_errors.is_empty filtered then success_response ()
      else validation_error_response filtered
