(* MIT License. Multipart attachment upload validation request. *)

type validated = {
  file : Camavel_http.Multipart.staged_file;
  visibility : Models.Attachments.visibility;
}

let upload_limits : Camavel_http.Multipart.limits =
  {
    max_files = 1;
    max_fields = 12;
    max_field_bytes = 4096;
    max_file_bytes = 10_485_760L;
    max_total_bytes = 10_616_832;
    allowed_mimes = Camavel_http.Mime_sniff.default_allowlist;
    max_image_width = Camavel_http.Mime_sniff.default_max_image_width;
    max_image_height = Camavel_http.Mime_sniff.default_max_image_height;
  }

let validate_file (parsed : Camavel_http.Multipart.parsed) =
  let matching =
    List.filter
      (fun (f : Camavel_http.Multipart.staged_file) ->
        String.equal f.field_name "file")
      parsed.files
  in
  match matching with
  | [ single ] -> Camavel.Validation.ok single
  | [] -> Camavel.Validation.error "file" "Please choose a file to upload."
  | _ -> Camavel.Validation.error "file" "Upload one file at a time."

let validate_visibility (parsed : Camavel_http.Multipart.parsed) =
  match List.assoc_opt "visibility" parsed.fields with
  | None -> Camavel.Validation.ok Models.Attachments.Team
  | Some raw when String.trim raw = "" ->
      Camavel.Validation.ok Models.Attachments.Team
  | Some raw ->
      Camavel.Validation.of_result ~field:"visibility"
        (Models.Attachments.visibility_of_string raw)

let validate (parsed : Camavel_http.Multipart.parsed) =
  let open Camavel.Validation.Syntax in
  let+ file = validate_file parsed
  and+ visibility = validate_visibility parsed in
  { file; visibility }
