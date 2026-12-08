(* MIT License. Streaming 5 MiB multipart validator for ticket evidence attachments. *)

type validated = { file : Camavel_http.Multipart.staged_file }

let upload_limits : Camavel_http.Multipart.limits =
  {
    max_files = 1;
    max_fields = 8;
    max_field_bytes = 4096;
    max_file_bytes = 5_242_880L;
    max_total_bytes = 5_373_952;
    allowed_mimes = Camavel_http.Mime_sniff.default_allowlist;
    max_image_width = Camavel_http.Mime_sniff.default_max_image_width;
    max_image_height = Camavel_http.Mime_sniff.default_max_image_height;
  }

let validate (parsed : Camavel_http.Multipart.parsed) =
  let matching =
    List.filter
      (fun (f : Camavel_http.Multipart.staged_file) ->
        String.equal f.field_name "file")
      parsed.files
  in
  match matching with
  | [ file ] -> Camavel.Validation.ok { file }
  | [] -> Camavel.Validation.error "file" "Please choose an evidence file."
  | _ -> Camavel.Validation.error "file" "Upload one file at a time."
