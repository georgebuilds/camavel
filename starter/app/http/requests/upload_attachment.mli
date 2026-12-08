(* MIT License. Multipart attachment upload validation request. *)

type validated = {
  file : Camavel_http.Multipart.staged_file;
  visibility : Models.Attachments.visibility;
}

val upload_limits : Camavel_http.Multipart.limits
(** [{ max_files = 1; max_fields = 12; max_field_bytes = 4096; max_file_bytes =
     10_485_760L; max_total_bytes = 10_616_832; allowed_mimes =
     Mime_sniff.default_allowlist; max_image_width =
     Mime_sniff.default_max_image_width; max_image_height =
     Mime_sniff.default_max_image_height }] *)

val validate : Camavel_http.Multipart.parsed -> validated Camavel.Validation.t
(** Validates a parsed multipart payload using [Camavel.Validation.Syntax]:
    - Requires exactly one file part under field ["file"] (accumulating
      ["Please choose a file to upload."] when absent).
    - Decodes optional ["visibility"] field (defaulting to [Team], accepting
      ["private"] or ["team"], and returning a field error on ["visibility"]
      otherwise). *)
