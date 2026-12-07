type validated = { file : Camavel_http.Multipart.staged_file }

val upload_limits : Camavel_http.Multipart.limits
val validate : Camavel_http.Multipart.parsed -> validated Camavel.Validation.t
