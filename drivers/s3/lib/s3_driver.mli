type credentials = {
  access_key_id : string;
  secret_access_key : string;
  region : string;
}

val sha256_hex : string -> string

val sign_sigv4_authorization :
  credentials:credentials ->
  amz_date:string ->
  date_stamp:string ->
  http_method:string ->
  canonical_uri:string ->
  payload_sha256_hex:string ->
  host:string ->
  string
