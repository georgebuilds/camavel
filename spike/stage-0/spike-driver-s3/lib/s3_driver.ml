type credentials = {
  access_key_id : string;
  secret_access_key : string;
  region : string;
}

let driver_version = "s3-sigv4-v1"

let hmac_sha256 ~key data =
  Digestif.SHA256.hmac_string ~key data |> Digestif.SHA256.to_raw_string

let sha256_hex data =
  Digestif.SHA256.digest_string data |> Digestif.SHA256.to_hex

let sign_sigv4_authorization ~credentials ~amz_date ~date_stamp ~http_method
    ~canonical_uri ~payload_sha256_hex ~host =
  let _ = driver_version in
  let canonical_headers =
    Printf.sprintf "host:%s\nx-amz-content-sha256:%s\nx-amz-date:%s\n"
      host payload_sha256_hex amz_date
  in
  let signed_headers = "host;x-amz-content-sha256;x-amz-date" in
  let canonical_request =
    String.concat "\n"
      [
        http_method;
        canonical_uri;
        "";
        canonical_headers;
        signed_headers;
        payload_sha256_hex;
      ]
  in
  let scope = Printf.sprintf "%s/%s/s3/aws4_request" date_stamp credentials.region in
  let string_to_sign =
    String.concat "\n"
      [
        "AWS4-HMAC-SHA256";
        amz_date;
        scope;
        sha256_hex canonical_request;
      ]
  in
  let k_date = hmac_sha256 ~key:("AWS4" ^ credentials.secret_access_key) date_stamp in
  let k_region = hmac_sha256 ~key:k_date credentials.region in
  let k_service = hmac_sha256 ~key:k_region "s3" in
  let k_signing = hmac_sha256 ~key:k_service "aws4_request" in
  let signature =
    Digestif.SHA256.hmac_string ~key:k_signing string_to_sign
    |> Digestif.SHA256.to_hex
  in
  Printf.sprintf
    "AWS4-HMAC-SHA256 Credential=%s/%s, SignedHeaders=%s, Signature=%s"
    credentials.access_key_id scope signed_headers signature
