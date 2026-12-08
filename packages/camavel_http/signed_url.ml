(* MIT License. HKDF-HMAC-SHA256 signed temporary URLs. *)

type error = [ `Malformed | `Invalid_signature | `Expired ]

let signature_param = "signature"
let expires_param = "expires"
let subkey_context = "camavel.signed_url.v1"

let error_to_string = function
  | `Malformed -> "Signed URL is malformed."
  | `Invalid_signature -> "Signed URL signature is invalid."
  | `Expired -> "Signed URL has expired."

let pp_error fmt err = Format.pp_print_string fmt (error_to_string err)

let has_control s =
  let rec loop i =
    if i >= String.length s then false
    else
      let c = Char.code s.[i] in
      if c < 0x20 || c = 0x7f then true else loop (i + 1)
  in
  loop 0

let is_reserved_key key =
  String.equal key signature_param || String.equal key expires_param

let compare_pair (ak, av) (bk, bv) =
  match String.compare ak bk with 0 -> String.compare av bv | c -> c

let flatten_query query =
  List.concat_map
    (fun (key, values) ->
      match values with
      | [] -> [ (key, "") ]
      | _ -> List.map (fun value -> (key, value)) values)
    query

let sorted_query query = List.sort compare_pair query

let encoded_canonical_query query =
  query |> sorted_query
  |> List.map (fun (key, value) -> (key, [ value ]))
  |> Uri.encoded_of_query

let normalize_path path =
  if String.length path = 0 || path.[0] <> '/' then
    invalid_arg "Camavel_http.Signed_url: path must be an absolute URL path";
  if String.starts_with ~prefix:"//" path then
    invalid_arg "Camavel_http.Signed_url: path must not be network-relative";
  if String.contains path '?' || String.contains path '#' then
    invalid_arg
      "Camavel_http.Signed_url: pass query parameters separately from path";
  if has_control path then
    invalid_arg "Camavel_http.Signed_url: path contains control characters";
  let uri = Uri.of_string path in
  if Option.is_some (Uri.scheme uri) || Option.is_some (Uri.host uri) then
    invalid_arg "Camavel_http.Signed_url: path must not be an absolute URL";
  Uri.path uri

let parse_base_url = function
  | None -> Uri.empty
  | Some raw ->
      let trimmed = String.trim raw in
      if String.length trimmed = 0 then Uri.empty
      else
        let uri = Uri.of_string trimmed in
        let scheme = Option.map String.lowercase_ascii (Uri.scheme uri) in
        let valid_scheme =
          match scheme with Some ("http" | "https") -> true | _ -> false
        in
        let valid_path =
          match Uri.path uri with "" | "/" -> true | _ -> false
        in
        if
          (not valid_scheme)
          || Option.is_none (Uri.host uri)
          || Option.is_some (Uri.userinfo uri)
          || Option.is_some (Uri.verbatim_query uri)
          || Option.is_some (Uri.fragment uri)
          || not valid_path
        then
          invalid_arg
            "Camavel_http.Signed_url: base_url must be an HTTP(S) origin \
             without userinfo, path, query, or fragment";
        uri

let validate_query query =
  List.iter
    (fun (key, _) ->
      if is_reserved_key key then
        invalid_arg
          "Camavel_http.Signed_url: expires and signature are reserved query \
           keys")
    query

let canonical_representation ~meth ~path ~expires query =
  String.concat "\n"
    [
      Method.to_string meth;
      path;
      Int64.to_string expires;
      encoded_canonical_query query;
    ]

let signing_key ~app_key =
  Secret.derive_subkey app_key ~context:subkey_context ~bytes_len:32

let signature_for ~app_key canonical =
  Digestif.SHA256.(hmac_string ~key:(signing_key ~app_key) canonical)
  |> Digestif.SHA256.to_raw_string

let encode_signature raw =
  Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet raw

let sign ~app_key ?base_url ?(query = []) ~meth ~path ~expires () =
  if Int64.compare expires 0L < 0 then
    invalid_arg "Camavel_http.Signed_url.sign: expires must be non-negative";
  validate_query query;
  let base = parse_base_url base_url in
  let path = normalize_path path in
  let query = sorted_query query in
  let canonical = canonical_representation ~meth ~path ~expires query in
  let signature = signature_for ~app_key canonical |> encode_signature in
  let output_query =
    List.map (fun (key, value) -> (key, [ value ])) query
    @ [
        (expires_param, [ Int64.to_string expires ]);
        (signature_param, [ signature ]);
      ]
  in
  Uri.with_uri ~path:(Some path) ~query:(Some output_query) ~fragment:None base
  |> Uri.to_string

let temporary ~app_key ?base_url ?query ~meth ~path ~now ~ttl_s () =
  if Int64.compare now 0L < 0 then
    invalid_arg "Camavel_http.Signed_url.temporary: now must be non-negative";
  if ttl_s <= 0 then
    invalid_arg "Camavel_http.Signed_url.temporary: ttl_s must be positive";
  let ttl = Int64.of_int ttl_s in
  if Int64.compare now (Int64.sub Int64.max_int ttl) > 0 then
    invalid_arg "Camavel_http.Signed_url.temporary: expiry overflows int64";
  let expires = Int64.add now ttl in
  sign ~app_key ?base_url ?query ~meth ~path ~expires ()

let decode_signature encoded =
  if String.length encoded <> 43 then None
  else
    let valid_chars =
      let ok = ref true in
      String.iter
        (function
          | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' -> ()
          | _ -> ok := false)
        encoded;
      !ok
    in
    if not valid_chars then None
    else
      match
        Base64.decode ~pad:false ~alphabet:Base64.uri_safe_alphabet encoded
      with
      | Ok raw
        when String.length raw = 32
             && String.equal (encode_signature raw) encoded ->
          Some raw
      | _ -> None

let values_for_key key query =
  List.filter_map
    (fun (candidate, value) ->
      if String.equal candidate key then Some value else None)
    query

let verify ~app_key ~meth ~now target =
  try
    let uri = Uri.of_string target in
    if Option.is_some (Uri.fragment uri) then Error `Malformed
    else
      let query = flatten_query (Uri.query uri) in
      match
        ( values_for_key expires_param query,
          values_for_key signature_param query )
      with
      | [ expires_raw ], [ signature_raw ] -> (
          match
            (Int64.of_string_opt expires_raw, decode_signature signature_raw)
          with
          | Some expires, Some provided_signature
            when Int64.compare expires 0L >= 0
                 && String.equal (Int64.to_string expires) expires_raw ->
              let path = match Uri.path uri with "" -> "/" | path -> path in
              let original_query =
                List.filter (fun (key, _) -> not (is_reserved_key key)) query
              in
              let canonical =
                canonical_representation ~meth ~path ~expires original_query
              in
              let expected_signature = signature_for ~app_key canonical in
              let signature_matches =
                Eqaf.equal expected_signature provided_signature
              in
              if not signature_matches then Error `Invalid_signature
              else if Int64.compare now expires >= 0 then Error `Expired
              else Ok ()
          | _ -> Error `Malformed)
      | _ -> Error `Malformed
  with _ -> Error `Malformed

let verify_request ~app_key ~now req =
  verify ~app_key ~meth:(Request.meth req) ~now (Request.raw_target req)
