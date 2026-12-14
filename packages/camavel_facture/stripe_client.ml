(* MIT License. Stripe REST transport over injected Camavel_http.Client.t. *)

let default_api_version = "2026-09-30.endive"
let default_api_base = "https://api.stripe.com"
let default_webhook_queue = "billing"
let default_webhook_tolerance_s = Camavel_http.Webhook_sig.default_tolerance_s
let default_webhook_max_body_bytes = 262_144

type key_mode = Test | Live

let key_mode_to_string = function Test -> "test" | Live -> "live"
let equal_key_mode a b = a = b
let pp_key_mode fmt m = Format.pp_print_string fmt (key_mode_to_string m)

type environment = Development | Test_env | Staging | Production

let environment_to_string = function
  | Development -> "development"
  | Test_env -> "test"
  | Staging -> "staging"
  | Production -> "production"

let equal_environment a b = a = b
let pp_environment fmt e = Format.pp_print_string fmt (environment_to_string e)

type execution_mode = Jobs_queue of { queue : string } | Inline_in_request

let equal_execution_mode a b =
  match (a, b) with
  | Jobs_queue x, Jobs_queue y -> String.equal x.queue y.queue
  | Inline_in_request, Inline_in_request -> true
  | _ -> false

let pp_execution_mode fmt = function
  | Jobs_queue { queue } -> Format.fprintf fmt "Jobs_queue(%s)" queue
  | Inline_in_request -> Format.pp_print_string fmt "Inline_in_request"

type config_error =
  | Invalid_secret_key_prefix
  | Test_key_forbidden_in_production
  | Webhook_verification_disabled_in_production
  | Inline_execution_forbidden_in_production
  | Invalid_webhook_tolerance of int
  | Invalid_webhook_max_body_bytes of int
  | Invalid_api_version of string
  | Invalid_api_base of string
  | Invalid_queue_name of string

let sanitize_api_base_for_error raw =
  let cleaned =
    String.map
      (fun c ->
        let code = Char.code c in
        if code < 0x20 || code = 0x7f then '_' else c)
      raw
  in
  let uri = Uri.of_string cleaned in
  match (Uri.scheme uri, Uri.host uri, Uri.userinfo uri) with
  | None, _, _ | _, None, _ -> "<redacted>"
  | Some _, Some host, None
    when String.length host = 0 || String.contains cleaned '@' ->
      "<redacted>"
  | Some scheme, Some host, userinfo_opt ->
      if
        String.length host = 0
        || String.contains host ' ' || String.contains host '@'
      then "<redacted>"
      else
        let base =
          Uri.make ~scheme
            ?userinfo:(Option.map (fun _ -> "REDACTED") userinfo_opt)
            ~host ?port:(Uri.port uri) ()
        in
        Uri.to_string base

let config_error_to_string = function
  | Invalid_secret_key_prefix ->
      "Invalid Stripe secret key prefix: expected sk_test_, rk_test_, \
       sk_live_, or rk_live_"
  | Test_key_forbidden_in_production ->
      "Stripe test key is forbidden in production without explicit staging \
       override"
  | Webhook_verification_disabled_in_production ->
      "Disabling Stripe-Signature verification is forbidden in production"
  | Inline_execution_forbidden_in_production ->
      "Inline_in_request webhook execution is forbidden in production; use \
       Jobs_queue"
  | Invalid_webhook_tolerance s ->
      Printf.sprintf
        "Invalid webhook tolerance %d: expected between 0 and 3600 seconds" s
  | Invalid_webhook_max_body_bytes n ->
      Printf.sprintf
        "Invalid webhook max body bytes %d: expected between 1024 and 2097152" n
  | Invalid_api_version v -> Printf.sprintf "Invalid Stripe API version '%s'" v
  | Invalid_api_base u ->
      Printf.sprintf "Invalid Stripe API base URL '%s'"
        (sanitize_api_base_for_error u)
  | Invalid_queue_name q -> Printf.sprintf "Invalid billing queue name '%s'" q

let pp_config_error fmt err =
  Format.pp_print_string fmt (config_error_to_string err)

type config = {
  secret_key : Camavel.Secret.t;
  webhook_secret : Camavel.Secret.t;
  key_mode : key_mode;
  api_version : string;
  api_base : string;
  environment : environment;
  execution_mode : execution_mode;
  webhook_tolerance_s : int;
  webhook_max_body_bytes : int;
  webhook_verification_enabled : bool;
}

let detect_key_mode secret_key =
  let raw = Camavel.Secret.expose_for_crypto secret_key in
  if
    (String.starts_with ~prefix:"sk_test_" raw && String.length raw > 8)
    || (String.starts_with ~prefix:"rk_test_" raw && String.length raw > 8)
  then Ok Test
  else if
    (String.starts_with ~prefix:"sk_live_" raw && String.length raw > 8)
    || (String.starts_with ~prefix:"rk_live_" raw && String.length raw > 8)
  then Ok Live
  else Error Invalid_secret_key_prefix

let has_control_char s =
  let found = ref false in
  for i = 0 to String.length s - 1 do
    let code = Char.code (String.unsafe_get s i) in
    if code < 0x20 || code = 0x7f then found := true
  done;
  !found

let validate_api_base ~environment raw =
  if String.length raw = 0 || has_control_char raw then
    Error (Invalid_api_base (sanitize_api_base_for_error raw))
  else
    let uri = Uri.of_string raw in
    match (Uri.scheme uri, Uri.host uri, Uri.userinfo uri) with
    | Some "https", Some host, None when String.length host > 0 ->
        let trimmed =
          if String.ends_with ~suffix:"/" raw then
            String.sub raw 0 (String.length raw - 1)
          else raw
        in
        Ok trimmed
    | Some "http", Some host, None
      when environment <> Production && String.length host > 0 ->
        let trimmed =
          if String.ends_with ~suffix:"/" raw then
            String.sub raw 0 (String.length raw - 1)
          else raw
        in
        Ok trimmed
    | _ -> Error (Invalid_api_base (sanitize_api_base_for_error raw))

let make_config ~secret_key ~webhook_secret ?(api_version = default_api_version)
    ?(api_base = default_api_base) ?(environment = Development)
    ?(execution_mode = Jobs_queue { queue = default_webhook_queue })
    ?(webhook_tolerance_s = default_webhook_tolerance_s)
    ?(webhook_max_body_bytes = default_webhook_max_body_bytes)
    ?(allow_test_keys_in_production = false)
    ?(disable_webhook_signature_verification = false) () =
  match detect_key_mode secret_key with
  | Error e -> Error e
  | Ok key_mode -> (
      if
        environment = Production && key_mode = Test
        && not allow_test_keys_in_production
      then Error Test_key_forbidden_in_production
      else if environment = Production && disable_webhook_signature_verification
      then Error Webhook_verification_disabled_in_production
      else if environment = Production && execution_mode = Inline_in_request
      then Error Inline_execution_forbidden_in_production
      else if webhook_tolerance_s < 0 || webhook_tolerance_s > 3600 then
        Error (Invalid_webhook_tolerance webhook_tolerance_s)
      else if
        webhook_max_body_bytes < 1024 || webhook_max_body_bytes > 2_097_152
      then Error (Invalid_webhook_max_body_bytes webhook_max_body_bytes)
      else if
        String.length (String.trim api_version) = 0
        || has_control_char api_version
      then Error (Invalid_api_version api_version)
      else
        match validate_api_base ~environment api_base with
        | Error e -> Error e
        | Ok api_base -> (
            let queue_check =
              match execution_mode with
              | Inline_in_request -> Ok ()
              | Jobs_queue { queue } -> (
                  try
                    Camavel_db.Jobs.validate_queue_name queue;
                    Ok ()
                  with Invalid_argument _ -> Error (Invalid_queue_name queue))
            in
            match queue_check with
            | Error e -> Error e
            | Ok () ->
                Ok
                  {
                    secret_key;
                    webhook_secret;
                    key_mode;
                    api_version;
                    api_base;
                    environment;
                    execution_mode;
                    webhook_tolerance_s;
                    webhook_max_body_bytes;
                    webhook_verification_enabled =
                      not disable_webhook_signature_verification;
                  }))

let secret_key c = c.secret_key
let webhook_secret c = c.webhook_secret
let key_mode c = c.key_mode
let livemode c = c.key_mode = Live
let api_version c = c.api_version
let api_base c = c.api_base
let environment c = c.environment
let execution_mode c = c.execution_mode
let webhook_tolerance_s c = c.webhook_tolerance_s
let webhook_max_body_bytes c = c.webhook_max_body_bytes
let webhook_verification_enabled c = c.webhook_verification_enabled

let pp_config fmt c =
  Format.fprintf fmt
    "Stripe.Config{mode=%a; env=%a; api_version=%s; api_base=%s; \
     execution_mode=%a; secret_key=%a; webhook_secret=%a}"
    pp_key_mode c.key_mode pp_environment c.environment c.api_version c.api_base
    pp_execution_mode c.execution_mode Camavel.Secret.pp c.secret_key
    Camavel.Secret.pp c.webhook_secret

type api_error =
  | Http_error of {
      status : Camavel_http.Status.t;
      code : string option;
      error_type : string option;
      message : string;
      request_id : string option;
    }
  | Transport_error of Camavel_http.Client.error
  | Decode_error of string

let is_retryable_error = function
  | Transport_error _ -> true
  | Http_error { status; _ } ->
      status = 409 || status = 429 || (status >= 500 && status <= 599)
  | Decode_error _ -> false

let api_error_to_string = function
  | Http_error { status; code; error_type; message; request_id } ->
      let code_s = Option.value ~default:"unknown" code in
      let type_s = Option.value ~default:"api_error" error_type in
      let req_s =
        match request_id with Some r -> " [request_id=" ^ r ^ "]" | None -> ""
      in
      Printf.sprintf "Stripe HTTP %d (%s/%s): %s%s" status type_s code_s message
        req_s
  | Transport_error err -> Camavel_http.Client.error_to_string err
  | Decode_error msg -> "Stripe response decode error: " ^ msg

let pp_api_error fmt err = Format.pp_print_string fmt (api_error_to_string err)

type t = { client : Camavel_http.Client.t; config : config }

let create ~client ~config = { client; config }
let config t = t.config
let secrets_of t = [ t.config.secret_key; t.config.webhook_secret ]
let scrub t s = Camavel_http.Client.redact ~secrets:(secrets_of t) s

let base_headers t =
  [ ("Stripe-Version", t.config.api_version); ("Accept", "application/json") ]

let url_of t ?(query = []) path =
  let normalized =
    if String.starts_with ~prefix:"/" path then path else "/" ^ path
  in
  let base = t.config.api_base ^ normalized in
  match query with
  | [] -> base
  | pairs ->
      let qs =
        pairs
        |> List.map (fun (k, v) ->
            Printf.sprintf "%s=%s" (Uri.pct_encode k) (Uri.pct_encode v))
        |> String.concat "&"
      in
      base ^ "?" ^ qs

let parse_stripe_error t (resp : Camavel_http.Client.response) =
  let request_id = Camavel_http.Headers.get resp.headers "request-id" in
  let scrubbed_body = scrub t resp.body in
  let fallback_msg =
    if String.length scrubbed_body > 300 then String.sub scrubbed_body 0 300
    else scrubbed_body
  in
  let code, error_type, message =
    try
      match Yojson.Safe.from_string resp.body with
      | `Assoc fields -> (
          match List.assoc_opt "error" fields with
          | Some (`Assoc err_fields) ->
              let get_str k =
                match List.assoc_opt k err_fields with
                | Some (`String s) -> Some (scrub t s)
                | _ -> None
              in
              ( get_str "code",
                get_str "type",
                Option.value ~default:fallback_msg (get_str "message") )
          | _ -> (None, None, fallback_msg))
      | _ -> (None, None, fallback_msg)
    with Yojson.Json_error _ -> (None, None, fallback_msg)
  in
  Http_error { status = resp.status; code; error_type; message; request_id }

let handle_response t ~url resp =
  if Camavel_http.Client.is_success resp then
    match
      Camavel_http.Client.response_json ~url ~redact_secrets:(secrets_of t) resp
    with
    | Ok json -> Ok json
    | Error err -> Error (Transport_error err)
  else Error (parse_stripe_error t resp)

let get t ?query path =
  let url = url_of t ?query path in
  match
    Camavel_http.Client.get t.client ~headers:(base_headers t)
      ~bearer_token:t.config.secret_key ~redact_secrets:(secrets_of t) url
  with
  | Ok resp -> handle_response t ~url resp
  | Error err -> Error (Transport_error err)

let post_form t ~idempotency_key path fields =
  let url = url_of t path in
  let headers =
    ("Idempotency-Key", Ids.Idempotency_key.to_string idempotency_key)
    :: base_headers t
  in
  match
    Camavel_http.Client.post_form t.client ~headers
      ~bearer_token:t.config.secret_key ~redact_secrets:(secrets_of t) url
      fields
  with
  | Ok resp -> handle_response t ~url resp
  | Error err -> Error (Transport_error err)

let delete t ?query path =
  let url = url_of t ?query path in
  match
    Camavel_http.Client.delete t.client ~headers:(base_headers t)
      ~bearer_token:t.config.secret_key ~redact_secrets:(secrets_of t) url
  with
  | Ok resp -> handle_response t ~url resp
  | Error err -> Error (Transport_error err)
