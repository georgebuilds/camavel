(* MIT License. Production configuration and asset preflight verifier backing
   [camavel config:check]. *)

type severity = Pass | Warn | Fail

type check_item = {
  id : string;
  key : string;
  status : severity;
  code : string;
  message : string;
  remediation : string option;
}

type report = {
  target_env : Config.App_env.t;
  ok : bool;
  fingerprint : string option;
  checks : check_item list;
  boot_issues : Config.Boot_error.issue list;
}

type tls_preflight_result = Tls_pem_check.preflight_result

type tls_verifier =
  cert_path:string ->
  key_path:string ->
  min_days:int ->
  now:Ptime.t ->
  tls_preflight_result

let severity_to_string = function
  | Pass -> "pass"
  | Warn -> "warn"
  | Fail -> "fail"

let sha256_raw s = Digestif.SHA256.(digest_string s |> to_raw_string)

let known_placeholder_digests : string list =
  let samples =
    [
      "0123456789abcdef0123456789abcdef";
      "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef";
      "hex:0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef";
      "fedcba9876543210fedcba9876543210";
      "replace-with-64-hex-bytes";
      "replace-with-at-least-32-random-bytes";
      "changeme-changeme-changeme-changeme";
      "camavel-dev-key-change-me-in-production";
      "0123456789abcdefghijklmnopqrstuvwxyz";
      "abcdefghijklmnopqrstuvwxyz0123456789";
      "secret-key-for-local-development-only";
      "deadbeefdeadbeefdeadbeefdeadbeef";
      "deadbeefdeadbeefdeadbeefdeadbeefdeadbeefdeadbeefdeadbeefdeadbeef";
    ]
  in
  let raw_digests = List.map sha256_raw samples in
  let decoded_digests =
    List.filter_map
      (fun s ->
        match Secret.decode_app_key s with
        | Ok sec -> Some (sha256_raw (Secret.expose_for_crypto sec))
        | Error _ -> None)
      samples
  in
  raw_digests @ decoded_digests

let matches_known_placeholder raw_trimmed decoded_bytes =
  let h_raw = sha256_raw raw_trimmed in
  let h_dec = sha256_raw decoded_bytes in
  List.exists
    (fun d -> Eqaf.equal h_raw d || Eqaf.equal h_dec d)
    known_placeholder_digests

let shannon_entropy_bits_per_byte s =
  let len = String.length s in
  if len = 0 then 0.0
  else
    let counts = Array.make 256 0 in
    for i = 0 to len - 1 do
      let idx = Char.code s.[i] in
      counts.(idx) <- counts.(idx) + 1
    done;
    let inv_n = 1.0 /. float_of_int len in
    let log2 = Float.log 2.0 in
    let acc = ref 0.0 in
    for i = 0 to 255 do
      let c = counts.(i) in
      if c > 0 then
        let p = float_of_int c *. inv_n in
        acc := !acc -. (p *. (Float.log p /. log2))
    done;
    !acc

let distinct_byte_count s =
  let seen = Array.make 256 false in
  let count = ref 0 in
  for i = 0 to String.length s - 1 do
    let idx = Char.code s.[i] in
    if not seen.(idx) then (
      seen.(idx) <- true;
      incr count)
  done;
  !count

let check_app_key_entropy ~raw_app_key =
  let id = "app_key_entropy" in
  let key = "APP_KEY" in
  let generate_hint =
    "Generate a 256-bit random key with: printf 'base64:%s\\n' \"$(openssl \
     rand -base64 32)\""
  in
  match raw_app_key with
  | None ->
      {
        id;
        key;
        status = Fail;
        code = "app_key_missing";
        message = "APP_KEY is not set.";
        remediation = Some generate_hint;
      }
  | Some raw -> (
      let trimmed = String.trim raw in
      if String.length trimmed = 0 then
        {
          id;
          key;
          status = Fail;
          code = "app_key_missing";
          message = "APP_KEY is empty.";
          remediation = Some generate_hint;
        }
      else
        match Secret.decode_app_key trimmed with
        | Error err ->
            {
              id;
              key;
              status = Fail;
              code = "app_key_decode_failed";
              message =
                Printf.sprintf "APP_KEY failed validation (%s)."
                  (Secret.decode_error_to_string err);
              remediation = Some generate_hint;
            }
        | Ok sec ->
            let bytes = Secret.expose_for_crypto sec in
            let entropy = shannon_entropy_bits_per_byte bytes in
            let unique_bytes = distinct_byte_count bytes in
            if matches_known_placeholder trimmed bytes then
              {
                id;
                key;
                status = Fail;
                code = "app_key_low_entropy";
                message =
                  "APP_KEY matches a known example or development placeholder \
                   key.";
                remediation = Some generate_hint;
              }
            else if unique_bytes < 16 || entropy < 3.5 then
              {
                id;
                key;
                status = Fail;
                code = "app_key_low_entropy";
                message =
                  Printf.sprintf
                    "APP_KEY has insufficient entropy (%.2f bits/byte, %d \
                     distinct bytes; require >= 3.50 bits/byte and >= 16 \
                     distinct bytes)."
                    entropy unique_bytes;
                remediation = Some generate_hint;
              }
            else
              {
                id;
                key;
                status = Pass;
                code = "app_key_valid";
                message =
                  Printf.sprintf
                    "APP_KEY decoded cleanly (>= %d bytes, high entropy)."
                    Secret.min_app_key_bytes;
                remediation = None;
              })

let parse_bool_flag src ~key ~default =
  match Config.Source.optional_nonempty src ~key with
  | None -> default
  | Some raw -> (
      match String.lowercase_ascii raw with
      | "true" | "1" -> true
      | "false" | "0" -> false
      | _ -> default)

let is_loopback_host host =
  let low = String.lowercase_ascii (String.trim host) in
  String.equal low "localhost"
  || String.equal low "127.0.0.1"
  || String.equal low "0.0.0.0" || String.equal low "::1"
  || String.equal low "[::1]"

let check_app_url_https ~allow_local_https src =
  let id = "app_url_https" in
  let key = "APP_URL" in
  let raw_url = Config.Source.optional_nonempty src ~key:"APP_URL" in
  let secure_cookies_ok =
    let key_used =
      match Config.Source.get src "APP_SECURE_COOKIES" with
      | Some _ -> "APP_SECURE_COOKIES"
      | None -> (
          match Config.Source.get src "SECURE_COOKIES" with
          | Some _ -> "SECURE_COOKIES"
          | None -> "APP_SECURE_COOKIES")
    in
    parse_bool_flag src ~key:key_used ~default:true
  in
  match raw_url with
  | None ->
      {
        id;
        key;
        status = Fail;
        code = "app_url_not_https";
        message = "APP_URL must be explicitly configured with https://.";
        remediation =
          Some
            "Set APP_URL to your public https:// origin (for example \
             https://app.example.com).";
      }
  | Some raw -> (
      let u = Uri.of_string raw in
      let has_bad_chars =
        let bad = ref false in
        String.iter
          (fun c ->
            let code = Char.code c in
            if code <= 0x20 || code >= 0x7f then bad := true)
          raw;
        !bad
      in
      match (Uri.scheme u, Uri.host u) with
      | Some sch, Some host
        when (not has_bad_chars)
             && String.equal (String.lowercase_ascii sch) "https"
             && String.length (String.trim host) > 0
             && Option.is_none (Uri.user u)
             && Option.is_none (Uri.password u)
             && Uri.query u = []
             && Option.is_none (Uri.fragment u) ->
          if is_loopback_host host && not allow_local_https then
            {
              id;
              key;
              status = Fail;
              code = "app_url_loopback_forbidden";
              message =
                Printf.sprintf
                  "APP_URL host %S is a loopback or wildcard address in \
                   production."
                  host;
              remediation =
                Some
                  "Set APP_URL to a non-loopback public domain, or set \
                   CAMAVEL_ALLOW_LOCAL_HTTPS=true for local Caddy TLS staging.";
            }
          else if not secure_cookies_ok then
            {
              id;
              key = "SECURE_COOKIES";
              status = Fail;
              code = "insecure_cookies_in_production";
              message =
                "Secure session cookies must remain enabled in production.";
              remediation =
                Some "Set APP_SECURE_COOKIES=true (or SECURE_COOKIES=true).";
            }
          else
            {
              id;
              key;
              status = Pass;
              code = "app_url_https_ok";
              message =
                "APP_URL uses https:// scheme and secure cookies are enabled.";
              remediation = None;
            }
      | _ ->
          {
            id;
            key;
            status = Fail;
            code = "app_url_not_https";
            message =
              "APP_URL must be a valid https:// URL without userinfo, query, \
               or fragment.";
            remediation =
              Some
                "Set APP_URL to an https:// origin (for example \
                 https://app.example.com).";
          })

let check_database_url_postgres src =
  let id = "database_url_postgres" in
  let key = "DATABASE_URL" in
  let allow_sqlite =
    parse_bool_flag src ~key:"CAMAVEL_ALLOW_SQLITE_IN_PRODUCTION" ~default:false
  in
  match Config.Source.optional_nonempty src ~key:"DATABASE_URL" with
  | None ->
      if allow_sqlite then
        {
          id;
          key;
          status = Warn;
          code = "sqlite_allowed_in_production";
          message =
            "DATABASE_URL is unset and CAMAVEL_ALLOW_SQLITE_IN_PRODUCTION=true \
             allows single-node SQLite fallback.";
          remediation =
            Some
              "Configure DATABASE_URL=postgresql://... for multi-process \
               production deployments.";
        }
      else
        {
          id;
          key;
          status = Fail;
          code = "sqlite_forbidden_in_production";
          message =
            "DATABASE_URL is required and must target PostgreSQL 16+ in \
             production.";
          remediation =
            Some
              "Set DATABASE_URL=postgresql://user:pass@host:5432/dbname (or \
               CAMAVEL_ALLOW_SQLITE_IN_PRODUCTION=true for single-node \
               SQLite).";
        }
  | Some raw -> (
      match Camavel_db.Database_url.parse raw with
      | Error err ->
          {
            id;
            key;
            status = Fail;
            code = "invalid_database_url";
            message =
              Printf.sprintf "DATABASE_URL is invalid (%s)."
                (Camavel_db.Database_url.error_to_string err);
            remediation =
              Some "Set DATABASE_URL=postgresql://user:pass@host:5432/dbname.";
          }
      | Ok parsed -> (
          let redacted = Camavel_db.Database_url.to_redacted_string parsed in
          match Camavel_db.Database_url.dialect parsed with
          | Camavel_db.Dialect.Postgres ->
              {
                id;
                key;
                status = Pass;
                code = "postgres_driver_ok";
                message =
                  Printf.sprintf "DATABASE_URL targets PostgreSQL (%s)."
                    redacted;
                remediation = None;
              }
          | Camavel_db.Dialect.Sqlite ->
              if allow_sqlite then
                {
                  id;
                  key;
                  status = Warn;
                  code = "sqlite_allowed_in_production";
                  message =
                    Printf.sprintf
                      "DATABASE_URL targets SQLite (%s) under explicit \
                       CAMAVEL_ALLOW_SQLITE_IN_PRODUCTION=true opt-in."
                      redacted;
                  remediation =
                    Some
                      "Switch DATABASE_URL to PostgreSQL 16+ before scaling \
                       beyond one node.";
                }
              else
                {
                  id;
                  key;
                  status = Fail;
                  code = "sqlite_forbidden_in_production";
                  message =
                    Printf.sprintf
                      "SQLite DATABASE_URL (%s) is forbidden in production."
                      redacted;
                  remediation =
                    Some
                      "Set DATABASE_URL=postgresql://... or explicitly set \
                       CAMAVEL_ALLOW_SQLITE_IN_PRODUCTION=true.";
                }))

let strip_leading_slash s =
  if String.length s > 0 && s.[0] = '/' then String.sub s 1 (String.length s - 1)
  else s

let check_vite_manifest ~public_dir ~file_exists ~file_size src =
  let id = "vite_manifest_present" in
  let key = "PUBLIC_DIR" in
  match Config.Source.optional_nonempty src ~key:"CAMAVEL_VITE_ORIGIN" with
  | Some _ ->
      {
        id;
        key = "CAMAVEL_VITE_ORIGIN";
        status = Fail;
        code = "dev_vite_origin_in_production";
        message =
          "CAMAVEL_VITE_ORIGIN must be unset in production so prebuilt Vite \
           manifests are served.";
        remediation =
          Some
            "Unset CAMAVEL_VITE_ORIGIN and build hashed assets with npm run \
             build.";
      }
  | None -> (
      let primary_manifest =
        Filename.concat public_dir "build/.vite/manifest.json"
      in
      let fallback_manifest =
        Filename.concat public_dir "build/manifest.json"
      in
      let chosen_manifest =
        if file_exists primary_manifest then Some primary_manifest
        else if file_exists fallback_manifest then Some fallback_manifest
        else None
      in
      match chosen_manifest with
      | None ->
          {
            id;
            key;
            status = Fail;
            code = "vite_manifest_missing";
            message =
              Printf.sprintf
                "Vite manifest not found under %s (checked %s and %s)."
                public_dir primary_manifest fallback_manifest;
            remediation =
              Some
                "Build production assets with npm run build and point \
                 PUBLIC_DIR to the directory containing \
                 build/.vite/manifest.json.";
          }
      | Some manifest_path -> (
          match
            Camavel_inertia.Vite.resolve ~public_dir ~dev_vite_origin:None ()
          with
          | Error err ->
              {
                id;
                key;
                status = Fail;
                code = "vite_manifest_missing";
                message =
                  Printf.sprintf "Vite manifest resolution failed: %s"
                    (Camavel_inertia.Vite.error_to_string err);
                remediation =
                  Some
                    "Re-run npm run build so resources/js/app.ts is emitted \
                     into build/.vite/manifest.json.";
              }
          | Ok assets -> (
              let referenced = assets.entry_js :: assets.entry_css in
              let missing_or_empty =
                List.filter_map
                  (fun web_path ->
                    let rel = strip_leading_slash web_path in
                    let disk_path = Filename.concat public_dir rel in
                    if not (file_exists disk_path) then Some disk_path
                    else
                      match file_size disk_path with
                      | Some sz when sz > 0L -> None
                      | _ -> Some disk_path)
                  referenced
              in
              match missing_or_empty with
              | [] ->
                  {
                    id;
                    key;
                    status = Pass;
                    code = "vite_manifest_ok";
                    message =
                      Printf.sprintf "Resolved %s (assetVersion %s)."
                        manifest_path assets.asset_version;
                    remediation = None;
                  }
              | bad_paths ->
                  {
                    id;
                    key;
                    status = Fail;
                    code = "vite_asset_missing";
                    message =
                      Printf.sprintf
                        "Vite manifest references missing or empty asset \
                         file(s): %s."
                        (String.concat ", " bad_paths);
                    remediation =
                      Some
                        "Copy the complete public/build directory alongside \
                         manifest.json.";
                  })))

let is_too_broad_cidr token =
  if String.equal token "unix" then false
  else
    match String.index_opt token '/' with
    | None -> false
    | Some slash -> (
        let addr = String.sub token 0 slash in
        let bits_str =
          String.sub token (slash + 1) (String.length token - slash - 1)
        in
        match int_of_string_opt bits_str with
        | None -> true
        | Some bits -> if String.contains addr ':' then bits < 16 else bits < 8)

let check_trusted_proxies ~allow_direct_http_edge src =
  let id = "trusted_proxies_cidr" in
  let key = "TRUSTED_PROXIES" in
  let raw =
    Option.value (Config.Source.get src "TRUSTED_PROXIES") ~default:""
  in
  match Camavel_http.Trusted_proxy.parse_csv raw with
  | Error errs ->
      let detail =
        String.concat "; "
          (List.map
             (Format.asprintf "%a" Camavel_http.Trusted_proxy.pp_parse_error)
             errs)
      in
      {
        id;
        key;
        status = Fail;
        code = "invalid_trusted_proxy_cidr";
        message = Printf.sprintf "TRUSTED_PROXIES is invalid: %s." detail;
        remediation =
          Some
            "Configure TRUSTED_PROXIES with bounded reverse-proxy CIDRs (for \
             example 172.28.0.0/24).";
      }
  | Ok tp -> (
      let binding_tcp =
        Option.is_none
          (Config.Source.optional_nonempty src ~key:"CAMAVEL_UNIX_SOCKET")
      in
      if Camavel_http.Trusted_proxy.is_empty tp then
        if binding_tcp && not allow_direct_http_edge then
          {
            id;
            key;
            status = Fail;
            code = "empty_trusted_proxies_in_production";
            message =
              "TRUSTED_PROXIES is empty on a TCP listener in production.";
            remediation =
              Some
                "Set TRUSTED_PROXIES to your reverse proxy CIDR (for example \
                 172.28.0.0/24), or set CAMAVEL_DIRECT_HTTP_EDGE=true if \
                 serving without a proxy.";
          }
        else
          {
            id;
            key;
            status = Pass;
            code = "trusted_proxies_ok";
            message =
              "TRUSTED_PROXIES empty is explicitly permitted for direct edge \
               or Unix-socket bindings.";
            remediation = None;
          }
      else
        let canonical = Camavel_http.Trusted_proxy.to_canonical_strings tp in
        let too_broad = List.filter is_too_broad_cidr canonical in
        match too_broad with
        | [] ->
            {
              id;
              key;
              status = Pass;
              code = "trusted_proxies_ok";
              message =
                Printf.sprintf
                  "TRUSTED_PROXIES configured with bounded CIDRs: %s."
                  (String.concat ", " canonical);
              remediation = None;
            }
        | bad ->
            {
              id;
              key;
              status = Fail;
              code = "wildcard_trusted_proxy_forbidden";
              message =
                Printf.sprintf
                  "TRUSTED_PROXIES contains wildcard or overly broad CIDR(s): \
                   %s (IPv4 must be >= /8 and IPv6 >= /16)."
                  (String.concat ", " bad);
              remediation =
                Some
                  "Restrict TRUSTED_PROXIES to your specific reverse proxy \
                   subnet (for example 172.28.0.0/24).";
            })

let check_production_drivers_and_probes ~allow_chaos_probes src =
  let id = "production_drivers_and_probes" in
  let session_driver =
    Config.Source.optional_nonempty src ~key:"SESSION_DRIVER"
    |> Option.map String.lowercase_ascii
  in
  let mail_driver =
    Config.Source.optional_nonempty src ~key:"MAIL_DRIVER"
    |> Option.map String.lowercase_ascii
  in
  let storage_driver =
    Config.Source.optional_nonempty src ~key:"STORAGE_DRIVER"
    |> Option.map String.lowercase_ascii
  in
  let allow_mail_capture =
    parse_bool_flag src ~key:"CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION"
      ~default:false
  in
  let chaos_enabled =
    parse_bool_flag src ~key:"CAMAVEL_ENABLE_CHAOS_PROBES" ~default:false
  in
  let driver_note =
    let named =
      List.filter_map
        (fun (key, value) ->
          match value with
          | Some name when name <> "local" -> Some (key ^ "=" ^ name)
          | _ -> None)
        [ ("MAIL_DRIVER", mail_driver); ("STORAGE_DRIVER", storage_driver) ]
    in
    if named = [] then ""
    else
      Printf.sprintf
        " This check does not confirm that the application installs the driver \
         named by %s. An application without a mail transport refuses to start \
         in production."
        (String.concat " and " named)
  in
  if session_driver = Some "memory" || session_driver = Some "in_memory" then
    {
      id;
      key = "SESSION_DRIVER";
      status = Fail;
      code = "ephemeral_session_driver_in_production";
      message = "SESSION_DRIVER=memory is forbidden in production.";
      remediation = Some "Set SESSION_DRIVER=database (or cookie).";
    }
  else if chaos_enabled && not allow_chaos_probes then
    {
      id;
      key = "CAMAVEL_ENABLE_CHAOS_PROBES";
      status = Fail;
      code = "chaos_probes_enabled_in_production";
      message =
        "CAMAVEL_ENABLE_CHAOS_PROBES=true is active in production without \
         explicit drill authorization.";
      remediation =
        Some
          "Unset CAMAVEL_ENABLE_CHAOS_PROBES for production traffic (or pass \
           --allow-chaos-probes only during isolated chaos drills).";
    }
  else if mail_driver = Some "capture" && not allow_mail_capture then
    {
      id;
      key = "MAIL_DRIVER";
      status = Fail;
      code = "mail_capture_in_production";
      message =
        "MAIL_DRIVER=capture is not allowed in production without explicit \
         acknowledgement.";
      remediation =
        Some
          "Configure a production mail driver (smtp or http) or set \
           CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION=true for staging.";
    }
  else if
    mail_driver = Some "http"
    && Option.is_none
         (Config.Source.optional_nonempty src ~key:"MAIL_HTTP_API_TOKEN")
  then
    {
      id;
      key = "MAIL_HTTP_API_TOKEN";
      status = Fail;
      code = "mail_http_credentials_missing";
      message =
        "MAIL_DRIVER=http requires MAIL_HTTP_API_TOKEN to be configured.";
      remediation = Some "Set MAIL_HTTP_API_TOKEN for the HTTP mail driver.";
    }
  else if
    storage_driver = Some "s3"
    && (Option.is_none (Config.Source.optional_nonempty src ~key:"S3_BUCKET")
       || Option.is_none
            (Config.Source.optional_nonempty src ~key:"AWS_ACCESS_KEY_ID")
       || Option.is_none
            (Config.Source.optional_nonempty src ~key:"AWS_SECRET_ACCESS_KEY"))
  then
    {
      id;
      key = "S3_BUCKET";
      status = Fail;
      code = "s3_credentials_missing";
      message =
        "STORAGE_DRIVER=s3 requires S3_BUCKET, AWS_ACCESS_KEY_ID, and \
         AWS_SECRET_ACCESS_KEY.";
      remediation =
        Some
          "Configure S3_BUCKET, AWS_ACCESS_KEY_ID, and AWS_SECRET_ACCESS_KEY.";
    }
  else if allow_mail_capture then
    {
      id;
      key =
        (if mail_driver = Some "capture" then "MAIL_DRIVER"
         else "CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION");
      status = Warn;
      code = "mail_capture_allowed_in_production";
      message =
        (if mail_driver = Some "capture" then
           "MAIL_DRIVER=capture is active under \
            CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION=true."
         else
           "CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION=true lets the application \
            start without a mail transport and capture mail on disk.");
      remediation =
        Some "Configure SMTP or HTTP mail delivery before public launch.";
    }
  else
    match
      Config.Source.optional_nonempty src ~key:"CAMAVEL_INERTIA_SSR_URL"
    with
    | Some raw -> (
        match Camavel_inertia.Ssr.parse_transport ~allow_remote:false raw with
        | Error msg ->
            {
              id;
              key = "CAMAVEL_INERTIA_SSR_URL";
              status = Fail;
              code = "invalid_inertia_ssr_url";
              message = msg;
              remediation =
                Some
                  "Use a loopback http://127.0.0.1:<port>/render or \
                   unix:///abs/path.sock sidecar URL.";
            }
        | Ok _ ->
            {
              id;
              key = "SESSION_DRIVER";
              status = Pass;
              code = "production_drivers_ok";
              message =
                "Production session, SSR transport, and chaos-probe settings \
                 verified." ^ driver_note;
              remediation = None;
            })
    | None ->
        {
          id;
          key = "SESSION_DRIVER";
          status = Pass;
          code = "production_drivers_ok";
          message =
            "Production session and chaos-probe settings verified."
            ^ driver_note;
          remediation = None;
        }

let parse_sni_map_entries raw =
  let parts =
    String.split_on_char ',' raw
    |> List.map String.trim
    |> List.filter (fun s -> String.length s > 0)
  in
  let rec loop acc = function
    | [] -> Ok (List.rev acc)
    | entry :: rest -> (
        match String.index_opt entry '=' with
        | None ->
            Error
              (Printf.sprintf
                 "Malformed TLS_SNI_MAP entry %S (expected host=cert:key)."
                 entry)
        | Some eq -> (
            let host = String.trim (String.sub entry 0 eq) in
            let paths =
              String.trim
                (String.sub entry (eq + 1) (String.length entry - eq - 1))
            in
            match String.index_opt paths ':' with
            | None ->
                Error
                  (Printf.sprintf
                     "Malformed TLS_SNI_MAP entry %S (expected host=cert:key)."
                     entry)
            | Some colon ->
                let cert_p = String.trim (String.sub paths 0 colon) in
                let key_p =
                  String.trim
                    (String.sub paths (colon + 1)
                       (String.length paths - colon - 1))
                in
                if host = "" || cert_p = "" || key_p = "" then
                  Error
                    (Printf.sprintf
                       "Empty field in TLS_SNI_MAP entry %S (expected \
                        host=cert:key)."
                       entry)
                else loop ((host, cert_p, key_p) :: acc) rest))
  in
  loop [] parts

let check_tls_certificate_preflight ~tls_min_days ~now ~tls_verifier src =
  let id = "tls_certificate_preflight" in
  let cert_opt = Config.Source.optional_nonempty src ~key:"TLS_CERT_PATH" in
  let key_opt = Config.Source.optional_nonempty src ~key:"TLS_KEY_PATH" in
  let sni_opt = Config.Source.optional_nonempty src ~key:"TLS_SNI_MAP" in
  match (cert_opt, key_opt) with
  | None, None ->
      {
        id;
        key = "TLS_CERT_PATH";
        status = Pass;
        code = "tls_not_configured";
        message =
          "In-app TLS is not configured (reverse-proxy TLS termination \
           expected).";
        remediation = None;
      }
  | Some _, None ->
      {
        id;
        key = "TLS_KEY_PATH";
        status = Fail;
        code = "tls_config_incomplete";
        message = "TLS_CERT_PATH is set but TLS_KEY_PATH is missing.";
        remediation =
          Some
            "Set both TLS_CERT_PATH and TLS_KEY_PATH for in-app TLS, or unset \
             both when terminating TLS at a reverse proxy.";
      }
  | None, Some _ ->
      {
        id;
        key = "TLS_CERT_PATH";
        status = Fail;
        code = "tls_config_incomplete";
        message = "TLS_KEY_PATH is set but TLS_CERT_PATH is missing.";
        remediation =
          Some
            "Set both TLS_CERT_PATH and TLS_KEY_PATH for in-app TLS, or unset \
             both when terminating TLS at a reverse proxy.";
      }
  | Some cert_path, Some key_path -> (
      match tls_verifier ~cert_path ~key_path ~min_days:tls_min_days ~now with
      | Tls_pem_check.Error e ->
          {
            id;
            key = e.key;
            status = Fail;
            code = e.code;
            message = e.message;
            remediation = e.remediation;
          }
      | Tls_pem_check.Ok { not_after; _ } -> (
          let sni_res =
            match sni_opt with
            | None -> Ok ()
            | Some raw -> (
                match parse_sni_map_entries raw with
                | Error msg ->
                    Error
                      {
                        id;
                        key = "TLS_SNI_MAP";
                        status = Fail;
                        code = "tls_pem_invalid";
                        message = msg;
                        remediation =
                          Some
                            "Format TLS_SNI_MAP as \
                             host1=cert1:key1,host2=cert2:key2.";
                      }
                | Ok entries ->
                    let rec check_all = function
                      | [] -> Ok ()
                      | (host, c_p, k_p) :: rest -> (
                          match
                            tls_verifier ~cert_path:c_p ~key_path:k_p
                              ~min_days:tls_min_days ~now
                          with
                          | Tls_pem_check.Ok _ -> check_all rest
                          | Tls_pem_check.Error e ->
                              Error
                                {
                                  id;
                                  key = "TLS_SNI_MAP";
                                  status = Fail;
                                  code = e.code;
                                  message =
                                    Printf.sprintf "SNI host %S: %s" host
                                      e.message;
                                  remediation = e.remediation;
                                })
                    in
                    check_all entries)
          in
          match sni_res with
          | Error fail_item -> fail_item
          | Ok () ->
              {
                id;
                key = "TLS_CERT_PATH";
                status = Pass;
                code = "tls_cert_ok";
                message =
                  Printf.sprintf
                    "TLS certificate and private key verified (notAfter: %s, \
                     >= %d days remaining)."
                    (Ptime.to_rfc3339 ~tz_offset_s:0 not_after)
                    tls_min_days;
                remediation = None;
              }))

let evaluate ?target_env ?public_dir_override ?allow_local_https
    ?allow_direct_http_edge ?(allow_chaos_probes = false) ?(tls_min_days = 14)
    ?(now = Ptime_clock.now ()) ?(tls_verifier = Tls_pem_check.verify) ~source
    ~file_exists ~file_size () =
  let effective_env =
    match target_env with
    | Some e -> e
    | None -> (
        match Config.Source.optional_nonempty source ~key:"APP_ENV" with
        | None -> Config.App_env.Development
        | Some raw -> (
            match Config.App_env.of_string raw with
            | Ok e -> e
            | Error _ -> Config.App_env.Development))
  in
  let eff_source =
    Config.Source.make
      ~env:(fun k ->
        match (k, target_env, public_dir_override) with
        | "APP_ENV", Some e, _ -> Some (Config.App_env.to_string e)
        | "PUBLIC_DIR", _, Some d -> Some d
        | _ -> Config.Source.get source k)
      ()
  in
  let decoded_cfg, boot_issues =
    match Config.decode eff_source with
    | Ok cfg -> (Some cfg, [])
    | Error issues -> (None, issues)
  in
  let fingerprint = Option.map Config.fingerprint decoded_cfg in
  let public_dir =
    match public_dir_override with
    | Some d when String.length (String.trim d) > 0 -> String.trim d
    | _ -> (
        match Config.Source.optional_nonempty eff_source ~key:"PUBLIC_DIR" with
        | Some d -> d
        | None -> "public")
  in
  let eff_allow_local_https =
    match allow_local_https with
    | Some b -> b
    | None ->
        parse_bool_flag eff_source ~key:"CAMAVEL_ALLOW_LOCAL_HTTPS"
          ~default:false
  in
  let has_in_app_tls =
    Option.is_some
      (Config.Source.optional_nonempty eff_source ~key:"TLS_CERT_PATH")
    && Option.is_some
         (Config.Source.optional_nonempty eff_source ~key:"TLS_KEY_PATH")
  in
  let eff_allow_direct_edge =
    match allow_direct_http_edge with
    | Some b -> b || has_in_app_tls
    | None ->
        parse_bool_flag eff_source ~key:"CAMAVEL_DIRECT_HTTP_EDGE"
          ~default:false
        || has_in_app_tls
  in
  let checks =
    match effective_env with
    | Config.App_env.Production ->
        [
          check_app_key_entropy
            ~raw_app_key:(Config.Source.get eff_source "APP_KEY");
          check_app_url_https ~allow_local_https:eff_allow_local_https
            eff_source;
          check_database_url_postgres eff_source;
          check_vite_manifest ~public_dir ~file_exists ~file_size eff_source;
          check_trusted_proxies ~allow_direct_http_edge:eff_allow_direct_edge
            eff_source;
          check_production_drivers_and_probes ~allow_chaos_probes eff_source;
          check_tls_certificate_preflight ~tls_min_days ~now ~tls_verifier
            eff_source;
        ]
    | Config.App_env.Development | Config.App_env.Test ->
        let key_item =
          let raw_key = Config.Source.get eff_source "APP_KEY" in
          match raw_key with
          | None ->
              {
                id = "app_key_entropy";
                key = "APP_KEY";
                status = Fail;
                code = "app_key_missing";
                message = "APP_KEY is not set.";
                remediation = Some "Set APP_KEY to at least 32 bytes.";
              }
          | Some raw -> (
              match Secret.decode_app_key raw with
              | Ok _ ->
                  {
                    id = "app_key_entropy";
                    key = "APP_KEY";
                    status = Pass;
                    code = "app_key_valid";
                    message = "APP_KEY decoded cleanly for non-production use.";
                    remediation = None;
                  }
              | Error err ->
                  {
                    id = "app_key_entropy";
                    key = "APP_KEY";
                    status = Fail;
                    code = "app_key_decode_failed";
                    message = Secret.decode_error_to_string err;
                    remediation = Some "Set APP_KEY to at least 32 bytes.";
                  })
        in
        let config_decode_item =
          match boot_issues with
          | [] ->
              {
                id = "config_decode";
                key = "APP_ENV";
                status = Pass;
                code = "config_decode_ok";
                message =
                  Printf.sprintf "Configuration decoded cleanly for %s."
                    (Config.App_env.to_string effective_env);
                remediation = None;
              }
          | issues ->
              {
                id = "config_decode";
                key = "APP_ENV";
                status = Fail;
                code = "config_decode_failed";
                message =
                  Printf.sprintf "Configuration decoding reported %d issue(s)."
                    (List.length issues);
                remediation =
                  Some
                    "Resolve the reported bootIssues and re-run config:check.";
              }
        in
        [ key_item; config_decode_item ]
  in
  let has_fail = List.exists (fun c -> c.status = Fail) checks in
  let ok = boot_issues = [] && not has_fail in
  { target_env = effective_env; ok; fingerprint; checks; boot_issues }

let check_item_to_yojson (c : check_item) : Yojson.Safe.t =
  `Assoc
    [
      ("id", `String c.id);
      ("key", `String c.key);
      ("status", `String (severity_to_string c.status));
      ("code", `String c.code);
      ("message", `String c.message);
      ( "remediation",
        match c.remediation with None -> `Null | Some r -> `String r );
    ]

let boot_issue_to_yojson (i : Config.Boot_error.issue) : Yojson.Safe.t =
  `Assoc
    [
      ("key", `String i.key);
      ("code", `String i.code);
      ("message", `String i.message);
    ]

let report_to_yojson (r : report) : Yojson.Safe.t =
  let passed =
    List.fold_left (fun n c -> if c.status = Pass then n + 1 else n) 0 r.checks
  in
  let warnings =
    List.fold_left (fun n c -> if c.status = Warn then n + 1 else n) 0 r.checks
  in
  let failed =
    List.fold_left (fun n c -> if c.status = Fail then n + 1 else n) 0 r.checks
  in
  `Assoc
    [
      ("targetEnv", `String (Config.App_env.to_string r.target_env));
      ( "fingerprint",
        match r.fingerprint with None -> `Null | Some fp -> `String fp );
      ( "summary",
        `Assoc
          [
            ("passed", `Int passed);
            ("warnings", `Int warnings);
            ("failed", `Int failed);
          ] );
      ("checks", `List (List.map check_item_to_yojson r.checks));
      ("bootIssues", `List (List.map boot_issue_to_yojson r.boot_issues));
    ]
