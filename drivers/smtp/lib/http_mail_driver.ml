(* MIT License. HTTPS JSON transactional mail driver for Resend and Postmark. *)

type provider = Resend | Postmark

let provider_to_string = function Resend -> "resend" | Postmark -> "postmark"

let default_endpoint = function
  | Resend -> Uri.of_string "https://api.resend.com/emails"
  | Postmark -> Uri.of_string "https://api.postmarkapp.com/email"

let issue ~key ~code message =
  Error [ { Camavel.Config.Boot_error.key; code; message } ]

let has_ctl_or_ws s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else
      let c = Char.code s.[i] in
      if c <= 0x20 || c >= 0x7f then true else loop (i + 1)
  in
  loop 0

let validate_endpoint u =
  match (Uri.scheme u, Uri.host u) with
  | Some sch, Some host when host <> "" ->
      let sch_l = String.lowercase_ascii sch in
      if sch_l <> "http" && sch_l <> "https" then
        issue ~key:"MAIL_HTTP_ENDPOINT" ~code:"invalid_endpoint_scheme"
          "MAIL_HTTP_ENDPOINT must use http:// or https://"
      else if Option.is_some (Uri.user u) || Option.is_some (Uri.password u)
      then
        issue ~key:"MAIL_HTTP_ENDPOINT" ~code:"endpoint_userinfo_forbidden"
          "MAIL_HTTP_ENDPOINT must not contain embedded userinfo"
      else Ok u
  | _ ->
      issue ~key:"MAIL_HTTP_ENDPOINT" ~code:"invalid_endpoint"
        "MAIL_HTTP_ENDPOINT must be a valid http:// or https:// URL"

module Config = struct
  type t = {
    provider : provider;
    api_token : Camavel.Secret.t;
    endpoint : Uri.t;
    message_stream : string;
    timeout_s : float;
  }

  let make ~provider ~api_token ?endpoint ?(message_stream = "outbound")
      ?(timeout_s = 15.0) () =
    let open Camavel.Config.Source.Syntax in
    let ep_res =
      validate_endpoint
        (Option.value endpoint ~default:(default_endpoint provider))
    in
    let stream_res =
      let s = String.trim message_stream in
      if s = "" || has_ctl_or_ws s then
        issue ~key:"MAIL_HTTP_MESSAGE_STREAM" ~code:"invalid_message_stream"
          "MAIL_HTTP_MESSAGE_STREAM must be non-empty and free of whitespace \
           or control characters"
      else Ok s
    in
    let timeout_res =
      if (not (Float.is_finite timeout_s)) || timeout_s <= 0.0 then
        issue ~key:"MAIL_HTTP_TIMEOUT_S" ~code:"invalid_positive_float"
          "MAIL_HTTP_TIMEOUT_S must be a finite positive number"
      else Ok timeout_s
    in
    let+ endpoint = ep_res
    and+ message_stream = stream_res
    and+ timeout_s = timeout_res in
    { provider; api_token; endpoint; message_stream; timeout_s }

  let decode src =
    let open Camavel.Config.Source.Syntax in
    let require_nonempty = Camavel.Config.Source.require_nonempty in
    let optional_nonempty = Camavel.Config.Source.optional_nonempty in
    let provider_res =
      match require_nonempty src ~key:"MAIL_HTTP_PROVIDER" with
      | Error _ as e -> e
      | Ok raw -> (
          match String.lowercase_ascii raw with
          | "resend" -> Ok Resend
          | "postmark" -> Ok Postmark
          | other ->
              issue ~key:"MAIL_HTTP_PROVIDER" ~code:"invalid_provider"
                (Printf.sprintf
                   "MAIL_HTTP_PROVIDER must be resend or postmark (got %S)"
                   other))
    in
    let token_res =
      match require_nonempty src ~key:"MAIL_HTTP_API_TOKEN" with
      | Error _ as e -> e
      | Ok raw -> (
          match Camavel.Secret.of_nonempty_token raw with
          | Ok s -> Ok s
          | Error `Empty ->
              issue ~key:"MAIL_HTTP_API_TOKEN" ~code:"empty"
                "MAIL_HTTP_API_TOKEN cannot be empty")
    in
    let endpoint_res =
      match optional_nonempty src ~key:"MAIL_HTTP_ENDPOINT" with
      | None -> Ok None
      | Some raw ->
          if has_ctl_or_ws raw then
            issue ~key:"MAIL_HTTP_ENDPOINT" ~code:"invalid_endpoint"
              "MAIL_HTTP_ENDPOINT contains invalid characters"
          else
            Result.map (fun u -> Some u) (validate_endpoint (Uri.of_string raw))
    in
    let message_stream =
      Option.value
        (optional_nonempty src ~key:"MAIL_HTTP_MESSAGE_STREAM")
        ~default:"outbound"
    in
    let timeout_res =
      match optional_nonempty src ~key:"MAIL_HTTP_TIMEOUT_S" with
      | None -> Ok 15.0
      | Some raw -> (
          match float_of_string_opt raw with
          | Some f when Float.is_finite f && f > 0.0 -> Ok f
          | _ ->
              issue ~key:"MAIL_HTTP_TIMEOUT_S" ~code:"invalid_positive_float"
                (Printf.sprintf
                   "MAIL_HTTP_TIMEOUT_S must be a finite positive number (got \
                    %S)"
                   raw))
    in
    let decoded =
      let+ provider = provider_res
      and+ api_token = token_res
      and+ endpoint = endpoint_res
      and+ timeout_s = timeout_res in
      (provider, api_token, endpoint, timeout_s)
    in
    match decoded with
    | Error _ as e -> e
    | Ok (provider, api_token, endpoint, timeout_s) ->
        make ~provider ~api_token ?endpoint ~message_stream ~timeout_s ()

  let pp fmt cfg =
    Format.fprintf fmt
      "{ provider = %S; api_token = %a; endpoint = %S; message_stream = %S; \
       timeout_s = %.2f }"
      (provider_to_string cfg.provider)
      Camavel.Secret.pp cfg.api_token
      (Uri.to_string cfg.endpoint)
      cfg.message_stream cfg.timeout_s
end

type https_wrapper =
  Uri.t ->
  [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t ->
  [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t

type t = {
  config : Config.t;
  net : [ `Generic ] Eio.Net.ty Eio.Resource.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  https : https_wrapper option;
}

let make ~config ~net ~clock ?https () =
  { config; net :> [ `Generic ] Eio.Net.ty Eio.Resource.t; clock; https }

let format_addr raw =
  Camavel.Mail.Address.of_raw raw
  |> Result.map Camavel.Mail.Address.format_rfc5322

let format_addr_list xs =
  let rec loop acc = function
    | [] -> Ok (List.rev acc)
    | a :: rest -> (
        match format_addr a with
        | Error _ as e -> e
        | Ok s -> loop (s :: acc) rest)
  in
  loop [] xs

let encode_request_json ~provider ~message_stream (msg : Camavel.Mail.message) =
  match Camavel.Mail.validate_message msg with
  | Error _ as err -> err
  | Ok () -> (
      match
        ( format_addr msg.from_,
          format_addr_list msg.to_,
          format_addr_list msg.cc,
          format_addr_list msg.bcc,
          match msg.reply_to with
          | None -> Ok None
          | Some r -> Result.map (fun s -> Some s) (format_addr r) )
      with
      | Error e, _, _, _, _
      | _, Error e, _, _, _
      | _, _, Error e, _, _
      | _, _, _, Error e, _
      | _, _, _, _, Error e ->
          Error (e :> Camavel.Mail.error)
      | Ok from_s, Ok to_l, Ok cc_l, Ok bcc_l, Ok reply_to_opt -> (
          match provider with
          | Resend ->
              let fields =
                ref
                  [
                    ("from", `String from_s);
                    ("to", `List (List.map (fun s -> `String s) to_l));
                    ("cc", `List (List.map (fun s -> `String s) cc_l));
                    ("bcc", `List (List.map (fun s -> `String s) bcc_l));
                    ("subject", `String msg.subject);
                    ("text", `String msg.text_body);
                  ]
              in
              Option.iter
                (fun rt -> fields := !fields @ [ ("reply_to", `String rt) ])
                reply_to_opt;
              Option.iter
                (fun html -> fields := !fields @ [ ("html", `String html) ])
                msg.html_body;
              if msg.headers <> [] then
                fields :=
                  !fields
                  @ [
                      ( "headers",
                        `Assoc
                          (List.map (fun (k, v) -> (k, `String v)) msg.headers)
                      );
                    ];
              Ok (`Assoc !fields)
          | Postmark ->
              let fields =
                ref
                  [
                    ("From", `String from_s);
                    ("To", `String (String.concat ", " to_l));
                  ]
              in
              if cc_l <> [] then
                fields :=
                  !fields @ [ ("Cc", `String (String.concat ", " cc_l)) ];
              if bcc_l <> [] then
                fields :=
                  !fields @ [ ("Bcc", `String (String.concat ", " bcc_l)) ];
              Option.iter
                (fun rt -> fields := !fields @ [ ("ReplyTo", `String rt) ])
                reply_to_opt;
              fields :=
                !fields
                @ [
                    ("Subject", `String msg.subject);
                    ("TextBody", `String msg.text_body);
                  ];
              Option.iter
                (fun html -> fields := !fields @ [ ("HtmlBody", `String html) ])
                msg.html_body;
              fields := !fields @ [ ("MessageStream", `String message_stream) ];
              if msg.headers <> [] then
                fields :=
                  !fields
                  @ [
                      ( "Headers",
                        `List
                          (List.map
                             (fun (k, v) ->
                               `Assoc
                                 [ ("Name", `String k); ("Value", `String v) ])
                             msg.headers) );
                    ];
              Ok (`Assoc !fields)))

let redact_token ~token s =
  let raw = Camavel.Secret.expose_for_crypto token in
  let rlen = String.length raw in
  if rlen = 0 then s
  else
    let slen = String.length s in
    let buf = Buffer.create slen in
    let rec loop i =
      if i >= slen then ()
      else if i + rlen <= slen && String.sub s i rlen = raw then (
        Buffer.add_string buf "<REDACTED>";
        loop (i + rlen))
      else (
        Buffer.add_char buf s.[i];
        loop (i + 1))
    in
    loop 0;
    Buffer.contents buf

let extract_idempotency_key (msg : Camavel.Mail.message) =
  match msg.idempotency_key with
  | Some k when String.trim k <> "" -> Some (String.trim k)
  | _ ->
      List.find_map
        (fun (k, v) ->
          if
            String.equal
              (String.lowercase_ascii (String.trim k))
              "x-camavel-idempotency-key"
          then Some (String.trim v)
          else None)
        msg.headers

let extract_json_error_detail body =
  try
    match Yojson.Safe.from_string body with
    | `Assoc kvs -> (
        let str_opt k =
          match List.assoc_opt k kvs with
          | Some (`String s) -> Some s
          | _ -> None
        in
        match (str_opt "message", str_opt "Message") with
        | Some m, _ | None, Some m -> m
        | None, None -> body)
    | _ -> body
  with _ -> body

let driver_name = "http_mail"

let send t (msg : Camavel.Mail.message) =
  let cfg = t.config in
  match
    encode_request_json ~provider:cfg.provider
      ~message_stream:cfg.message_stream msg
  with
  | Error _ as err -> err
  | Ok json -> (
      let payload = Yojson.Safe.to_string json in
      let raw_token = Camavel.Secret.expose_for_crypto cfg.api_token in
      let auth_headers =
        match cfg.provider with
        | Resend -> (
            [ ("Authorization", "Bearer " ^ raw_token) ]
            @
            match extract_idempotency_key msg with
            | Some ikey -> [ ("Idempotency-Key", ikey) ]
            | None -> [])
        | Postmark -> [ ("X-Postmark-Server-Token", raw_token) ]
      in
      let headers =
        Http.Header.of_list
          ([
             ("Content-Type", "application/json");
             ("Accept", "application/json");
             ("Connection", "close");
           ]
          @ auth_headers)
      in
      let call () =
        Eio.Switch.run @@ fun sw ->
        let client = Cohttp_eio.Client.make ~https:t.https t.net in
        let resp, body =
          Cohttp_eio.Client.post client ~sw ~headers
            ~body:(Cohttp_eio.Body.of_string payload)
            cfg.endpoint
        in
        let status_code = Http.Status.to_int (Http.Response.status resp) in
        let resp_body =
          try Eio.Buf_read.(parse_exn take_all) body ~max_size:65_536 with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | _ -> ""
        in
        let clean_detail =
          redact_token ~token:cfg.api_token
            (extract_json_error_detail resp_body)
        in
        let drv_label = provider_to_string cfg.provider in
        if status_code = 200 || status_code = 201 then
          try
            let parsed = Yojson.Safe.from_string resp_body in
            let msg_id_res =
              match (cfg.provider, parsed) with
              | Resend, `Assoc kvs -> (
                  match List.assoc_opt "id" kvs with
                  | Some (`String id) when id <> "" -> Ok id
                  | _ ->
                      Error
                        (`Transport_failed
                           "Resend response missing non-empty id field"))
              | Postmark, `Assoc kvs -> (
                  let err_code =
                    match List.assoc_opt "ErrorCode" kvs with
                    | Some (`Int n) -> n
                    | _ -> -1
                  in
                  if err_code <> 0 then
                    Error
                      (`Transport_failed
                         (Printf.sprintf "Postmark ErrorCode=%d: %s" err_code
                            clean_detail))
                  else
                    match List.assoc_opt "MessageID" kvs with
                    | Some (`String id) when id <> "" -> Ok id
                    | _ ->
                        Error
                          (`Transport_failed
                             "Postmark response missing non-empty MessageID \
                              field"))
              | _ ->
                  Error
                    (`Transport_failed
                       (Printf.sprintf "Unexpected %s JSON response shape"
                          drv_label))
            in
            match msg_id_res with
            | Error _ as e -> e
            | Ok message_id ->
                Ok
                  {
                    Camavel.Mail.message_id;
                    driver = drv_label;
                    sent_at_s = Eio.Time.now t.clock;
                  }
          with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | exn ->
              let clean_exn =
                redact_token ~token:cfg.api_token (Printexc.to_string exn)
              in
              Error
                (`Transport_failed
                   (Printf.sprintf "Failed to parse %s JSON response: %s"
                      drv_label clean_exn))
        else if status_code = 422 then
          Error
            (`Invalid_recipient
               (Printf.sprintf "%s rejected recipient (422): %s" drv_label
                  clean_detail))
        else
          Error
            (`Transport_failed
               (Printf.sprintf "%s HTTP %d: %s" drv_label status_code
                  clean_detail))
      in
      try
        match
          Eio.Time.with_timeout t.clock cfg.timeout_s (fun () -> Ok (call ()))
        with
        | Ok res -> res
        | Error `Timeout ->
            Error
              (`Transport_failed
                 (Printf.sprintf "%s HTTP request timed out after %.1fs"
                    (provider_to_string cfg.provider)
                    cfg.timeout_s))
      with
      | Eio.Cancel.Cancelled _ as exn -> raise exn
      | exn ->
          let clean =
            redact_token ~token:cfg.api_token (Printexc.to_string exn)
          in
          Error
            (`Transport_failed
               (Printf.sprintf "%s HTTP transport error: %s"
                  (provider_to_string cfg.provider)
                  clean)))

let to_mail drv =
  let name = provider_to_string drv.config.provider in
  Camavel.Mail.Driver.make ~driver_name:name ~send:(fun msg -> send drv msg)
