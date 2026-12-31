(* MIT License. Development-only /_dev/mail HTML and JSON inspector (404 in production). *)

module Http = Camavel_http
module Html = Camavel_html

let no_store resp = Http.Response.with_header "Cache-Control" "no-store" resp

let inspector_csp =
  "default-src 'none'; style-src 'self' 'unsafe-inline'; img-src 'self' data:; \
   frame-ancestors 'none'; base-uri 'none'; form-action 'self'"

let with_inspector_csp resp =
  Http.Response.with_header "Content-Security-Policy" inspector_csp resp

let not_found_no_store () =
  Http.Response.empty Http.Status.not_found |> no_store

let forbidden_no_store () =
  Http.Response.text Http.Status.forbidden
    "Dev mail inspector is restricted to loopback clients."
  |> no_store

let is_loopback_client_addr raw =
  let s = String.lowercase_ascii (String.trim raw) in
  let s =
    if String.starts_with ~prefix:"tcp:" s then
      String.sub s 4 (String.length s - 4)
    else s
  in
  if String.starts_with ~prefix:"unix:" s then true
  else if
    s = "127.0.0.1"
    || String.starts_with ~prefix:"127.0.0.1:" s
    || s = "::1" || s = "[::1]"
    || String.starts_with ~prefix:"[::1]:" s
    || s = "localhost"
    || String.starts_with ~prefix:"localhost:" s
    || s = "::ffff:127.0.0.1"
    || String.starts_with ~prefix:"[::ffff:127.0.0.1]:" s
  then true
  else false

let inject_srcdoc_csp html =
  let meta =
    "<meta http-equiv=\"Content-Security-Policy\" content=\"default-src \
     'none'; style-src 'unsafe-inline'\">"
  in
  let lower = String.lowercase_ascii html in
  let hlen = String.length lower in
  let rec find_head i =
    if i + 5 > hlen then None
    else if String.sub lower i 5 = "<head" then
      match String.index_from_opt lower (i + 5) '>' with
      | Some gt -> Some (gt + 1)
      | None -> None
    else find_head (i + 1)
  in
  match find_head 0 with
  | Some pos ->
      String.sub html 0 pos ^ meta
      ^ String.sub html pos (String.length html - pos)
  | None -> meta ^ html

let contains_ci ~needle haystack =
  let h = String.lowercase_ascii haystack in
  let n = String.lowercase_ascii needle in
  let hlen = String.length h in
  let nlen = String.length n in
  if nlen = 0 then true
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub h i nlen = n then true
      else loop (i + 1)
    in
    loop 0

let prefers_json req =
  match Http.Request.query_param req "format" with
  | Some f when String.lowercase_ascii (String.trim f) = "json" -> true
  | _ -> (
      match Http.Request.header req "Accept" with
      | Some acc ->
          contains_ci ~needle:"application/json" acc
          && not (contains_ci ~needle:"text/html" acc)
      | None -> false)

let strip_dev_mail_prefix path =
  let prefix = "/_dev/mail" in
  if String.equal path prefix then "/"
  else if String.starts_with ~prefix:(prefix ^ "/") path then
    String.sub path (String.length prefix)
      (String.length path - String.length prefix)
  else if path = "" then "/"
  else path

let normalized_allowed_origins (cfg : Config.t) =
  List.filter_map Http.Csrf.normalize_origin cfg.allowed_origins

let verify_origin_without_session ~(config : Config.t) req =
  let allowed = normalized_allowed_origins config in
  let sfs =
    Http.Request.header req "Sec-Fetch-Site"
    |> Option.map (fun s -> String.lowercase_ascii (String.trim s))
  in
  if sfs = Some "cross-site" then Error `Cross_site_fetch
  else
    match Http.Request.header req "Origin" with
    | Some raw -> (
        match Http.Csrf.normalize_origin raw with
        | Some norm when List.mem norm allowed -> Ok ()
        | _ -> Error (`Origin_mismatch raw))
    | None -> (
        match Http.Request.header req "Referer" with
        | Some raw_ref -> (
            let u = Uri.of_string raw_ref in
            match (Uri.scheme u, Uri.host u) with
            | Some sch, Some host -> (
                let port_s =
                  match Uri.port u with
                  | Some p -> Printf.sprintf ":%d" p
                  | None -> ""
                in
                let origin_raw = Printf.sprintf "%s://%s%s" sch host port_s in
                match Http.Csrf.normalize_origin origin_raw with
                | Some norm when List.mem norm allowed -> Ok ()
                | _ -> Error (`Origin_mismatch origin_raw))
            | _ -> Error (`Origin_mismatch raw_ref))
        | None ->
            if sfs = Some "same-site" then Error (`Origin_mismatch "same-site")
            else Error (`Origin_mismatch "missing-origin"))

let extract_form_fields req =
  match Http.Request.header req "Content-Type" with
  | Some ct
    when String.starts_with ~prefix:"application/x-www-form-urlencoded"
           (String.lowercase_ascii (String.trim ct)) -> (
      match Http.Request.read_body ~max_bytes:16_384 req with
      | Ok body -> Uri.query_of_encoded body
      | Error _ -> [])
  | _ -> []

let verify_clear_request ~config ?load_session ~meth req =
  let form_fields = extract_form_fields req in
  let method_ok =
    match meth with
    | Camavel_shared.Route.Method.DELETE -> true
    | Camavel_shared.Route.Method.POST -> (
        match List.assoc_opt "_method" form_fields with
        | Some (v :: _) ->
            String.equal (String.uppercase_ascii (String.trim v)) "DELETE"
        | _ -> false)
    | _ -> false
  in
  if not method_ok then Error `Invalid_method_override
  else
    let form_token =
      match List.assoc_opt Http.Csrf.form_field_name form_fields with
      | Some (tok :: _) -> Some tok
      | _ -> None
    in
    match load_session with
    | Some get_session ->
        let session = get_session req in
        Http.Csrf.verify ~allowed_origins:config.Config.allowed_origins ~session
          ?form_token req
        |> Result.map_error (fun e -> `Csrf e)
    | None ->
        verify_origin_without_session ~config req
        |> Result.map_error (fun e -> `Csrf e)

let render_shell ~(config : Config.t) ~title body_nodes =
  Html.document
    (Html.html
       [ Html.lang "en" ]
       [
         Html.head []
           [
             Html.meta [ Html.charset "utf-8" ];
             Html.meta
               [
                 Html.name "viewport";
                 Html.content "width=device-width, initial-scale=1";
               ];
             Html.title [] [ Html.text title ];
             Html.link
               [ Html.rel "stylesheet"; Html.attr "href" "/assets/app.css" ];
           ];
         Html.body []
           [
             Html.header
               [
                 Html.style
                   "border-bottom:1px solid #d4d4d8;padding:12px \
                    20px;display:flex;justify-content:space-between;align-items:center";
               ]
               [
                 Html.div []
                   [
                     Html.a
                       [
                         Html.attr "href" "/_dev/mail";
                         Html.style "font-weight:700;text-decoration:none";
                       ]
                       [ Html.text (config.app_name ^ " Dev Mail Inspector") ];
                   ];
                 Html.span
                   [
                     Html.style
                       "font-family:monospace;font-size:12px;padding:2px \
                        8px;border:1px solid #b34700;border-radius:999px";
                   ]
                   [
                     Html.text
                       ("APP_ENV=" ^ Config.App_env.to_string config.app_env);
                   ];
               ];
             Html.main
               [ Html.style "max-width:960px;margin:24px auto;padding:0 20px" ]
               body_nodes;
           ];
       ])

let render_inbox_html ~(config : Config.t) ?csrf_token
    (entries : Mail_capture.captured_entry list) =
  let clear_form =
    if entries = [] then Html.empty
    else
      Html.form
        [
          Html.attr "method" "post";
          Html.attr "action" "/_dev/mail/clear";
          Html.style "display:inline";
        ]
        [
          Html.input
            [ Html.type_ "hidden"; Html.name "_method"; Html.value "DELETE" ];
          Html.of_option Html.csrf_input csrf_token;
          Html.button
            [ Html.type_ "submit" ]
            [ Html.text "Clear captured mail" ];
        ]
  in
  let content =
    if entries = [] then
      Html.section []
        [
          Html.h1 [] [ Html.text "Captured mail inbox (0)" ];
          Html.p []
            [
              Html.text
                "No emails have been captured yet. Send or queue a mailable in \
                 development to inspect it here.";
            ];
        ]
    else
      let rows =
        List.map
          (fun (e : Mail_capture.captured_entry) ->
            let to_str =
              let addrs =
                if e.message.to_ <> [] then e.message.to_
                else if e.message.cc <> [] then e.message.cc
                else e.message.bcc
              in
              String.concat ", "
                (List.map (fun (a : Mail_mailable.address) -> a.email) addrs)
            in
            let detail_href = "/_dev/mail/" ^ e.id in
            let eml_href = detail_href ^ "?format=eml" in
            Html.tr []
              [
                Html.td []
                  [
                    Html.a
                      [ Html.attr "href" detail_href ]
                      [ Html.text e.message.subject ];
                  ];
                Html.td [] [ Html.text to_str ];
                Html.td []
                  [ Html.text (Option.value ~default:"raw" e.mailable_name) ];
                Html.td [] [ Html.text e.captured_at ];
                Html.td []
                  [ Html.a [ Html.attr "href" eml_href ] [ Html.text ".eml" ] ];
              ])
          entries
      in
      Html.section []
        [
          Html.div
            [
              Html.style
                "display:flex;justify-content:space-between;align-items:center;margin-bottom:16px";
            ]
            [
              Html.h1 []
                [
                  Html.text
                    (Printf.sprintf "Captured mail inbox (%d)"
                       (List.length entries));
                ];
              clear_form;
            ];
          Html.table
            [ Html.style "width:100%;border-collapse:collapse" ]
            [
              Html.thead []
                [
                  Html.tr []
                    [
                      Html.th [] [ Html.text "Subject" ];
                      Html.th [] [ Html.text "To" ];
                      Html.th [] [ Html.text "Mailable" ];
                      Html.th [] [ Html.text "Captured at" ];
                      Html.th [] [ Html.text "Raw" ];
                    ];
                ];
              Html.tbody [] rows;
            ];
        ]
  in
  render_shell ~config ~title:"Dev Mail Inspector" [ content ]

let render_detail_html ~(config : Config.t) ~tab ~eml_opt
    (entry : Mail_capture.captured_entry) =
  let detail_base = "/_dev/mail/" ^ entry.id in
  let links_card =
    if entry.extracted_links = [] then Html.empty
    else
      Html.section
        [
          Html.style
            "border:1px solid #d4d4d8;border-radius:8px;padding:12px \
             16px;margin:16px 0";
        ]
        [
          Html.h2 [] [ Html.text "Extracted action links" ];
          Html.ul []
            (List.map
               (fun (l : Mail_capture.extracted_link) ->
                 let label =
                   match l.source with
                   | Html_anchor { label } when label <> "" -> label
                   | _ -> l.url
                 in
                 Html.li []
                   [
                     Html.a
                       [
                         Html.unsafe_external_href l.url;
                         Html.attr "rel" "noopener noreferrer";
                       ]
                       [ Html.text label ];
                     Html.text " ";
                     Html.code [] [ Html.text l.url ];
                   ])
               entry.extracted_links);
        ]
  in
  let to_str =
    String.concat ", "
      (List.map (fun (a : Mail_mailable.address) -> a.email) entry.message.to_)
  in
  let cc_str =
    String.concat ", "
      (List.map (fun (a : Mail_mailable.address) -> a.email) entry.message.cc)
  in
  let bcc_str =
    String.concat ", "
      (List.map (fun (a : Mail_mailable.address) -> a.email) entry.message.bcc)
  in
  let nav_tabs =
    Html.nav
      [ Html.style "display:flex;gap:12px;margin:16px 0" ]
      [
        Html.a
          [ Html.attr "href" (detail_base ^ "?tab=html") ]
          [ Html.text "HTML" ];
        Html.a
          [ Html.attr "href" (detail_base ^ "?tab=text") ]
          [ Html.text "Plain text" ];
        Html.a
          [ Html.attr "href" (detail_base ^ "?tab=headers") ]
          [ Html.text "Headers & .eml" ];
        Html.a
          [ Html.attr "href" (detail_base ^ "?format=eml") ]
          [ Html.text "Download .eml" ];
      ]
  in
  let preview_panel =
    match tab with
    | "text" ->
        Html.section []
          [
            Html.h2 [] [ Html.text "Plain text body" ];
            Html.pre [] [ Html.text entry.message.text_body ];
          ]
    | "headers" ->
        let header_rows =
          List.map
            (fun (k, v) ->
              Html.tr []
                [ Html.th [] [ Html.text k ]; Html.td [] [ Html.text v ] ])
            entry.message.headers
        in
        Html.section []
          [
            Html.h2 [] [ Html.text "Headers" ];
            Html.table [] [ Html.tbody [] header_rows ];
            Html.h2 [] [ Html.text "Raw RFC 5322 .eml" ];
            Html.pre []
              [ Html.text (Option.value ~default:"(missing .eml)" eml_opt) ];
          ]
    | _ -> (
        match entry.message.html_body with
        | Some html ->
            Html.section []
              [
                Html.h2 [] [ Html.text "Sandboxed HTML preview" ];
                Html.el "iframe"
                  [
                    Html.attr "sandbox" "";
                    Html.attr "srcdoc" (inject_srcdoc_csp html);
                    Html.attr "title" "Email HTML preview";
                    Html.style
                      "width:100%;min-height:420px;border:1px solid \
                       #d4d4d8;border-radius:8px;background:#ffffff";
                  ]
                  [];
                Html.h3 [] [ Html.text "Plain text companion" ];
                Html.pre [] [ Html.text entry.message.text_body ];
              ]
        | None ->
            Html.section []
              [
                Html.h2 [] [ Html.text "Plain text body" ];
                Html.pre [] [ Html.text entry.message.text_body ];
              ])
  in
  let nodes =
    [
      Html.p []
        [
          Html.a [ Html.attr "href" "/_dev/mail" ] [ Html.text "Back to inbox" ];
        ];
      Html.h1 [] [ Html.text entry.message.subject ];
      Html.dl []
        ([
           Html.dt [] [ Html.text "From" ];
           Html.dd [] [ Html.text entry.message.from_.email ];
           Html.dt [] [ Html.text "To" ];
           Html.dd [] [ Html.text to_str ];
         ]
        @ (if entry.message.cc <> [] then
             [ Html.dt [] [ Html.text "Cc" ]; Html.dd [] [ Html.text cc_str ] ]
           else [])
        @ (if entry.message.bcc <> [] then
             [
               Html.dt [] [ Html.text "Bcc" ]; Html.dd [] [ Html.text bcc_str ];
             ]
           else [])
        @ (match entry.message.reply_to with
          | Some r ->
              [
                Html.dt [] [ Html.text "Reply-To" ];
                Html.dd [] [ Html.text r.email ];
              ]
          | None -> [])
        @ [
            Html.dt [] [ Html.text "Captured at" ];
            Html.dd [] [ Html.text entry.captured_at ];
          ]);
      links_card;
      nav_tabs;
      preview_panel;
    ]
  in
  render_shell ~config ~title:entry.message.subject nodes

let inbox_to_yojson ~(config : Config.t)
    (entries : Mail_capture.captured_entry list) =
  let item_json (e : Mail_capture.captured_entry) =
    `Assoc
      [
        ("id", `String e.id);
        ("capturedAt", `String e.captured_at);
        ( "mailable",
          match e.mailable_name with Some m -> `String m | None -> `Null );
        ("subject", `String e.message.subject);
        ( "to",
          `List
            (List.map
               (fun (a : Mail_mailable.address) -> `String a.email)
               e.message.to_) );
        ( "cc",
          `List
            (List.map
               (fun (a : Mail_mailable.address) -> `String a.email)
               e.message.cc) );
        ( "bcc",
          `List
            (List.map
               (fun (a : Mail_mailable.address) -> `String a.email)
               e.message.bcc) );
        ( "replyTo",
          match e.message.reply_to with
          | Some r -> `String r.email
          | None -> `Null );
        ( "extractedLinks",
          `List
            (List.map
               (fun (l : Mail_capture.extracted_link) -> `String l.url)
               e.extracted_links) );
        ("detailUrl", `String ("/_dev/mail/" ^ e.id));
        ("emlUrl", `String ("/_dev/mail/" ^ e.id ^ "?format=eml"));
      ]
  in
  `Assoc
    [
      ("schemaVersion", `Int 1);
      ("environment", `String (Config.App_env.to_string config.app_env));
      ("count", `Int (List.length entries));
      ("messages", `List (List.map item_json entries));
    ]

let detail_to_yojson (e : Mail_capture.captured_entry) =
  let link_json (l : Mail_capture.extracted_link) =
    match l.source with
    | Html_anchor { label } ->
        `Assoc
          [
            ("url", `String l.url);
            ("source", `String "html_anchor");
            ("label", `String label);
          ]
    | Plain_text ->
        `Assoc [ ("url", `String l.url); ("source", `String "plain_text") ]
  in
  `Assoc
    [
      ("schemaVersion", `Int 1);
      ("id", `String e.id);
      ("messageId", `String e.message_id);
      ("capturedAt", `String e.captured_at);
      ( "mailable",
        match e.mailable_name with Some m -> `String m | None -> `Null );
      ("subject", `String e.message.subject);
      ("from", `String e.message.from_.email);
      ( "to",
        `List
          (List.map
             (fun (a : Mail_mailable.address) -> `String a.email)
             e.message.to_) );
      ( "cc",
        `List
          (List.map
             (fun (a : Mail_mailable.address) -> `String a.email)
             e.message.cc) );
      ( "bcc",
        `List
          (List.map
             (fun (a : Mail_mailable.address) -> `String a.email)
             e.message.bcc) );
      ( "replyTo",
        match e.message.reply_to with
        | Some r -> `String r.email
        | None -> `Null );
      ( "headers",
        `List
          (List.map
             (fun (k, v) -> `List [ `String k; `String v ])
             e.message.headers) );
      ("extractedLinks", `List (List.map link_json e.extracted_links));
      ("textBody", `String e.message.text_body);
      ( "htmlBody",
        match e.message.html_body with Some h -> `String h | None -> `Null );
      ("emlFilename", `String e.eml_filename);
      ("emlBytes", `Int e.eml_bytes);
    ]

let is_forwarded req =
  List.exists
    (fun name -> Option.is_some (Http.Request.header req name))
    [
      "Forwarded";
      "X-Forwarded-For";
      "X-Forwarded-Host";
      "X-Forwarded-Proto";
      "X-Real-IP";
    ]

let handler ~(config : Config.t) ~fs ?load_session ?(allow_remote_dev = false)
    () : Http.handler =
 fun req ->
  (* Hard production fail-closed guard: zero filesystem access in production. *)
  if Config.App_env.equal config.app_env Config.App_env.Production then
    not_found_no_store ()
  else if
    (not allow_remote_dev)
    && (is_forwarded req
       || not (is_loopback_client_addr (Http.Request.client_addr req)))
  then forbidden_no_store ()
  else
    let sub_path = strip_dev_mail_prefix (Http.Request.path req) in
    let meth = Http.Request.meth req in
    match (meth, sub_path) with
    | Camavel_shared.Route.Method.DELETE, ("/" | "/clear")
    | Camavel_shared.Route.Method.POST, "/clear" -> (
        match verify_clear_request ~config ?load_session ~meth req with
        | Error `Invalid_method_override ->
            Http.Response.text Http.Status.method_not_allowed
              "POST /_dev/mail/clear requires _method=DELETE."
            |> no_store
        | Error (`Csrf err) -> Http.Csrf.error_response req err |> no_store
        | Ok () -> (
            match Mail_capture.clear ~fs ~dir:config.mail_capture_dir with
            | Error msg ->
                Http.Response.text Http.Status.internal_server_error msg
                |> no_store
            | Ok cleared ->
                if
                  meth = Camavel_shared.Route.Method.DELETE
                  && (prefers_json req
                     || Option.is_none (Http.Request.header req "Accept"))
                then
                  Http.Response.json Http.Status.ok
                    (`Assoc
                       [ ("schemaVersion", `Int 1); ("cleared", `Int cleared) ])
                  |> no_store
                else if prefers_json req then
                  Http.Response.json Http.Status.ok
                    (`Assoc
                       [ ("schemaVersion", `Int 1); ("cleared", `Int cleared) ])
                  |> no_store
                else
                  Http.Response.redirect ~status:Http.Status.see_other
                    "/_dev/mail"
                  |> no_store))
    | Camavel_shared.Route.Method.GET, "/" -> (
        match Mail_capture.list ~fs ~dir:config.mail_capture_dir with
        | Error msg ->
            Http.Response.text Http.Status.internal_server_error msg |> no_store
        | Ok entries ->
            if prefers_json req then
              Http.Response.json Http.Status.ok
                (inbox_to_yojson ~config entries)
              |> no_store
            else
              let csrf_token =
                Option.map (fun f -> Http.Csrf.token (f req)) load_session
              in
              Http.Response.html Http.Status.ok
                (render_inbox_html ~config ?csrf_token entries)
              |> with_inspector_csp |> no_store)
    | Camavel_shared.Route.Method.GET, p when String.length p > 1 && p.[0] = '/'
      -> (
        let id = String.sub p 1 (String.length p - 1) in
        if not (Mail_capture.is_valid_entry_id id) then not_found_no_store ()
        else
          let format_opt =
            Http.Request.query_param req "format"
            |> Option.map (fun s -> String.lowercase_ascii (String.trim s))
          in
          match format_opt with
          | Some "eml" -> (
              match
                Mail_capture.read_eml ~fs ~dir:config.mail_capture_dir ~id
              with
              | Ok (Some eml) ->
                  Http.Response.make Http.Status.ok (Http.Body.String eml)
                  |> Http.Response.with_header "Content-Type"
                       "message/rfc822; charset=utf-8"
                  |> Http.Response.with_header "Content-Disposition"
                       (Printf.sprintf "attachment; filename=\"%s.eml\"" id)
                  |> Http.Response.with_header "X-Content-Type-Options"
                       "nosniff"
                  |> no_store
              | Ok None -> not_found_no_store ()
              | Error msg ->
                  Http.Response.text Http.Status.internal_server_error msg
                  |> no_store)
          | _ -> (
              match Mail_capture.get ~fs ~dir:config.mail_capture_dir ~id with
              | Ok None -> not_found_no_store ()
              | Error msg ->
                  Http.Response.text Http.Status.internal_server_error msg
                  |> no_store
              | Ok (Some entry) ->
                  if format_opt = Some "json" || prefers_json req then
                    Http.Response.json Http.Status.ok (detail_to_yojson entry)
                    |> no_store
                  else
                    let tab =
                      Http.Request.query_param req "tab"
                      |> Option.map (fun s ->
                          String.lowercase_ascii (String.trim s))
                      |> Option.value ~default:"html"
                    in
                    let eml_opt =
                      if tab = "headers" then
                        match
                          Mail_capture.read_eml ~fs ~dir:config.mail_capture_dir
                            ~id
                        with
                        | Ok opt -> opt
                        | Error _ -> None
                      else None
                    in
                    Http.Response.html Http.Status.ok
                      (render_detail_html ~config ~tab ~eml_opt entry)
                    |> with_inspector_csp |> no_store))
    | _ -> not_found_no_store ()

let router_entries ~(config : Config.t) ~fs ?load_session ?allow_remote_dev () =
  if Config.App_env.equal config.app_env Config.App_env.Production then []
  else
    [
      Http.Router.mount ~prefix:"/_dev/mail"
        (handler ~config ~fs ?load_session ?allow_remote_dev ());
    ]
