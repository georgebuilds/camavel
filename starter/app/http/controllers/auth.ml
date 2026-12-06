(* MIT License. Starter authentication controllers for Inertia v3 and HTMX 2. *)

module Http = Camavel_http
module Html = Camavel_html
module Inertia = Camavel_inertia
module Route = Camavel_shared.Route
module Fe = Camavel_http.Field_errors
module Web_paths = Starter_shared.Web_paths
module Auth_contract = Starter_shared.Auth_contract
module Ids = Starter_shared.Ids

let max_auth_body_bytes = 16_384
let intended_session_key = Http.Router.Web.intended_url_session_key
let legacy_intended_session_key = "intended_url"

let forgot_password_flash_message =
  "If an account exists for that email address, we have sent a password reset \
   link."

let invalid_credentials_message = "The provided credentials are incorrect."

let invalid_reset_token_message =
  "This password reset link is invalid or has expired."

let login_page =
  Inertia.Page.make ~component:"Auth/Login"
    ~props:Auth_contract.login_page_contract

let register_page =
  Inertia.Page.make ~component:"Auth/Register"
    ~props:Auth_contract.register_page_contract

let forgot_password_page =
  Inertia.Page.make ~component:"Auth/ForgotPassword"
    ~props:Auth_contract.forgot_password_page_contract

let reset_password_page =
  Inertia.Page.make ~component:"Auth/ResetPassword"
    ~props:Auth_contract.reset_password_page_contract

let uuid_counter = Atomic.make 1

let new_user_id () =
  let ms = Int64.of_float (Unix.gettimeofday () *. 1000.0) in
  let seq = Atomic.fetch_and_add uuid_counter 1 in
  let rand_a = seq lxor Hashtbl.hash (Unix.getpid (), ms) land 0x0fff in
  let rand_b_hi = Hashtbl.hash ("u1", seq, ms) land 0x3fff lor 0x8000 in
  let rand_b_lo =
    Int64.logand
      (Int64.logxor
         (Int64.shift_left (Int64.of_int (Hashtbl.hash ("u2", seq))) 20)
         (Int64.of_int (Hashtbl.hash ("u3", ms, seq))))
      0xffffffffffffL
  in
  let time_hi =
    Int64.to_int (Int64.shift_right_logical ms 16) land 0xffffffff
  in
  let time_lo = Int64.to_int ms land 0xffff in
  let ver_rand_a = 0x7000 lor rand_a in
  let raw =
    Printf.sprintf "%08x-%04x-%04x-%04x-%012Lx" time_hi time_lo ver_rand_a
      rand_b_hi rand_b_lo
  in
  Result.get_ok (Ids.User_id.of_string raw)

let int32_count_of_int n =
  match Ids.Int32_count.of_int (max 0 n) with
  | Ok c -> c
  | Error _ -> Ids.Int32_count.zero

let is_json_request req =
  match Http.Request.header req "Content-Type" with
  | Some ct ->
      let low = String.lowercase_ascii (String.trim ct) in
      String.starts_with ~prefix:"application/json" low
  | None -> false

let read_json_body req =
  match Http.Request.read_body ~max_bytes:max_auth_body_bytes req with
  | Error (`Payload_too_large _) -> Error `Payload_too_large
  | Ok raw -> (
      match Yojson.Safe.from_string raw with
      | json -> Ok json
      | exception Yojson.Json_error msg -> Error (`Invalid_json msg))

let pop_flash_string session key =
  let items = Http.Session.pop_flash session in
  match List.assoc_opt key items with Some (`String s) -> Some s | _ -> None

let pop_merged_errors session =
  Http.Session.pop_errors session
  |> List.fold_left (fun acc (_bag, fe) -> Fe.merge acc fe) Fe.empty

let session_intended_opt session =
  match Http.Session.get session ~key:intended_session_key with
  | Some _ as x -> x
  | None -> Http.Session.get session ~key:legacy_intended_session_key

let resolve_intended_opt ~session ~req ?body_intended () =
  let candidate =
    match body_intended with
    | Some _ as x -> x
    | None -> (
        match Http.Request.query_param req "intended" with
        | Some _ as x -> x
        | None -> session_intended_opt session)
  in
  Option.bind candidate Http.Router.Web.sanitize_intended_target

let resolve_post_auth_destination ~default ~session ~req ?body_intended () =
  let candidate =
    match body_intended with
    | Some _ as x -> x
    | None -> (
        match Http.Request.query_param req "intended" with
        | Some _ as x -> x
        | None -> session_intended_opt session)
  in
  Http.Session.remove session ~key:intended_session_key;
  Http.Session.remove session ~key:legacy_intended_session_key;
  match Option.bind candidate Http.Router.Web.sanitize_intended_target with
  | Some safe -> safe
  | None -> default

let build_reset_url ~(ctx : Context.t) ~email ~raw_token =
  let base = ctx.env.config.app_url in
  let path = Route.url Web_paths.reset_password_show () in
  let qs =
    Uri.encoded_of_query [ ("token", [ raw_token ]); ("email", [ email ]) ]
  in
  base ^ path ^ "?" ^ qs

let render_login_inertia (ctx : Context.t) ~session ~req ?retry_after_seconds ()
    =
  Http.Session.touch session;
  let intended_path = resolve_intended_opt ~session ~req () in
  let retry_opt = Option.map int32_count_of_int retry_after_seconds in
  Inertia.render ~config:ctx.inertia ~session ~req ~title:"Sign in" login_page
    {
      action_url = Route.url Web_paths.login_store ();
      register_url = Route.url Web_paths.register_show ();
      forgot_password_url = Route.url Web_paths.forgot_password_show ();
      intended_path;
      retry_after_seconds = retry_opt;
    }

let render_register_inertia (ctx : Context.t) ~session ~req () =
  Http.Session.touch session;
  Inertia.render ~config:ctx.inertia ~session ~req ~title:"Create account"
    register_page
    {
      action_url = Route.url Web_paths.register_store ();
      login_url = Route.url Web_paths.login_show ();
      min_password_bytes =
        int32_count_of_int Camavel.Auth.Password.min_password_bytes;
    }

let render_forgot_inertia (ctx : Context.t) ~session ~req () =
  Http.Session.touch session;
  Inertia.render ~config:ctx.inertia ~session ~req ~title:"Forgot password"
    forgot_password_page
    {
      action_url = Route.url Web_paths.forgot_password_store ();
      login_url = Route.url Web_paths.login_show ();
    }

let render_reset_inertia (ctx : Context.t) ~session ~req () =
  Http.Session.touch session;
  let initial_token =
    Option.value ~default:"" (Http.Request.query_param req "token")
  in
  let initial_email = Http.Request.query_param req "email" in
  Inertia.render ~config:ctx.inertia ~session ~req ~title:"Reset password"
    reset_password_page
    {
      action_url = Route.url Web_paths.reset_password_store ();
      login_url = Route.url Web_paths.login_show ();
      initial_token;
      initial_email;
    }

(* ---- Inertia / Browser Auth Controllers ---- *)

let register_show ctx () req =
  let session = Context.session_exn req in
  render_register_inertia ctx ~session ~req ()

let register_store (ctx : Context.t) () req =
  let session = Context.session_exn req in
  let fallback = Route.url Web_paths.register_show () in
  let input_res =
    if is_json_request req then
      match read_json_body req with
      | Error `Payload_too_large -> Error `Payload_too_large
      | Error (`Invalid_json msg) ->
          Error (`Validation (Fe.singleton "_root" ("Invalid JSON: " ^ msg)))
      | Ok json -> (
          match Requests.Auth_requests.decode_register_json json with
          | Ok i -> Ok i
          | Error errs -> Error (`Validation errs))
    else
      Ok (Requests.Auth_requests.decode_register_form (Context.form_fields req))
  in
  match input_res with
  | Error `Payload_too_large ->
      Http.Response.content_too_large ~max_bytes:max_auth_body_bytes ()
  | Error (`Validation errs) ->
      Inertia.redirect_with_errors ~session ~req ~fallback (Fe.to_assoc errs)
  | Ok input -> (
      let client_ip = Camavel.Auth.client_ip ctx.auth req in
      match
        Camavel.Auth.register ctx.auth ~session ~client_ip ~new_user_id
          ~email:input.email ~password:input.password
          ~password_confirmation:input.password_confirmation
      with
      | Error (`Rate_limited rl) ->
          Http.Session.put_flash_message session ~level:`Warning
            (Printf.sprintf
               "Too many registration attempts. Please try again in %d seconds."
               rl.retry_after_s);
          render_register_inertia ctx ~session ~req ()
          |> Camavel.Auth.Throttle.with_retry_after_headers rl
      | Error (`Validation errs) ->
          Inertia.redirect_with_errors ~session ~req ~fallback
            (Fe.to_assoc errs)
      | Ok _principal ->
          let dest =
            resolve_post_auth_destination
              ~default:(Route.url Web_paths.posts_index ())
              ~session ~req ()
          in
          Http.Session.put_flash_message session ~level:`Success
            "Account created.";
          Inertia.redirect ~req ~location:dest)

let login_show ctx () req =
  let session = Context.session_exn req in
  render_login_inertia ctx ~session ~req ()

let login_store (ctx : Context.t) () req =
  let session = Context.session_exn req in
  let fallback = Route.url Web_paths.login_show () in
  let input_res =
    if is_json_request req then
      match read_json_body req with
      | Error `Payload_too_large -> Error `Payload_too_large
      | Error (`Invalid_json msg) ->
          Error (`Validation (Fe.singleton "_root" ("Invalid JSON: " ^ msg)))
      | Ok json -> (
          match Requests.Auth_requests.decode_login_json json with
          | Ok i -> Ok i
          | Error errs -> Error (`Validation errs))
    else Ok (Requests.Auth_requests.decode_login_form (Context.form_fields req))
  in
  match input_res with
  | Error `Payload_too_large ->
      Http.Response.content_too_large ~max_bytes:max_auth_body_bytes ()
  | Error (`Validation errs) ->
      Inertia.redirect_with_errors ~session ~req ~fallback (Fe.to_assoc errs)
  | Ok input -> (
      let client_ip = Camavel.Auth.client_ip ctx.auth req in
      match
        Camavel.Auth.login ctx.auth ~session ~client_ip ~email:input.email
          ~password:input.password ~remember_me:input.remember_me
      with
      | Error (`Rate_limited rl) ->
          render_login_inertia ctx ~session ~req
            ~retry_after_seconds:rl.retry_after_s ()
          |> Camavel.Auth.Throttle.with_retry_after_headers rl
      | Error (`Validation errs) ->
          Inertia.redirect_with_errors ~session ~req ~fallback
            (Fe.to_assoc errs)
      | Error `Invalid_credentials ->
          Inertia.redirect_with_errors ~session ~req ~fallback
            [ ("email", [ invalid_credentials_message ]) ]
      | Ok _principal ->
          let dest =
            resolve_post_auth_destination
              ~default:(Route.url Web_paths.posts_index ())
              ~session ~req ?body_intended:input.intended ()
          in
          Inertia.redirect ~req ~location:dest)

let logout (ctx : Context.t) _principal () req =
  let session = Context.session_exn req in
  Camavel.Auth.logout ctx.auth ~session;
  Inertia.redirect_to ~req Web_paths.login_show ()

let forgot_password_show ctx () req =
  let session = Context.session_exn req in
  render_forgot_inertia ctx ~session ~req ()

let forgot_password_store (ctx : Context.t) () req =
  let session = Context.session_exn req in
  let fallback = Route.url Web_paths.forgot_password_show () in
  let input_res =
    if is_json_request req then
      match read_json_body req with
      | Error `Payload_too_large -> Error `Payload_too_large
      | Error (`Invalid_json msg) ->
          Error (`Validation (Fe.singleton "_root" ("Invalid JSON: " ^ msg)))
      | Ok json -> (
          match Requests.Auth_requests.decode_forgot_password_json json with
          | Ok i -> Ok i
          | Error errs -> Error (`Validation errs))
    else
      Ok
        (Requests.Auth_requests.decode_forgot_password_form
           (Context.form_fields req))
  in
  match input_res with
  | Error `Payload_too_large ->
      Http.Response.content_too_large ~max_bytes:max_auth_body_bytes ()
  | Error (`Validation errs) ->
      Inertia.redirect_with_errors ~session ~req ~fallback (Fe.to_assoc errs)
  | Ok input -> (
      let client_ip = Camavel.Auth.client_ip ctx.auth req in
      match
        Camavel.Auth.request_password_reset ctx.auth ~client_ip
          ~email:input.email
      with
      | Error (`Rate_limited rl) ->
          Http.Session.put_flash_message session ~level:`Warning
            (Printf.sprintf
               "Too many reset requests. Please try again in %d seconds."
               rl.retry_after_s);
          render_forgot_inertia ctx ~session ~req ()
          |> Camavel.Auth.Throttle.with_retry_after_headers rl
      | Error (`Validation errs) ->
          Inertia.redirect_with_errors ~session ~req ~fallback
            (Fe.to_assoc errs)
      | Ok issued_opt ->
          (match issued_opt with
          | None -> ()
          | Some issued ->
              let norm_email =
                match Camavel.Auth.Email_norm.normalize input.email with
                | Ok e -> e
                | Error _ -> String.lowercase_ascii (String.trim input.email)
              in
              let raw_token =
                Camavel.Auth.Reset_token.expose_for_url issued.raw_token
              in
              let reset_url =
                build_reset_url ~ctx ~email:norm_email ~raw_token
              in
              ctx.notify_password_reset ~email:norm_email ~reset_url);
          Http.Session.put_flash_message session ~level:`Success
            forgot_password_flash_message;
          Inertia.redirect_to ~req Web_paths.forgot_password_show ())

let reset_password_show ctx () req =
  let session = Context.session_exn req in
  render_reset_inertia ctx ~session ~req ()

let reset_password_store (ctx : Context.t) () req =
  let session = Context.session_exn req in
  let fallback = Route.url Web_paths.reset_password_show () in
  let input_res =
    if is_json_request req then
      match read_json_body req with
      | Error `Payload_too_large -> Error `Payload_too_large
      | Error (`Invalid_json msg) ->
          Error (`Validation (Fe.singleton "_root" ("Invalid JSON: " ^ msg)))
      | Ok json -> (
          match Requests.Auth_requests.decode_reset_password_json json with
          | Ok i -> Ok i
          | Error errs -> Error (`Validation errs))
    else
      Ok
        (Requests.Auth_requests.decode_reset_password_form
           (Context.form_fields req))
  in
  match input_res with
  | Error `Payload_too_large ->
      Http.Response.content_too_large ~max_bytes:max_auth_body_bytes ()
  | Error (`Validation errs) ->
      Inertia.redirect_with_errors ~session ~req ~fallback (Fe.to_assoc errs)
  | Ok input -> (
      let client_ip = Camavel.Auth.client_ip ctx.auth req in
      match
        Camavel.Auth.reset_password ctx.auth ~session ~client_ip
          ~raw_token:input.token ~password:input.password
          ~password_confirmation:input.password_confirmation
      with
      | Error (`Rate_limited rl) ->
          Http.Session.put_flash_message session ~level:`Warning
            (Printf.sprintf
               "Too many reset attempts. Please try again in %d seconds."
               rl.retry_after_s);
          render_reset_inertia ctx ~session ~req ()
          |> Camavel.Auth.Throttle.with_retry_after_headers rl
      | Error (`Validation errs) ->
          Inertia.redirect_with_errors ~session ~req ~fallback
            (Fe.to_assoc errs)
      | Error `Invalid_or_expired_token ->
          Inertia.redirect_with_errors ~session ~req ~fallback
            [ ("token", [ invalid_reset_token_message ]) ]
      | Ok () ->
          Http.Session.put_flash_message session ~level:`Success
            "Your password has been reset. Please sign in.";
          Inertia.redirect_to ~req Web_paths.login_show ())

(* ---- HTML + HTMX 2 Companion Auth Controllers ---- *)

let htmx_or_full_html req ~partial ~page =
  if Html.is_htmx req then partial () else page ()

let htmx_redirect_or_302 req dest =
  if Html.is_htmx req then
    Http.Response.empty Http.Status.ok |> Html.Hx.with_redirect dest
  else Http.Response.redirect ~status:Http.Status.found dest

let html_register_show _ctx () req =
  let session = Context.session_exn req in
  let vm : Views.Auth_html.register_vm =
    {
      csrf_token = Http.Csrf.token session;
      email_value = "";
      min_password_bytes = Camavel.Auth.Password.min_password_bytes;
      errors = pop_merged_errors session;
      retry_after_seconds = None;
    }
  in
  let body =
    htmx_or_full_html req
      ~partial:(fun () -> Views.Auth_html.render_register_partial vm)
      ~page:(fun () -> Views.Auth_html.render_register_page vm)
  in
  Http.Response.html Http.Status.ok body

let html_register_store (ctx : Context.t) () req =
  let session = Context.session_exn req in
  let input =
    Requests.Auth_requests.decode_register_form (Context.form_fields req)
  in
  let render_vm ?(errors = Fe.empty) ?retry_after_seconds () =
    let vm : Views.Auth_html.register_vm =
      {
        csrf_token = Http.Csrf.token session;
        email_value = input.email;
        min_password_bytes = Camavel.Auth.Password.min_password_bytes;
        errors;
        retry_after_seconds;
      }
    in
    htmx_or_full_html req
      ~partial:(fun () -> Views.Auth_html.render_register_partial vm)
      ~page:(fun () -> Views.Auth_html.render_register_page vm)
  in
  let client_ip = Camavel.Auth.client_ip ctx.auth req in
  match
    Camavel.Auth.register ctx.auth ~session ~client_ip ~new_user_id
      ~email:input.email ~password:input.password
      ~password_confirmation:input.password_confirmation
  with
  | Error (`Rate_limited rl) ->
      Http.Response.html Http.Status.too_many_requests
        (render_vm ~retry_after_seconds:rl.retry_after_s ())
      |> Camavel.Auth.Throttle.with_retry_after_headers rl
  | Error (`Validation errs) ->
      Http.Response.html Http.Status.unprocessable (render_vm ~errors:errs ())
  | Ok _principal ->
      let dest =
        resolve_post_auth_destination
          ~default:(Route.url Web_paths.html_posts_index ())
          ~session ~req ()
      in
      Http.Session.put_flash_message session ~level:`Success "Account created.";
      htmx_redirect_or_302 req dest

let html_login_show _ctx () req =
  let session = Context.session_exn req in
  let vm : Views.Auth_html.login_vm =
    {
      csrf_token = Http.Csrf.token session;
      email_value = "";
      remember_me = false;
      intended_path = resolve_intended_opt ~session ~req ();
      errors = pop_merged_errors session;
      flash_success = pop_flash_string session "success";
      retry_after_seconds = None;
    }
  in
  let body =
    htmx_or_full_html req
      ~partial:(fun () -> Views.Auth_html.render_login_partial vm)
      ~page:(fun () -> Views.Auth_html.render_login_page vm)
  in
  Http.Response.html Http.Status.ok body

let html_login_store (ctx : Context.t) () req =
  let session = Context.session_exn req in
  let input =
    Requests.Auth_requests.decode_login_form (Context.form_fields req)
  in
  let render_vm ?(errors = Fe.empty) ?retry_after_seconds () =
    let vm : Views.Auth_html.login_vm =
      {
        csrf_token = Http.Csrf.token session;
        email_value = input.email;
        remember_me = input.remember_me;
        intended_path =
          resolve_intended_opt ~session ~req ?body_intended:input.intended ();
        errors;
        flash_success = None;
        retry_after_seconds;
      }
    in
    htmx_or_full_html req
      ~partial:(fun () -> Views.Auth_html.render_login_partial vm)
      ~page:(fun () -> Views.Auth_html.render_login_page vm)
  in
  let client_ip = Camavel.Auth.client_ip ctx.auth req in
  match
    Camavel.Auth.login ctx.auth ~session ~client_ip ~email:input.email
      ~password:input.password ~remember_me:input.remember_me
  with
  | Error (`Rate_limited rl) ->
      Http.Response.html Http.Status.too_many_requests
        (render_vm ~retry_after_seconds:rl.retry_after_s ())
      |> Camavel.Auth.Throttle.with_retry_after_headers rl
  | Error (`Validation errs) ->
      Http.Response.html Http.Status.unprocessable (render_vm ~errors:errs ())
  | Error `Invalid_credentials ->
      Http.Response.html Http.Status.unprocessable
        (render_vm
           ~errors:(Fe.singleton "email" invalid_credentials_message)
           ())
  | Ok _principal ->
      let dest =
        resolve_post_auth_destination
          ~default:(Route.url Web_paths.html_posts_index ())
          ~session ~req ?body_intended:input.intended ()
      in
      htmx_redirect_or_302 req dest

let html_logout (ctx : Context.t) _principal () req =
  let session = Context.session_exn req in
  Camavel.Auth.logout ctx.auth ~session;
  htmx_redirect_or_302 req (Route.url Web_paths.html_login_show ())

let html_forgot_password_show _ctx () req =
  let session = Context.session_exn req in
  let vm : Views.Auth_html.forgot_password_vm =
    {
      csrf_token = Http.Csrf.token session;
      email_value = "";
      errors = pop_merged_errors session;
      flash_success = pop_flash_string session "success";
      retry_after_seconds = None;
    }
  in
  let body =
    htmx_or_full_html req
      ~partial:(fun () -> Views.Auth_html.render_forgot_password_partial vm)
      ~page:(fun () -> Views.Auth_html.render_forgot_password_page vm)
  in
  Http.Response.html Http.Status.ok body

let html_forgot_password_store (ctx : Context.t) () req =
  let session = Context.session_exn req in
  let input =
    Requests.Auth_requests.decode_forgot_password_form (Context.form_fields req)
  in
  let render_vm ?(errors = Fe.empty) ?flash_success ?retry_after_seconds () =
    let vm : Views.Auth_html.forgot_password_vm =
      {
        csrf_token = Http.Csrf.token session;
        email_value = input.email;
        errors;
        flash_success;
        retry_after_seconds;
      }
    in
    htmx_or_full_html req
      ~partial:(fun () -> Views.Auth_html.render_forgot_password_partial vm)
      ~page:(fun () -> Views.Auth_html.render_forgot_password_page vm)
  in
  let client_ip = Camavel.Auth.client_ip ctx.auth req in
  match
    Camavel.Auth.request_password_reset ctx.auth ~client_ip ~email:input.email
  with
  | Error (`Rate_limited rl) ->
      Http.Response.html Http.Status.too_many_requests
        (render_vm ~retry_after_seconds:rl.retry_after_s ())
      |> Camavel.Auth.Throttle.with_retry_after_headers rl
  | Error (`Validation errs) ->
      Http.Response.html Http.Status.unprocessable (render_vm ~errors:errs ())
  | Ok issued_opt ->
      (match issued_opt with
      | None -> ()
      | Some issued ->
          let norm_email =
            match Camavel.Auth.Email_norm.normalize input.email with
            | Ok e -> e
            | Error _ -> String.lowercase_ascii (String.trim input.email)
          in
          let raw_token =
            Camavel.Auth.Reset_token.expose_for_url issued.raw_token
          in
          let reset_url = build_reset_url ~ctx ~email:norm_email ~raw_token in
          ctx.notify_password_reset ~email:norm_email ~reset_url);
      if Html.is_htmx req then
        Http.Response.html Http.Status.ok
          (render_vm ~flash_success:forgot_password_flash_message ())
      else (
        Http.Session.put_flash_message session ~level:`Success
          forgot_password_flash_message;
        Http.Response.redirect ~status:Http.Status.found
          (Route.url Web_paths.html_forgot_password_show ()))

let html_reset_password_show _ctx () req =
  let session = Context.session_exn req in
  let vm : Views.Auth_html.reset_password_vm =
    {
      csrf_token = Http.Csrf.token session;
      token_value =
        Option.value ~default:"" (Http.Request.query_param req "token");
      email_hint = Http.Request.query_param req "email";
      min_password_bytes = Camavel.Auth.Password.min_password_bytes;
      errors = pop_merged_errors session;
      retry_after_seconds = None;
    }
  in
  let body =
    htmx_or_full_html req
      ~partial:(fun () -> Views.Auth_html.render_reset_password_partial vm)
      ~page:(fun () -> Views.Auth_html.render_reset_password_page vm)
  in
  Http.Response.html Http.Status.ok body

let html_reset_password_store (ctx : Context.t) () req =
  let session = Context.session_exn req in
  let input =
    Requests.Auth_requests.decode_reset_password_form (Context.form_fields req)
  in
  let render_vm ?(errors = Fe.empty) ?retry_after_seconds () =
    let vm : Views.Auth_html.reset_password_vm =
      {
        csrf_token = Http.Csrf.token session;
        token_value = input.token;
        email_hint = None;
        min_password_bytes = Camavel.Auth.Password.min_password_bytes;
        errors;
        retry_after_seconds;
      }
    in
    htmx_or_full_html req
      ~partial:(fun () -> Views.Auth_html.render_reset_password_partial vm)
      ~page:(fun () -> Views.Auth_html.render_reset_password_page vm)
  in
  let client_ip = Camavel.Auth.client_ip ctx.auth req in
  match
    Camavel.Auth.reset_password ctx.auth ~session ~client_ip
      ~raw_token:input.token ~password:input.password
      ~password_confirmation:input.password_confirmation
  with
  | Error (`Rate_limited rl) ->
      Http.Response.html Http.Status.too_many_requests
        (render_vm ~retry_after_seconds:rl.retry_after_s ())
      |> Camavel.Auth.Throttle.with_retry_after_headers rl
  | Error (`Validation errs) ->
      Http.Response.html Http.Status.unprocessable (render_vm ~errors:errs ())
  | Error `Invalid_or_expired_token ->
      Http.Response.html Http.Status.unprocessable
        (render_vm
           ~errors:(Fe.singleton "token" invalid_reset_token_message)
           ())
  | Ok () ->
      Http.Session.put_flash_message session ~level:`Success
        "Your password has been reset. Please sign in.";
      htmx_redirect_or_302 req (Route.url Web_paths.html_login_show ())
