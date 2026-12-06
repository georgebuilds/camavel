(* MIT License. Pure zero-PPX Camavel_html + HTMX 2 views for /html/* auth flows. *)

module H = Camavel_html
module Hx = Camavel_html.Hx
module Fe = Camavel_http.Field_errors
module Web_paths = Starter_shared.Web_paths

type login_vm = {
  csrf_token : Camavel_http.Csrf.token;
  email_value : string;
  remember_me : bool;
  intended_path : string option;
  errors : Fe.t;
  flash_success : string option;
  retry_after_seconds : int option;
}

type register_vm = {
  csrf_token : Camavel_http.Csrf.token;
  email_value : string;
  min_password_bytes : int;
  errors : Fe.t;
  retry_after_seconds : int option;
}

type forgot_password_vm = {
  csrf_token : Camavel_http.Csrf.token;
  email_value : string;
  errors : Fe.t;
  flash_success : string option;
  retry_after_seconds : int option;
}

type reset_password_vm = {
  csrf_token : Camavel_http.Csrf.token;
  token_value : string;
  email_hint : string option;
  min_password_bytes : int;
  errors : Fe.t;
  retry_after_seconds : int option;
}

let htmx_swap_helper_script =
  H.script []
    [
      H.raw_trusted
        "document.addEventListener('htmx:beforeSwap',function(e){var \
         s=e.detail.xhr.status;if(s===422||s===429||s===409){e.detail.shouldSwap=true;e.detail.isError=false;}});";
    ]

let shell ~title body =
  H.Layout.document_shell
    {
      lang = "en";
      title;
      stylesheets = [ "/assets/app.css" ];
      scripts_defer = [ "/assets/htmx.min.js" ];
      brand_title = "Camavel";
      brand_href = H.href_route Web_paths.html_login_show ();
      badge = Some "HTMX Companion";
      principal_email = None;
      nav_links =
        [
          {
            label = "Sign in";
            href_attr = H.href_route Web_paths.html_login_show ();
            active = String.equal title "Sign in";
          };
          {
            label = "Register";
            href_attr = H.href_route Web_paths.html_register_show ();
            active = String.equal title "Create account";
          };
        ];
      flash_success = None;
      flash_error = None;
    }
    (body @ [ htmx_swap_helper_script ])

let password_input ~id ~name ~label ~autocomplete ~messages () =
  let has_err = messages <> [] in
  let err_id = id ^ "-error" in
  H.div
    [ H.class_ "cm-field" ]
    [
      H.label [ H.for_ id; H.class_ "cm-label" ] [ H.txt label ];
      H.input
        ([
           H.id id;
           H.name name;
           H.type_ "password";
           H.attr "autocomplete" autocomplete;
           H.required true;
           H.class_ (if has_err then "cm-input is-invalid" else "cm-input");
         ]
        @
        if has_err then [ H.aria "invalid" "true"; H.aria "describedby" err_id ]
        else []);
      H.Forms.field_error ~field_id:id messages;
    ]

let retry_banner = function
  | None -> H.empty
  | Some secs ->
      H.div
        [
          H.role "alert";
          H.class_ "cm-alert-warn";
          H.data "testid" "htmx-retry-after";
        ]
        [
          H.txt
            (Printf.sprintf
               "Too many attempts. Please wait %d seconds before trying again."
               secs);
        ]

let flash_banner = function
  | None -> H.empty
  | Some msg ->
      H.div
        [
          H.role "status";
          H.class_ "cm-flash cm-flash-success";
          H.data "testid" "htmx-flash-success";
        ]
        [ H.txt msg ]

let panel_state ~errors ~retry_after =
  if Option.is_some retry_after then "throttled"
  else if not (Fe.is_empty errors) then "invalid"
  else "clean"

let login_panel_node (vm : login_vm) =
  let errs_assoc = Fe.to_assoc vm.errors in
  H.section
    [
      H.id "auth-form-panel";
      H.class_ "cm-card cm-auth-card";
      H.data "state"
        (panel_state ~errors:vm.errors ~retry_after:vm.retry_after_seconds);
    ]
    [
      H.h1 [] [ H.txt "Sign in" ];
      flash_banner vm.flash_success;
      retry_banner vm.retry_after_seconds;
      H.Forms.error_summary errs_assoc;
      H.form_route ~csrf:vm.csrf_token
        ~attrs:
          [
            Hx.post Web_paths.html_login_store ();
            Hx.target "#auth-form-panel";
            Hx.swap `Outer_html;
            Hx.csrf_header vm.csrf_token;
            H.novalidate true;
            H.data "testid" "htmx-login-form";
          ]
        Web_paths.html_login_store ()
        [
          H.of_option
            (fun path ->
              H.input [ H.type_ "hidden"; H.name "intended"; H.value path ])
            vm.intended_path;
          H.Forms.text_input ~id:"login-email" ~name:"email" ~label:"Email"
            ~value:vm.email_value ~placeholder:"ada@example.com" ~required:true
            ~messages:(Fe.for_field "email" vm.errors)
            ();
          password_input ~id:"login-password" ~name:"password" ~label:"Password"
            ~autocomplete:"current-password"
            ~messages:(Fe.for_field "password" vm.errors)
            ();
          H.label
            [ H.class_ "cm-check-row" ]
            [
              H.input
                [
                  H.type_ "checkbox";
                  H.name "remember_me";
                  H.value "true";
                  H.checked vm.remember_me;
                ];
              H.span [] [ H.txt "Keep me signed in for 30 days" ];
            ];
          H.div
            [ H.class_ "cm-actions" ]
            [
              H.button
                [
                  H.type_ "submit";
                  H.class_ "cm-btn cm-btn-primary";
                  H.data "testid" "htmx-login-submit";
                ]
                [ H.txt "Sign in" ];
              H.a_route
                ~attrs:[ H.class_ "cm-btn cm-btn-secondary" ]
                Web_paths.html_forgot_password_show ()
                [ H.txt "Forgot password?" ];
              H.a_route
                ~attrs:[ H.class_ "cm-btn cm-btn-secondary" ]
                Web_paths.html_register_show ()
                [ H.txt "Create account" ];
            ];
        ];
    ]

let render_login_partial vm = H.to_string (login_panel_node vm)
let render_login_page vm = shell ~title:"Sign in" [ login_panel_node vm ]

let register_panel_node (vm : register_vm) =
  let errs_assoc = Fe.to_assoc vm.errors in
  H.section
    [
      H.id "auth-form-panel";
      H.class_ "cm-card cm-auth-card";
      H.data "state"
        (panel_state ~errors:vm.errors ~retry_after:vm.retry_after_seconds);
    ]
    [
      H.h1 [] [ H.txt "Create account" ];
      retry_banner vm.retry_after_seconds;
      H.Forms.error_summary errs_assoc;
      H.p
        [ H.class_ "cm-post-meta" ]
        [
          H.txt
            (Printf.sprintf "Passwords must be at least %d bytes long."
               vm.min_password_bytes);
        ];
      H.form_route ~csrf:vm.csrf_token
        ~attrs:
          [
            Hx.post Web_paths.html_register_store ();
            Hx.target "#auth-form-panel";
            Hx.swap `Outer_html;
            Hx.csrf_header vm.csrf_token;
            H.novalidate true;
            H.data "testid" "htmx-register-form";
          ]
        Web_paths.html_register_store ()
        [
          H.Forms.text_input ~id:"register-email" ~name:"email" ~label:"Email"
            ~value:vm.email_value ~placeholder:"ada@example.com" ~required:true
            ~messages:(Fe.for_field "email" vm.errors)
            ();
          password_input ~id:"register-password" ~name:"password"
            ~label:"Password" ~autocomplete:"new-password"
            ~messages:(Fe.for_field "password" vm.errors)
            ();
          password_input ~id:"register-password-confirm"
            ~name:"password_confirmation" ~label:"Confirm password"
            ~autocomplete:"new-password"
            ~messages:(Fe.for_field "password_confirmation" vm.errors)
            ();
          H.div
            [ H.class_ "cm-actions" ]
            [
              H.button
                [
                  H.type_ "submit";
                  H.class_ "cm-btn cm-btn-primary";
                  H.data "testid" "htmx-register-submit";
                ]
                [ H.txt "Create account" ];
              H.a_route
                ~attrs:[ H.class_ "cm-btn cm-btn-secondary" ]
                Web_paths.html_login_show ()
                [ H.txt "Back to sign in" ];
            ];
        ];
    ]

let render_register_partial vm = H.to_string (register_panel_node vm)

let render_register_page vm =
  shell ~title:"Create account" [ register_panel_node vm ]

let forgot_password_panel_node (vm : forgot_password_vm) =
  let errs_assoc = Fe.to_assoc vm.errors in
  H.section
    [
      H.id "auth-form-panel";
      H.class_ "cm-card cm-auth-card";
      H.data "state"
        (panel_state ~errors:vm.errors ~retry_after:vm.retry_after_seconds);
    ]
    [
      H.h1 [] [ H.txt "Forgot password" ];
      flash_banner vm.flash_success;
      retry_banner vm.retry_after_seconds;
      H.Forms.error_summary errs_assoc;
      H.form_route ~csrf:vm.csrf_token
        ~attrs:
          [
            Hx.post Web_paths.html_forgot_password_store ();
            Hx.target "#auth-form-panel";
            Hx.swap `Outer_html;
            Hx.csrf_header vm.csrf_token;
            H.novalidate true;
            H.data "testid" "htmx-forgot-form";
          ]
        Web_paths.html_forgot_password_store ()
        [
          H.Forms.text_input ~id:"forgot-email" ~name:"email" ~label:"Email"
            ~value:vm.email_value ~placeholder:"ada@example.com" ~required:true
            ~messages:(Fe.for_field "email" vm.errors)
            ();
          H.div
            [ H.class_ "cm-actions" ]
            [
              H.button
                [
                  H.type_ "submit";
                  H.class_ "cm-btn cm-btn-primary";
                  H.data "testid" "htmx-forgot-submit";
                ]
                [ H.txt "Send reset link" ];
              H.a_route
                ~attrs:[ H.class_ "cm-btn cm-btn-secondary" ]
                Web_paths.html_login_show ()
                [ H.txt "Back to sign in" ];
            ];
        ];
    ]

let render_forgot_password_partial vm =
  H.to_string (forgot_password_panel_node vm)

let render_forgot_password_page vm =
  shell ~title:"Forgot password" [ forgot_password_panel_node vm ]

let reset_password_panel_node (vm : reset_password_vm) =
  let errs_assoc = Fe.to_assoc vm.errors in
  H.section
    [
      H.id "auth-form-panel";
      H.class_ "cm-card cm-auth-card";
      H.data "state"
        (panel_state ~errors:vm.errors ~retry_after:vm.retry_after_seconds);
    ]
    [
      H.h1 [] [ H.txt "Reset password" ];
      retry_banner vm.retry_after_seconds;
      H.Forms.error_summary errs_assoc;
      H.of_option
        (fun em ->
          H.p
            [ H.class_ "cm-post-meta" ]
            [ H.txt ("Resetting password for " ^ em) ])
        vm.email_hint;
      H.p
        [ H.class_ "cm-post-meta" ]
        [
          H.txt
            (Printf.sprintf "New password must be at least %d bytes long."
               vm.min_password_bytes);
        ];
      H.form_route ~csrf:vm.csrf_token
        ~attrs:
          [
            Hx.post Web_paths.html_reset_password_store ();
            Hx.target "#auth-form-panel";
            Hx.swap `Outer_html;
            Hx.csrf_header vm.csrf_token;
            H.novalidate true;
            H.data "testid" "htmx-reset-form";
          ]
        Web_paths.html_reset_password_store ()
        [
          H.Forms.text_input ~id:"reset-token" ~name:"token"
            ~label:"Reset token" ~value:vm.token_value ~required:true
            ~messages:(Fe.for_field "token" vm.errors)
            ();
          password_input ~id:"reset-password" ~name:"password"
            ~label:"New password" ~autocomplete:"new-password"
            ~messages:(Fe.for_field "password" vm.errors)
            ();
          password_input ~id:"reset-password-confirm"
            ~name:"password_confirmation" ~label:"Confirm new password"
            ~autocomplete:"new-password"
            ~messages:(Fe.for_field "password_confirmation" vm.errors)
            ();
          H.div
            [ H.class_ "cm-actions" ]
            [
              H.button
                [
                  H.type_ "submit";
                  H.class_ "cm-btn cm-btn-primary";
                  H.data "testid" "htmx-reset-submit";
                ]
                [ H.txt "Reset password" ];
              H.a_route
                ~attrs:[ H.class_ "cm-btn cm-btn-secondary" ]
                Web_paths.html_login_show ()
                [ H.txt "Back to sign in" ];
            ];
        ];
    ]

let render_reset_password_partial vm =
  H.to_string (reset_password_panel_node vm)

let render_reset_password_page vm =
  shell ~title:"Reset password" [ reset_password_panel_node vm ]
