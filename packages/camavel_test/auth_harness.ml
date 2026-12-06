let fast_password_cost : Camavel.Auth.Password.cost =
  {
    m_cost_kib = 1_024;
    t_cost = 1;
    parallelism = 1;
    hash_len = 32;
    salt_len = 16;
  }

let acting_as ~(store : Camavel_http.Session.Store.t) ~clock
    ?(remember_me = false) principal client =
  let session = store.load_or_create ~clock ~cookie_value:None in
  Camavel_http.Session.regenerate ~rotate_csrf:true session;
  Camavel_http.Session.set_remember_me session remember_me;
  Camavel_http.Session.set_principal session (Some principal);
  match store.persist ~clock session with
  | Error (`Cookie_too_large n) ->
      failwith
        (Printf.sprintf
           "Camavel_test.Auth_harness.acting_as: cookie too large (%d bytes)" n)
  | Error (`Store_error msg) ->
      failwith ("Camavel_test.Auth_harness.acting_as: store error: " ^ msg)
  | Ok cookie_val ->
      Test_client.set_cookie client ~name:store.cookie_name ~value:cookie_val;
      let xsrf = Camavel_http.Csrf.(token session |> token_to_string) in
      Test_client.set_cookie client ~name:Camavel_http.Csrf.xsrf_cookie_name
        ~value:xsrf;
      client

let extract_token_from_text text =
  let needle = "token=" in
  let tlen = String.length text in
  let nlen = String.length needle in
  let rec find i =
    if i + nlen > tlen then None
    else if String.sub text i nlen = needle then
      let start = i + nlen in
      let rec scan j =
        if j >= tlen then j
        else
          match text.[j] with
          | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '%' ->
              scan (j + 1)
          | _ -> j
      in
      let stop = scan start in
      if stop > start then
        Some (Uri.pct_decode (String.sub text start (stop - start)))
      else find (i + 1)
    else find (i + 1)
  in
  find 0

let extract_reset_token_from_mail (msg : Camavel.Mail.message) =
  match extract_token_from_text msg.text_body with
  | Some tok -> Ok tok
  | None -> (
      match Option.bind msg.html_body extract_token_from_text with
      | Some tok -> Ok tok
      | None ->
          Error
            "Password reset email body did not contain a token=... query \
             parameter")
