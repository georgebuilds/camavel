(* MIT License. Deterministic Alcotest assertions over Camavel_http.Client.Fake. *)

module Fake = Camavel_http.Client.Fake

let contains_sub ~sub s =
  let sl = String.length sub in
  let hl = String.length s in
  if sl = 0 then true
  else if sl > hl then false
  else
    let rec loop i =
      if i + sl > hl then false
      else if String.sub s i sl = sub then true
      else loop (i + 1)
    in
    loop 0

let summarize_recorded reqs =
  match reqs with
  | [] -> "(none)"
  | _ ->
      reqs
      |> List.map (fun (r : Camavel_http.Client.recorded_request) ->
          Printf.sprintf "%s %s" (Camavel_http.Method.to_string r.meth) r.url)
      |> String.concat ", "

let matches ?meth ?url_prefix ?url_exact ?header ?body_contains
    (r : Camavel_http.Client.recorded_request) =
  let meth_ok = match meth with None -> true | Some m -> m = r.meth in
  let prefix_ok =
    match url_prefix with
    | None -> true
    | Some p -> String.starts_with ~prefix:p r.url
  in
  let exact_ok =
    match url_exact with None -> true | Some u -> String.equal u r.url
  in
  let header_ok =
    match header with
    | None -> true
    | Some (k, expected) -> (
        match Camavel_http.Headers.get r.headers k with
        | Some actual -> String.equal actual expected
        | None -> false)
  in
  let body_ok =
    match body_contains with
    | None -> true
    | Some sub -> contains_sub ~sub r.body
  in
  meth_ok && prefix_ok && exact_ok && header_ok && body_ok

let assert_nothing_sent handle =
  let reqs = Fake.recorded handle in
  if reqs <> [] then
    Alcotest.fail
      (Printf.sprintf "Expected 0 outbound HTTP requests, got %d (%s)"
         (List.length reqs) (summarize_recorded reqs))

let assert_sent_count expected handle =
  let reqs = Fake.recorded handle in
  Alcotest.(check int)
    (Printf.sprintf "outbound HTTP request count (recorded: %s)"
       (summarize_recorded reqs))
    expected (List.length reqs)

let assert_sent ?meth ?url_prefix ?url_exact ?header ?body_contains handle =
  let reqs = Fake.recorded handle in
  let matched =
    List.filter
      (matches ?meth ?url_prefix ?url_exact ?header ?body_contains)
      reqs
  in
  match List.rev matched with
  | latest :: _ -> latest
  | [] ->
      Alcotest.fail
        (Printf.sprintf "Expected matching outbound HTTP request (recorded: %s)"
           (summarize_recorded reqs))

let assert_not_sent ?meth ?url_prefix ?url_exact handle =
  let reqs = Fake.recorded handle in
  let matched = List.filter (matches ?meth ?url_prefix ?url_exact) reqs in
  if matched <> [] then
    Alcotest.fail
      (Printf.sprintf "Expected no matching outbound HTTP request, found: %s"
         (summarize_recorded matched))

let assert_header name expected (req : Camavel_http.Client.recorded_request) =
  match Camavel_http.Headers.get req.headers name with
  | None ->
      Alcotest.fail
        (Printf.sprintf "Expected header %S on %s %s, but it was absent" name
           (Camavel_http.Method.to_string req.meth)
           req.url)
  | Some actual ->
      Alcotest.(check string) (Printf.sprintf "header %s" name) expected actual

let assert_bearer_token secret (req : Camavel_http.Client.recorded_request) =
  match Camavel_http.Headers.get req.headers "Authorization" with
  | None ->
      Alcotest.fail
        (Printf.sprintf
           "Expected Authorization Bearer header on %s %s, but it was absent"
           (Camavel_http.Method.to_string req.meth)
           req.url)
  | Some actual ->
      let prefix = "Bearer " in
      if not (String.starts_with ~prefix actual) then
        Alcotest.fail
          "Authorization header did not start with \"Bearer \" prefix"
      else
        let candidate =
          String.sub actual (String.length prefix)
            (String.length actual - String.length prefix)
        in
        let ok =
          match Camavel_http.Secret.of_nonempty_token candidate with
          | Error `Empty -> false
          | Ok cand_secret -> Camavel_http.Secret.equal secret cand_secret
        in
        if not ok then
          Alcotest.fail
            "Authorization Bearer token did not match expected Secret.t \
             (<REDACTED>)"

let assert_json_body (req : Camavel_http.Client.recorded_request) =
  try Yojson.Safe.from_string req.body
  with exn ->
    Alcotest.fail
      (Printf.sprintf "Expected valid JSON request body on %s %s: %s"
         (Camavel_http.Method.to_string req.meth)
         req.url (Printexc.to_string exn))

let assert_form_field ~name ~expected
    (req : Camavel_http.Client.recorded_request) =
  let decoded = Uri.query_of_encoded req.body in
  match List.assoc_opt name decoded with
  | Some (actual :: _) ->
      Alcotest.(check string)
        (Printf.sprintf "form field %s" name)
        expected actual
  | _ ->
      Alcotest.fail
        (Printf.sprintf "Expected form field %S on %s %s, but it was absent"
           name
           (Camavel_http.Method.to_string req.meth)
           req.url)
