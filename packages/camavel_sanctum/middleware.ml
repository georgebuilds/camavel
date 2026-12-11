(* MIT License. Bearer authentication and the guarded token scope. *)

type 'env guarded = {
  requirement : Ability.requirement;
  entry : 'env Camavel_http.Router.entry;
}

let requires requirement entry = { requirement; entry }

let now clock =
  match Ptime.of_float_s (Eio.Time.now clock) with
  | Some now -> now
  | None -> Ptime.epoch

let with_no_store response =
  Camavel_http.Response.with_header "Cache-Control" "no-store, private" response

let invalid_token _req =
  Camavel_http.Response.json Camavel_http.Status.unauthorized
    (`Assoc
       [
         ("error", `String "invalid_token");
         ("message", `String "The access token is invalid, expired, or revoked.");
       ])
  |> Camavel_http.Response.with_header "WWW-Authenticate"
       "Bearer realm=\"camavel\", error=\"invalid_token\""
  |> with_no_store

let insufficient_scope _req requirement =
  let names = Ability.names requirement in
  Camavel_http.Response.json Camavel_http.Status.forbidden
    (`Assoc
       [
         ("error", `String "insufficient_scope");
         ("required", `List (List.map (fun name -> `String name) names));
       ])
  |> Camavel_http.Response.with_header "WWW-Authenticate"
       (Printf.sprintf "Bearer error=\"insufficient_scope\", scope=\"%s\""
          (String.concat " " names))
  |> with_no_store

let credential_of_token token (row : Store.token) principal =
  {
    Credential.token_id = row.id;
    lookup_id = Token.lookup_id token;
    principal;
    abilities = row.abilities;
    expires_at = row.expires_at;
  }

let resolve_credential ~prefix ~find_token ~principal_of_user_id ~now raw =
  match Token.parse ~prefix raw with
  | Error _ -> None
  | Ok token -> (
      match find_token (Token.lookup_id token) with
      | None -> None
      | Some (row : Store.token) ->
          let expired =
            Ptime.compare (now ()) row.expires_at >= 0
            || Option.is_some row.revoked_at
          in
          if expired || not (Eqaf.equal row.token_hash (Token.hash token)) then
            None
          else
            Option.map
              (credential_of_token token row)
              (principal_of_user_id row.user_id))

let authenticate_bearer ~prefix ~clock ~find_token ~principal_of_user_id
    ~with_attempt next req =
  match Bearer.of_request req with
  | Ok None -> next req
  | attempt -> (
      let resolve () =
        match attempt with
        | Ok (Some raw) ->
            resolve_credential ~prefix ~find_token ~principal_of_user_id
              ~now:(fun () -> now clock)
              raw
        | Ok None | Error _ -> None
      in
      match with_attempt req resolve with
      | Error response -> response
      | Ok credential -> next (Credential.attach req credential))

let authenticate ?(prefix = Token.default_prefix) ~pool ~clock
    ~principal_of_user_id () =
  authenticate_bearer ~prefix ~clock ~find_token:(Store.find_by_lookup_id pool)
    ~principal_of_user_id ~with_attempt:(fun req resolve ->
      match resolve () with
      | Some credential -> Ok credential
      | None -> Error (invalid_token req))

let authenticate_with_failure_limit ?(prefix = Token.default_prefix) ~pool
    ~app_key ~clock ~find_token ~principal_of_user_id () =
  let module Throttle = Camavel.Auth.Throttle in
  let throttled limit =
    Camavel_http.Response.json Camavel_http.Status.too_many_requests
      (`Assoc [ ("error", `String "rate_limited") ])
    |> Throttle.with_retry_after_headers limit
    |> with_no_store
  in
  let with_attempt req resolve =
    let subject = Camavel_http.Trusted_proxy.client_ip req in
    let rule = Rate.failure_rule in
    match
      Throttle.peek_many pool ~app_key ~now:(now clock) [ (rule, subject) ]
    with
    | Error (`Rate_limited limit) -> Error (throttled limit)
    | Ok () -> (
        match resolve () with
        | Some credential -> Ok credential
        | None -> (
            match
              Throttle.hit pool ~app_key ~now:(now clock) ~rule ~subject
            with
            | Ok _ -> Error (invalid_token req)
            | Error (`Rate_limited limit) -> Error (throttled limit)))
  in
  authenticate_bearer ~prefix ~clock ~find_token ~principal_of_user_id
    ~with_attempt

let bearer_request req =
  match Bearer.of_request req with
  | Ok None -> false
  | Ok (Some _) | Error _ -> true

let ability_middleware requirement next req =
  match Credential.get req with
  | None -> next req
  | Some credential ->
      if Ability.satisfies ~abilities:credential.abilities requirement then
        next req
      else insufficient_scope req requirement

let token_scope ?prefix ?(middleware = []) ~authenticate guarded_entries =
  let scoped_entries =
    List.map
      (fun guarded ->
        Camavel_http.Router.scope
          ~middleware:
            (authenticate
            :: (middleware @ [ ability_middleware guarded.requirement ]))
          [ guarded.entry ])
      guarded_entries
  in
  Camavel_http.Router.scope ?prefix scoped_entries
