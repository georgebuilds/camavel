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

let refusal_key : (unit -> unit) Camavel_http.Request.Attr.key =
  Camavel_http.Request.Attr.create_key ~name:"camavel.sanctum.refusal" ()

(* Bookkeeping must not change the answer to the request, so a failed write is
   ignored. *)
let record pool (row : Store.token) at kind =
  let window_s = 60 in
  let recent =
    Option.fold ~none:false
      ~some:(fun last ->
        Ptime.Span.to_float_s (Ptime.diff at last) <= float_of_int window_s)
      row.last_used_at
  in
  if kind <> Store.First_used || not recent then
    try
      ignore
        (Camavel_db.Tx.transaction pool (fun tx ->
             let log =
               kind <> Store.First_used
               || Store.touch_last_used tx ~now:at ~window_s ~id:row.id ()
                  && Option.is_none row.last_used_at
             in
             if log then
               ignore
                 (Store.insert_event tx ~token_id:row.id ~user_id:row.user_id
                    ~lookup_id:row.lookup_id ~event:kind ~actor:"bearer"
                    ~occurred_at:at ());
             Ok ())
          : (unit, _) result)
    with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | _ -> ()

let resolve_credential ~pool ~prefix ~find_token ~principal_of_user_id ~now raw
    =
  match Token.parse ~prefix raw with
  | Error _ -> None
  | Ok token -> (
      match find_token (Token.lookup_id token) with
      | None -> None
      | Some (row : Store.token) ->
          let at = now () in
          let refuse kind =
            record pool row at kind;
            None
          in
          if not (Eqaf.equal row.token_hash (Token.hash token)) then
            refuse Store.Refused_wrong_secret
          else if Option.is_some row.revoked_at then
            refuse Store.Refused_revoked
          else if Ptime.compare at row.expires_at >= 0 then
            refuse Store.Refused_expired
          else
            Option.map
              (fun principal ->
                record pool row at Store.First_used;
                ( credential_of_token token row principal,
                  fun () -> record pool row at Store.Refused_ability ))
              (principal_of_user_id row.user_id))

let authenticate_bearer ~pool ~prefix ~clock ~find_token ~principal_of_user_id
    ~with_attempt next req =
  match Bearer.of_request req with
  | Ok None -> next req
  | attempt -> (
      let resolve () =
        match attempt with
        | Ok (Some raw) ->
            resolve_credential ~pool ~prefix ~find_token ~principal_of_user_id
              ~now:(fun () -> now clock)
              raw
        | Ok None | Error _ -> None
      in
      match with_attempt req resolve with
      | Error response -> response
      | Ok (credential, refuse) ->
          next
            (Credential.attach req credential
            |> Camavel_http.Request.with_attr refusal_key refuse))

let authenticate ?(prefix = Token.default_prefix) ~pool ~clock
    ~principal_of_user_id () =
  authenticate_bearer ~pool ~prefix ~clock
    ~find_token:(Store.find_by_lookup_id pool) ~principal_of_user_id
    ~with_attempt:(fun req resolve ->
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
    let subject = Camavel_http.Trusted_proxy.(throttle_key (client_ip req)) in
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
  authenticate_bearer ~pool ~prefix ~clock ~find_token ~principal_of_user_id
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
      else (
        Option.iter
          (fun refuse -> refuse ())
          (Camavel_http.Request.attr refusal_key req);
        insufficient_scope req requirement)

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
