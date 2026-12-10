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

let authenticate ?(prefix = Token.default_prefix) ~pool ~clock
    ~principal_of_user_id () next req =
  match Bearer.of_request req with
  | Ok None -> next req
  | Error _ -> invalid_token req
  | Ok (Some raw) -> (
      match Token.parse ~prefix raw with
      | Error _ -> invalid_token req
      | Ok token -> (
          match Store.find_by_lookup_id pool (Token.lookup_id token) with
          | None -> invalid_token req
          | Some row -> (
              let expired =
                Ptime.compare (now clock) row.expires_at >= 0
                || Option.is_some row.revoked_at
              in
              if expired || not (Eqaf.equal row.token_hash (Token.hash token))
              then invalid_token req
              else
                match principal_of_user_id row.user_id with
                | None -> invalid_token req
                | Some principal ->
                    next
                      (Credential.attach req
                         (credential_of_token token row principal)))))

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
