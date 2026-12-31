(* MIT License. SHA-256 keyed Redis/Valkey session store. *)

type t = {
  client : Redis_client.t;
  cookie_name : string;
  policy : Camavel_http.Session_store.ttl_policy;
  prefix : string;
  refresh_principal :
    (Camavel_shared.Ids.User_id.t -> Camavel_http.Session.Principal.t option)
    option;
}

let backend_name = "redis"

let create ?(cookie_name = "camavel_session")
    ?(policy = Camavel_http.Session_store.default_ttl_policy) ?prefix
    ?refresh_principal client =
  let base_prefix =
    match prefix with
    | Some p when String.length (String.trim p) > 0 -> String.trim p
    | _ -> (Redis_client.config client).key_prefix
  in
  { client; cookie_name; policy; prefix = base_prefix; refresh_principal }

let sess_key t token_hash = t.prefix ^ ":sess:" ^ token_hash
let user_sess_key t uid = t.prefix ^ ":user_sess:" ^ uid

let principal_to_yojson (p : Camavel_http.Session.Principal.t) : Yojson.Safe.t =
  `Assoc
    [
      ("userId", `String (Camavel_shared.Ids.User_id.to_string p.user_id));
      ("email", `String p.email);
      ( "emailVerifiedAt",
        match p.email_verified_at with Some s -> `String s | None -> `Null );
    ]

let principal_of_yojson (j : Yojson.Safe.t) :
    Camavel_http.Session.Principal.t option =
  match j with
  | `Assoc fields -> (
      match
        ( List.assoc_opt "userId" fields,
          List.assoc_opt "email" fields,
          List.assoc_opt "emailVerifiedAt" fields )
      with
      | Some (`String uid_s), Some (`String email), verified_opt -> (
          match Camavel_shared.Ids.User_id.of_string uid_s with
          | Error _ -> None
          | Ok user_id ->
              let email_verified_at =
                match verified_opt with Some (`String s) -> Some s | _ -> None
              in
              Some
                {
                  Camavel_http.Session.Principal.user_id;
                  email;
                  email_verified_at;
                })
      | _ -> None)
  | _ -> None

let effective_ttls (p : Camavel_http.Session_store.ttl_policy) remember_me =
  if remember_me then (p.remember_idle_ttl_s, p.remember_absolute_ttl_s)
  else (p.idle_ttl_s, p.absolute_ttl_s)

let load_or_create t ~clock ~cookie_value =
  let now_s = Eio.Time.now clock in
  match cookie_value with
  | None -> Camavel_http.Session_store.Driver.fresh_at ~now_s
  | Some raw when String.length raw = 0 ->
      Camavel_http.Session_store.Driver.fresh_at ~now_s
  | Some raw -> (
      let token_hash = Camavel_http.Session.sha256_token raw in
      let key = sess_key t token_hash in
      let drop_and_fresh () =
        ignore (Redis_client.unlink t.client [ key ]);
        Camavel_http.Session_store.Driver.fresh_at ~now_s
      in
      match Redis_client.get t.client key with
      | Error err ->
          raise
            (Camavel_http.Session_store.Unavailable
               (Redis_client.error_to_string err))
      | Ok None -> Camavel_http.Session_store.Driver.fresh_at ~now_s
      | Ok (Some raw_json) -> (
          match Yojson.Safe.from_string raw_json with
          | exception Yojson.Json_error _ -> drop_and_fresh ()
          | `Assoc fields -> (
              match
                ( List.assoc_opt "csrfSecret" fields,
                  List.assoc_opt "payload" fields,
                  List.assoc_opt "lastActiveS" fields,
                  List.assoc_opt "expiresAtS" fields )
              with
              | ( Some (`String csrf_secret),
                  Some payload_json,
                  Some (`Float last_active_s),
                  Some (`Float expires_at_s) ) -> (
                  let stored_principal =
                    match List.assoc_opt "principal" fields with
                    | Some (`Assoc _ as pj) -> principal_of_yojson pj
                    | _ -> None
                  in
                  let refreshed_principal_res =
                    match (stored_principal, t.refresh_principal) with
                    | None, _ -> Ok None
                    | Some p, None -> Ok (Some p)
                    | Some p, Some refresh -> (
                        match refresh p.user_id with
                        | Some fresh -> Ok (Some fresh)
                        | None -> Error `User_deleted)
                  in
                  match refreshed_principal_res with
                  | Error `User_deleted -> drop_and_fresh ()
                  | Ok principal -> (
                      match
                        Camavel_http.Session_store.Driver.rehydrate ~id:raw
                          ~csrf_secret ~principal
                          ~default_created_at_s:last_active_s payload_json
                      with
                      | Error _ -> drop_and_fresh ()
                      | Ok sess ->
                          let idle_ttl, abs_ttl =
                            effective_ttls t.policy
                              (Camavel_http.Session.remember_me sess)
                          in
                          let created =
                            Camavel_http.Session.created_at_s sess
                          in
                          if
                            now_s >= expires_at_s
                            || now_s -. last_active_s > float_of_int idle_ttl
                            || now_s -. created > float_of_int abs_ttl
                          then drop_and_fresh ()
                          else sess))
              | _ -> drop_and_fresh ())
          | _ -> drop_and_fresh ()))

let persist t ~clock sess =
  if not (Camavel_http.Session.needs_persist sess) then Ok ""
  else
    let now_s = Eio.Time.now clock in
    let retired = Camavel_http.Session.drain_retired_token_hashes sess in
    let current_raw = Camavel_http.Session.id sess in
    let current_hash = Camavel_http.Session.sha256_token current_raw in
    let retired_keys = List.map (sess_key t) retired in
    let del_res =
      if retired_keys = [] then Ok 0L
      else Redis_client.unlink t.client retired_keys
    in
    match del_res with
    | Error err -> Error (`Store_error (Redis_client.error_to_string err))
    | Ok _ -> (
        if Camavel_http.Session_store.Driver.should_omit_persist sess then (
          ignore (Redis_client.unlink t.client [ sess_key t current_hash ]);
          Ok "")
        else
          let rem_s =
            Camavel_http.Session_store.Driver.effective_remaining_ttl_s t.policy
              ~now_s sess
          in
          if rem_s <= 0 then (
            ignore (Redis_client.unlink t.client [ sess_key t current_hash ]);
            Ok "")
          else
            let idle_ttl, abs_ttl =
              effective_ttls t.policy (Camavel_http.Session.remember_me sess)
            in
            let created = Camavel_http.Session.created_at_s sess in
            let expires_at_s =
              min
                (created +. float_of_int abs_ttl)
                (now_s +. float_of_int idle_ttl)
            in
            let principal = Camavel_http.Session.principal sess in
            let envelope =
              `Assoc
                [
                  ("csrfSecret", `String (Camavel_http.Session.csrf_secret sess));
                  ( "principal",
                    match principal with
                    | Some p -> principal_to_yojson p
                    | None -> `Null );
                  ( "payload",
                    Camavel_http.Session_store.Driver.encode_payload_json sess
                  );
                  ("lastActiveS", `Float now_s);
                  ("expiresAtS", `Float expires_at_s);
                ]
            in
            let px_ms = Int64.mul (Int64.of_int rem_s) 1000L in
            match
              Redis_client.set t.client ~px_ms
                ~xx:(Camavel_http.Session.loaded_from_store sess && retired = [])
                (sess_key t current_hash)
                (Yojson.Safe.to_string envelope)
            with
            | Error err ->
                Error (`Store_error (Redis_client.error_to_string err))
            | Ok false -> Ok ""
            | Ok true ->
                (match principal with
                | None -> ()
                | Some p ->
                    let uid = Camavel_shared.Ids.User_id.to_string p.user_id in
                    let uset = user_sess_key t uid in
                    ignore
                      (Redis_client.command t.client
                         [ "SADD"; uset; current_hash ]);
                    if retired <> [] then
                      ignore
                        (Redis_client.command t.client
                           ("SREM" :: uset :: retired));
                    let set_ttl_ms =
                      Int64.mul
                        (Int64.of_int
                           (max t.policy.absolute_ttl_s
                              t.policy.remember_absolute_ttl_s))
                        1000L
                    in
                    ignore
                      (Redis_client.pexpire t.client uset ~px_ms:set_ttl_ms));
                Ok current_raw)

let to_store t =
  Camavel_http.Session_store.Driver.make ~backend_name
    ~cookie_name:t.cookie_name ~policy:t.policy
    ~load_or_create:(load_or_create t) ~persist:(persist t) ()

let revoke_user_sessions ?except_token_hash t ~user_id =
  let uid = Camavel_shared.Ids.User_id.to_string user_id in
  let uset = user_sess_key t uid in
  match Redis_client.command t.client [ "SMEMBERS"; uset ] with
  | Error _ as err -> err
  | Ok (Resp3.Array items | Resp3.Set items) -> (
      let hashes =
        List.filter_map
          (function
            | Resp3.Bulk_string h | Resp3.Simple_string h -> (
                match except_token_hash with
                | Some keep when String.equal keep h -> None
                | _ -> Some h)
            | _ -> None)
          items
      in
      if hashes = [] then Ok 0
      else
        let keys = List.map (sess_key t) hashes in
        match Redis_client.unlink t.client keys with
        | Error _ as err -> err
        | Ok deleted ->
            ignore (Redis_client.command t.client ("SREM" :: uset :: hashes));
            Ok (Int64.to_int deleted))
  | Ok Resp3.Null -> Ok 0
  | Ok _ ->
      Error
        (Redis_client.Protocol
           (Resp3.Protocol_error "Unexpected SMEMBERS reply"))

let on_password_reset t (_tx : Camavel_db.Tx.t) ~user_id =
  match revoke_user_sessions t ~user_id with
  | Ok _ -> ()
  | Error _ -> failwith "Redis session revocation failed during password reset"
