(* MIT License. Compile-time fail-closed billing entitlement scopes. *)

type 'env entitled = {
  requirement : Entitlement.requirement;
  entry : 'env Camavel_http.Router.entry;
}

let requires requirement entry = { requirement; entry }

let now_ptime clock =
  match Ptime.of_float_s (Eio.Time.now clock) with
  | Some t -> t
  | None -> Ptime.epoch

let with_no_store resp =
  Camavel_http.Response.with_header "Cache-Control" "no-store, private" resp

let default_load_principal req =
  Option.bind
    (Camavel_http.Session_store.Middleware.get_session req)
    Camavel_http.Session.principal

let default_unauthenticated_response _req =
  Camavel_http.Response.json Camavel_http.Status.unauthorized
    (`Assoc
       [
         ("error", `String "unauthenticated");
         ("message", `String "Authentication is required.");
       ])
  |> with_no_store

let default_unentitled_response _requirement _req =
  Camavel_http.Response.json Camavel_http.Status.forbidden
    (`Assoc
       [
         ("error", `String "entitlement_required");
         ("message", `String "An active billing subscription is required.");
       ])
  |> with_no_store

let redirect_to_upgrade ~path requirement req =
  if Camavel_http.Request.prefers_json req then
    default_unentitled_response requirement req
  else
    let target =
      Option.value ~default:"/settings/billing"
        (Camavel_http.Router.Web.sanitize_intended_target path)
    in
    Camavel_http.Response.redirect ~status:Camavel_http.Status.see_other target
    |> with_no_store

let entitlement_middleware ~pool ~clock ~load_principal ~owner_of_principal
    ~on_unauthenticated ~on_unentitled requirement next req =
  match load_principal req with
  | None -> on_unauthenticated req
  | Some principal ->
      let owner = owner_of_principal principal in
      let now = now_ptime clock in
      if Entitlement.check pool ~now ~owner requirement then next req
      else on_unentitled requirement req

let billing_scope_for_pool ?prefix ?(middleware = []) ~pool ~clock
    ?(load_principal = default_load_principal) ~owner_of_principal
    ?(on_unauthenticated = default_unauthenticated_response)
    ?(on_unentitled = default_unentitled_response) entitled_entries =
  let scoped_entries =
    List.map
      (fun guarded ->
        let check_mw =
          entitlement_middleware ~pool ~clock ~load_principal
            ~owner_of_principal ~on_unauthenticated ~on_unentitled
            guarded.requirement
        in
        Camavel_http.Router.scope
          ~middleware:(middleware @ [ check_mw ])
          [ guarded.entry ])
      entitled_entries
  in
  Camavel_http.Router.scope ?prefix scoped_entries

let billing_scope ?prefix ?middleware ~service ?load_principal
    ~owner_of_principal ?on_unauthenticated ?on_unentitled entitled_entries =
  billing_scope_for_pool ?prefix ?middleware ~pool:(Stripe.pool service)
    ~clock:(Stripe.clock service) ?load_principal ~owner_of_principal
    ?on_unauthenticated ?on_unentitled entitled_entries
