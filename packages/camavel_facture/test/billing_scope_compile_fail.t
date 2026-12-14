Negative compile-fail proofs for Camavel_facture.Middleware.billing_scope, Secret.t, and branded IDs:

  $ unset CLICOLOR_FORCE OCAML_COLOR
  $ export OCAML_COLOR=never
  $ cat > dune-project <<'EOF'
  > (lang dune 3.25)
  > EOF
  $ cat > dune <<'EOF'
  > (executable
  >  (name bad_billing_scope)
  >  (modules bad_billing_scope)
  >  (libraries camavel_http camavel_shared camavel_facture))
  > (executable
  >  (name bad_secret_string)
  >  (modules bad_secret_string)
  >  (libraries camavel_facture))
  > (executable
  >  (name bad_id_mix)
  >  (modules bad_id_mix)
  >  (libraries camavel_facture))
  > (executable
  >  (name bad_billable_org)
  >  (modules bad_billable_org)
  >  (libraries camavel_facture))
  > EOF

  $ cat > bad_billing_scope.ml <<'EOF'
  > let r =
  >   Camavel_shared.Route.make ~name:"pro" ~group:Camavel_shared.Route.Group.Web
  >     ~meth:Camavel_shared.Route.Method.GET
  >     ~access:Camavel_shared.Route.Auth.Authenticated
  >     Camavel_shared.Route.Path.(s "pro")
  > 
  > let _scope service =
  >   Camavel_facture.Middleware.billing_scope ~service
  >     ~owner_of_principal:Camavel_facture.Billable.of_principal
  >     [
  >       Camavel_http.Router.authenticated r (fun () _p () _req ->
  >           Camavel_http.Response.empty Camavel_http.Status.ok);
  >     ]
  > EOF

  $ cat > bad_secret_string.ml <<'EOF'
  > let _cfg =
  >   Camavel_facture.Stripe.Config.make ~secret_key:"sk_test_raw_string"
  >     ~webhook_secret:"whsec_raw_string" ()
  > EOF

  $ cat > bad_id_mix.ml <<'EOF'
  > let _mix (c : Camavel_facture.Ids.Customer_id.t) :
  >     Camavel_facture.Ids.Subscription_id.t =
  >   c
  > EOF

  $ cat > bad_billable_org.ml <<'EOF'
  > let _bad = Camavel_facture.Billable.Org { kind = "user"; id = "" }
  > EOF

1. Mounting a bare Router.entry inside Middleware.billing_scope fails at compile time:

  $ dune build ./bad_billing_scope.exe > bad_billing_scope.out 2>&1; echo "billing_scope_rc=$?"; tr '\n' ' ' < bad_billing_scope.out | sed 's/  */ /g' | grep -Eo "Camavel_facture\.Middleware\.entitled"
  billing_scope_rc=1
  Camavel_facture.Middleware.entitled

2. Passing raw strings instead of Camavel.Secret.t to Stripe.Config.make fails at compile time:

  $ dune build ./bad_secret_string.exe > bad_secret_string.out 2>&1; echo "secret_string_rc=$?"; tr '\n' ' ' < bad_secret_string.out | sed 's/  */ /g' | grep -Eo "has type string but an expression was expected of type Camavel(_http)?\.Secret\.t"
  secret_string_rc=1
  has type string but an expression was expected of type Camavel_http.Secret.t

3. Mixing Customer_id.t and Subscription_id.t fails at compile time:

  $ dune build ./bad_id_mix.exe > bad_id_mix.out 2>&1; echo "id_mix_rc=$?"; tr '\n' ' ' < bad_id_mix.out | sed 's/  */ /g' | grep -Eo "has type Camavel_facture\.Ids\.Customer_id\.t but an expression was expected of type Camavel_facture\.Ids\.Subscription_id\.t"
  id_mix_rc=1
  has type Camavel_facture.Ids.Customer_id.t but an expression was expected of type Camavel_facture.Ids.Subscription_id.t

4. Constructing private Billable.owner directly fails at compile time:

  $ dune build ./bad_billable_org.exe > bad_billable_org.out 2>&1; echo "billable_org_rc=$?"; tr '\n' ' ' < bad_billable_org.out | sed 's/  */ /g' | grep -Eo "Cannot create values of the private type Camavel_facture\.Billable\.owner"
  billable_org_rc=1
  Cannot create values of the private type Camavel_facture.Billable.owner
