Negative compile-fail proofs for access-indexed GADT routes, Verified_principal.t, and secret contracts:

  $ unset CLICOLOR_FORCE OCAML_COLOR
  $ export OCAML_COLOR=never
  $ mv starter_shared_src shared
  $ mv starter_domain_src domain
  $ mv starter_policies_src policies
  $ cat > dune-project <<'EOF'
  > (lang dune 3.25)
  > (using melange 1.0)
  > EOF
  $ cat > domain/dune <<'EOF'
  > (library
  >  (name domain)
  >  (libraries camavel camavel_shared starter_shared ptime unix))
  > EOF
  $ cat > policies/dune <<'EOF'
  > (library
  >  (name starter_policies)
  >  (libraries camavel camavel_http camavel_shared starter_shared domain))
  > EOF
  $ cat > dune <<'EOF'
  > (executable
  >  (name bad_auth_on_public)
  >  (modules bad_auth_on_public)
  >  (libraries camavel_http starter_shared))
  > (executable
  >  (name bad_verified_on_auth)
  >  (modules bad_verified_on_auth)
  >  (libraries camavel_http starter_shared))
  > (executable
  >  (name bad_unverified_publish)
  >  (modules bad_unverified_publish)
  >  (libraries camavel camavel_http starter_policies domain))
  > (executable
  >  (name bad_forged_verified)
  >  (modules bad_forged_verified)
  >  (libraries camavel_http))
  > (executable
  >  (name bad_secret_contract)
  >  (modules bad_secret_contract)
  >  (libraries camavel camavel_shared))
  > (executable
  >  (name bad_db_url_contract)
  >  (modules bad_db_url_contract)
  >  (libraries camavel_db camavel_shared))
  > (executable
  >  (name bad_token_scope)
  >  (modules bad_token_scope)
  >  (libraries camavel_http camavel_sanctum starter_shared))
  > EOF

  $ printf '%s\n' 'let _entry = Camavel_http.Router.public Starter_shared.Web_paths.posts_edit (fun () _id _req -> Camavel_http.Response.empty Camavel_http.Status.ok)' > bad_auth_on_public.ml
  $ printf '%s\n' 'let _entry = Camavel_http.Router.authenticated Starter_shared.Web_paths.posts_publish (fun () _principal _id _req -> Camavel_http.Response.empty Camavel_http.Status.ok)' > bad_verified_on_auth.ml
  $ printf '%s\n' 'let _check (p : Camavel_http.Session.Principal.t) (team : Starter_shared.Ids.Team_slug.t) (post : Domain.Posts.post) = Starter_policies.Post_policy.publish ~verified:p ~active_team:team post' > bad_unverified_publish.ml
  $ printf '%s\n' 'let _forged (p : Camavel_http.Session.Principal.t) : Camavel_http.Session.Verified_principal.t = p' > bad_forged_verified.ml
  $ printf '%s\n' 'let (_ : Camavel.Secret.t Camavel_shared.Contract.t) = Camavel_shared.Contract.string' > bad_secret_contract.ml
  $ printf '%s\n' 'let (_ : Camavel_db.Database_url.t Camavel_shared.Contract.t) = Camavel_shared.Contract.string' > bad_db_url_contract.ml
  $ printf '%s\n' 'let _scope = Camavel_sanctum.Middleware.token_scope ~authenticate:(fun handler req -> handler req) [ Camavel_http.Router.authenticated Starter_shared.Api_paths.api_posts_index (fun () _principal () _req -> Camavel_http.Response.empty Camavel_http.Status.ok) ]' > bad_token_scope.ml

  $ dune build policies/starter_policies.cma && echo "policies_lib_ok"
  policies_lib_ok

1. Mounting an Auth.authenticated route (Starter_shared.Web_paths.posts_edit) on Router.public fails compilation:

  $ dune build bad_auth_on_public.exe > bad_auth_on_public.out 2>&1; echo "auth_on_public_rc=$?"; tr '\n' ' ' < bad_auth_on_public.out | sed 's/  */ /g' | grep -Eo "Type Camavel_shared\.Route\.Auth\.authenticated is not compatible with type Camavel_shared\.Route\.Auth\.public"
  auth_on_public_rc=1
  Type Camavel_shared.Route.Auth.authenticated is not compatible with type Camavel_shared.Route.Auth.public

2. Mounting an Auth.verified route (Starter_shared.Web_paths.posts_publish) on Router.authenticated fails compilation:

  $ dune build bad_verified_on_auth.exe > bad_verified_on_auth.out 2>&1; echo "verified_on_auth_rc=$?"; tr '\n' ' ' < bad_verified_on_auth.out | sed 's/  */ /g' | grep -Eo "Type Camavel_shared\.Route\.Auth\.verified is not compatible with type Camavel_shared\.Route\.Auth\.authenticated"
  verified_on_auth_rc=1
  Type Camavel_shared.Route.Auth.verified is not compatible with type Camavel_shared.Route.Auth.authenticated

3. Passing an unverified Session.Principal.t to Post_policy.publish or forging abstract Session.Verified_principal.t fails compilation:

  $ dune build bad_unverified_publish.exe > bad_unverified_publish.out 2>&1; echo "unverified_publish_rc=$?"; tr '\n' ' ' < bad_unverified_publish.out | sed 's/  */ /g' | grep -Eo "has type Camavel_http\.Session\.Principal\.t but an expression was expected of type Camavel_http\.Session\.Verified_principal\.t"
  unverified_publish_rc=1
  has type Camavel_http.Session.Principal.t but an expression was expected of type Camavel_http.Session.Verified_principal.t

  $ dune build bad_forged_verified.exe > bad_forged_verified.out 2>&1; echo "forged_verified_rc=$?"; tr '\n' ' ' < bad_forged_verified.out | sed 's/  */ /g' | grep -Eo "has type Camavel_http\.Session\.Principal\.t but an expression was expected of type Camavel_http\.Session\.Verified_principal\.t"
  forged_verified_rc=1
  has type Camavel_http.Session.Principal.t but an expression was expected of type Camavel_http.Session.Verified_principal.t

4. Placing Camavel.Secret.t or Camavel_db.Database_url.t in Camavel_shared.Contract.t fails compilation:

  $ dune build bad_secret_contract.exe > bad_secret_contract.out 2>&1; echo "secret_contract_rc=$?"; tr '\n' ' ' < bad_secret_contract.out | sed 's/  */ /g' | grep -Eo "Type string is not compatible with type Camavel(_http)?\.Secret\.t"
  secret_contract_rc=1
  Type string is not compatible with type Camavel_http.Secret.t

  $ dune build bad_db_url_contract.exe > bad_db_url_contract.out 2>&1; echo "db_url_contract_rc=$?"; tr '\n' ' ' < bad_db_url_contract.out | sed 's/  */ /g' | grep -Eo "Type string is not compatible with type Camavel_db\.Database_url\.t"
  db_url_contract_rc=1
  Type string is not compatible with type Camavel_db.Database_url.t

5. Entering a token scope without declaring an ability fails compilation:

  $ dune build bad_token_scope.exe > bad_token_scope.out 2>&1; echo "token_scope_rc=$?"; tr '\n' ' ' < bad_token_scope.out | sed 's/  */ /g' | grep -Eo "Camavel_sanctum\.Middleware\.guarded"
  token_scope_rc=1
  Camavel_sanctum.Middleware.guarded
