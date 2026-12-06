Negative compile-fail checks:

1. Binding an authenticated route (Web_paths.posts_edit) with Http.Router.public must fail ocamlc:

  $ cat > dune-project <<'EOF'
  > (lang dune 3.25)
  > (using melange 1.0)
  > EOF

  $ cat > dune <<'EOF'
  > (executable
  >  (name bad_public_route)
  >  (modules bad_public_route)
  >  (libraries spike_app.app spike_app.shared))
  > EOF

  $ cat > bad_public_route.ml <<'EOF'
  > let _bad =
  >   App.Framework.Http.Router.public Shared.Web_paths.posts_edit
  >     (fun _env _post_id _req -> App.Framework.Http.Response.empty 200)
  > EOF

  $ dune build bad_public_route.exe 2>&1 | grep -E "Error:|Auth\.authenticated|Auth\.public"
  Error: The value Shared.Web_paths.posts_edit has type
           (Shared.Ids.Post_id.t, Shared.Route.Auth.authenticated)
           (Shared.Ids.Post_id.t, Shared.Route.Auth.public) Shared.Route.t
         Type Shared.Route.Auth.authenticated is not compatible with type
           Shared.Route.Auth.public

2. Placing App.Config.Secret.t inside a Shared.Contract.t must fail ocamlc:

  $ rm -f bad_public_route.ml
  $ cat > dune <<'EOF'
  > (executable
  >  (name bad_secret_contract)
  >  (modules bad_secret_contract)
  >  (libraries spike_app.app spike_app.shared))
  > EOF

  $ cat > bad_secret_contract.ml <<'EOF'
  > let bad_secret_codec : App.Config.Secret.t Shared.Contract.t =
  >   Shared.Contract.string
  > EOF

  $ dune build bad_secret_contract.exe 2>&1 | grep -E "Error:|Secret\.t"
  Error: The value Shared.Contract.string has type string Shared.Contract.t
           App.Config.Secret.t Shared.Contract.t
         Type string is not compatible with type App.Config.Secret.t

3. Importing Eio or App inside a Stdlib-only Melange shared library must fail dune build @melange:

  $ rm -f bad_secret_contract.ml
  $ cat > dune <<'EOF'
  > (library
  >  (name bad_shared)
  >  (modes :standard melange))
  > (melange.emit
  >  (target out)
  >  (alias melange)
  >  (modules)
  >  (libraries bad_shared)
  >  (module_systems esm))
  > EOF

  $ cat > bad_shared.ml <<'EOF'
  > let _ = Eio.Switch.run
  > EOF

  $ dune build @melange 2>&1 | grep -E "Error:|Unbound module Eio"
  Error: Unbound module Eio
