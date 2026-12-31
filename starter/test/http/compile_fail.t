Negative compile-fail proofs for typed links, contracts, auth routes, and Melange purity:

Set up isolated project workspace containing the real starter_shared sources:

  $ unset CLICOLOR_FORCE OCAML_COLOR
  $ export OCAML_COLOR=never
  $ mv starter_shared_src shared
  $ cat > dune-project <<'EOF'
  > (lang dune 3.25)
  > (using melange 1.0)
  > EOF

1. Stale link parameter mismatch fails both native ocamlc and Melange melc:

  $ cat > dune <<'EOF'
  > (library
  >  (name bad_link)
  >  (modes :standard melange)
  >  (modules bad_link)
  >  (libraries camavel.shared starter_shared))
  > (melange.emit
  >  (target bad_link_out)
  >  (alias melange)
  >  (modules)
  >  (libraries bad_link)
  >  (module_systems esm))
  > EOF

  $ cat > bad_link.ml <<'EOF'
  > let _ = Camavel_shared.Route.url Starter_shared.Web_paths.posts_edit ()
  > EOF

  $ dune build bad_link.cma > native_link.out 2>&1; echo "native_rc=$?"; tr '\n' ' ' < native_link.out | sed 's/  */ /g' | grep -Eo "Error: The constructor \(\) has type unit but an expression was expected of type [A-Za-z0-9_]+\.Ids\.Post_id\.t"
  native_rc=1
  Error: The constructor () has type unit but an expression was expected of type Starter_shared.Ids.Post_id.t

  $ dune build @melange > melange_link.out 2>&1; echo "melange_rc=$?"; tr '\n' ' ' < melange_link.out | sed 's/  */ /g' | grep -Eo "Error: The constructor \(\) has type unit but an expression was expected of type [A-Za-z0-9_]+\.Ids\.Post_id\.t"
  melange_rc=1
  Error: The constructor () has type unit but an expression was expected of type Starter_shared.Ids.Post_id.t

2. Bare int prop mismatch and Camavel.Secret.t contract serialization fail ocamlc:

  $ rm -f bad_link.ml
  $ cat > dune <<'EOF'
  > (executable
  >  (name bad_bare_int)
  >  (modules bad_bare_int)
  >  (libraries camavel.shared starter_shared))
  > (executable
  >  (name bad_secret_contract)
  >  (modules bad_secret_contract)
  >  (libraries camavel camavel_shared))
  > EOF

  $ cat > bad_bare_int.ml <<'EOF'
  > let _props : Starter_shared.Posts_contract.posts_index_props =
  >   {
  >     posts = [];
  >     total_count = 42;
  >     create_url = "/posts/create";
  >     html_companion_url = "/html/posts";
  >   }
  > EOF

  $ cat > bad_secret_contract.ml <<'EOF'
  > let (_ : Camavel.Secret.t Camavel_shared.Contract.t) =
  >   Camavel_shared.Contract.string
  > EOF

  $ dune build bad_bare_int.exe > bare_int.out 2>&1; echo "bare_int_rc=$?"; grep -E "Error:|Int32_count\.t" bare_int.out
  bare_int_rc=1
  Error: The constant 42 has type int but an expression was expected of type
           Camavel_shared.Ids.Int32_count.t

  $ dune build bad_secret_contract.exe > secret.out 2>&1; echo "secret_rc=$?"; grep -E "Error:|Secret\.t" secret.out | sed 's/Camavel_http\.Secret/Camavel.Secret/'
  secret_rc=1
  Error: The value Camavel_shared.Contract.string has type
           Camavel.Secret.t Camavel_shared.Contract.t
         Type string is not compatible with type Camavel.Secret.t

3. Auth level downgrade rejection (authenticated -> public, verified -> authenticated):

  $ rm -f bad_bare_int.ml bad_secret_contract.ml
  $ cat > dune <<'EOF'
  > (executable
  >  (name bad_auth_public)
  >  (modules bad_auth_public)
  >  (libraries camavel_http starter_shared))
  > (executable
  >  (name bad_verified_auth)
  >  (modules bad_verified_auth)
  >  (libraries camavel_http starter_shared))
  > EOF

  $ cat > bad_auth_public.ml <<'EOF'
  > let _ =
  >   Camavel_http.Router.public Starter_shared.Web_paths.posts_edit
  >     (fun _env _post_id _req -> Camavel_http.Response.empty 200)
  > EOF

  $ cat > bad_verified_auth.ml <<'EOF'
  > let _ =
  >   Camavel_http.Router.authenticated Starter_shared.Web_paths.posts_publish
  >     (fun _env _principal _post_id _req -> Camavel_http.Response.empty 200)
  > EOF

  $ dune build bad_auth_public.exe > auth_pub.out 2>&1; echo "auth_pub_rc=$?"; tr '\n' ' ' < auth_pub.out | sed 's/  */ /g' | grep -Eo "Type Camavel_shared\.Route\.Auth\.authenticated is not compatible with type Camavel_shared\.Route\.Auth\.public"
  auth_pub_rc=1
  Type Camavel_shared.Route.Auth.authenticated is not compatible with type Camavel_shared.Route.Auth.public

  $ dune build bad_verified_auth.exe > ver_auth.out 2>&1; echo "ver_auth_rc=$?"; tr '\n' ' ' < ver_auth.out | sed 's/  */ /g' | grep -Eo "Type Camavel_shared\.Route\.Auth\.verified is not compatible with type Camavel_shared\.Route\.Auth\.authenticated"
  ver_auth_rc=1
  Type Camavel_shared.Route.Auth.verified is not compatible with type Camavel_shared.Route.Auth.authenticated

4. Importing Eio inside a Melange shared library fails dune build @melange:

  $ rm -f bad_auth_public.ml bad_verified_auth.ml
  $ cat > dune <<'EOF'
  > (library
  >  (name bad_eio_shared)
  >  (modes :standard melange)
  >  (modules bad_eio_shared))
  > (melange.emit
  >  (target bad_eio_out)
  >  (alias melange)
  >  (modules)
  >  (libraries bad_eio_shared)
  >  (module_systems esm))
  > EOF

  $ cat > bad_eio_shared.ml <<'EOF'
  > let _ = Eio.Switch.run
  > EOF

  $ dune build @melange > eio_mel.out 2>&1; echo "eio_mel_rc=$?"; grep -E "Error:|Unbound module Eio" eio_mel.out
  eio_mel_rc=1
  Error: Unbound module Eio

5. Camavel.Storage.Key.t cannot be wrapped in Contract.t or imported in starter/shared/:

  $ rm -f bad_eio_shared.ml
  $ cat > dune <<'EOF'
  > (executable
  >  (name bad_storage_key_contract)
  >  (modules bad_storage_key_contract)
  >  (libraries camavel camavel_shared))
  > (library
  >  (name bad_storage_key_shared)
  >  (modes :standard melange)
  >  (modules bad_storage_key_shared))
  > (melange.emit
  >  (target bad_storage_key_out)
  >  (alias melange)
  >  (modules)
  >  (libraries bad_storage_key_shared)
  >  (module_systems esm))
  > EOF

  $ cat > bad_storage_key_contract.ml <<'EOF'
  > let (_ : Camavel.Storage.Key.t Camavel_shared.Contract.t) =
  >   Camavel_shared.Contract.string
  > EOF

  $ cat > bad_storage_key_shared.ml <<'EOF'
  > let (_ : Camavel.Storage.Key.t option) = None
  > EOF

  $ dune build bad_storage_key_contract.exe > sk_contract.out 2>&1; echo "sk_contract_rc=$?"; grep -E "Error:|Storage\.Key\.t" sk_contract.out
  sk_contract_rc=1
  Error: The value Camavel_shared.Contract.string has type
           Camavel.Storage.Key.t Camavel_shared.Contract.t
         Type string is not compatible with type Camavel.Storage.Key.t

  $ dune build @melange > sk_melange.out 2>&1; echo "sk_melange_rc=$?"; grep -E "Error:|Unbound module Camavel" sk_melange.out
  sk_melange_rc=1
  Error: Unbound module Camavel
