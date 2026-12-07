Verify that Camavel.Secret.t cannot be serialized through Camavel_shared.Contract.t:

  $ unset CLICOLOR_FORCE OCAML_COLOR
  $ export OCAML_COLOR=never
  $ cat > dune-project <<'EOF'
  > (lang dune 3.25)
  > EOF
  $ cat > dune <<'EOF'
  > (executable
  >  (name bad_secret_contract)
  >  (modules bad_secret_contract)
  >  (libraries camavel camavel_shared))
  > EOF
  $ cat > bad_secret_contract.ml <<'EOF'
  > let (_ : Camavel.Secret.t Camavel_shared.Contract.t) =
  >   Camavel_shared.Contract.string
  > EOF
  $ dune build ./bad_secret_contract.exe > build.out 2>&1; rc=$?; echo "exit_code=$rc"; grep -E "Error:|Camavel(_http)?\.Secret\.t" build.out
  exit_code=1
  Error: The value Camavel_shared.Contract.string has type
           Camavel_http.Secret.t Camavel_shared.Contract.t
         Type string is not compatible with type Camavel_http.Secret.t

Verify that Camavel.Auth.Reset_token.raw_token and Camavel.Auth.Password.encoded_hash cannot be serialized through Camavel_shared.Contract.t:

  $ printf '%s\n' '(executable (name bad_reset_token_contract) (modules bad_reset_token_contract) (libraries camavel camavel_shared))' '(executable (name bad_password_hash_contract) (modules bad_password_hash_contract) (libraries camavel camavel_shared))' >> dune
  $ printf '%s\n' 'let (_ : Camavel.Auth.Reset_token.raw_token Camavel_shared.Contract.t) =' '  Camavel_shared.Contract.string' > bad_reset_token_contract.ml
  $ printf '%s\n' 'let (_ : Camavel.Auth.Password.encoded_hash Camavel_shared.Contract.t) =' '  Camavel_shared.Contract.string' > bad_password_hash_contract.ml
  $ dune build ./bad_reset_token_contract.exe > reset.out 2>&1; rc=$?; echo "reset_exit_code=$rc"; grep -E "Error:|raw_token" reset.out
  reset_exit_code=1
  Error: The value Camavel_shared.Contract.string has type
           Camavel__Auth_reset_token.raw_token Camavel_shared.Contract.t
           Camavel__Auth_reset_token.raw_token
  $ dune build ./bad_password_hash_contract.exe > hash.out 2>&1; rc=$?; echo "hash_exit_code=$rc"; grep -E "Error:|encoded_hash" hash.out
  hash_exit_code=1
  Error: The value Camavel_shared.Contract.string has type
           Camavel__Auth_password.encoded_hash Camavel_shared.Contract.t
           Camavel__Auth_password.encoded_hash
