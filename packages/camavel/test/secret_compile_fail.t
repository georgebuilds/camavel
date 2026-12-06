Verify that Camavel.Secret.t cannot be serialized through Camavel_shared.Contract.t:

  $ unset CLICOLOR_FORCE OCAML_COLOR
  $ export OCAML_COLOR=never
  $ cat > dune-project <<'EOF'
  > (lang dune 3.25)
  > EOF
  $ cat > dune <<'EOF'
  > (executable
  >  (name bad_secret_contract)
  >  (libraries camavel camavel_shared))
  > EOF
  $ cat > bad_secret_contract.ml <<'EOF'
  > let (_ : Camavel.Secret.t Camavel_shared.Contract.t) =
  >   Camavel_shared.Contract.string
  > EOF
  $ dune build ./bad_secret_contract.exe > build.out 2>&1; rc=$?; echo "exit_code=$rc"; grep -E "Error:|Camavel\.Secret\.t" build.out
  exit_code=1
  Error: The value Camavel_shared.Contract.string has type
           Camavel.Secret.t Camavel_shared.Contract.t
         Type string is not compatible with type Camavel.Secret.t
