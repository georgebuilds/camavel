Verify that Camavel.Cache.Single_flight.group enforces a single value type at compile time:

  $ unset CLICOLOR_FORCE OCAML_COLOR
  $ export OCAML_COLOR=never
  $ cat > dune-project <<'EOF'
  > (lang dune 3.25)
  > EOF
  $ cat > dune <<'EOF'
  > (executable
  >  (name bad_single_flight)
  >  (modules bad_single_flight)
  >  (libraries camavel))
  > EOF
  $ cat > bad_single_flight.ml <<'EOF'
  > let () =
  >   let g = Camavel.Cache.Single_flight.create () in
  >   let (_ : int) = Camavel.Cache.Single_flight.run g ~key:"k" (fun () -> 1) in
  >   let (_ : string) =
  >     Camavel.Cache.Single_flight.run g ~key:"k" (fun () -> "wrong")
  >   in
  >   ()
  > EOF
  $ dune build ./bad_single_flight.exe > build.out 2>&1; rc=$?; echo "exit_code=$rc"; grep -A1 -E "^Error:" build.out
  exit_code=1
  Error: This constant has type string but an expression was expected of type
           int
