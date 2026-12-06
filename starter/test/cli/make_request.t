Verify camavel make:request scaffolds Camavel.Validation.Syntax + Camavel.Form_request modules and compiles cleanly:

  $ unset CLICOLOR_FORCE OCAML_COLOR
  $ export OCAML_COLOR=never
  $ camavel new ./req-demo --db sqlite --json > /dev/null
  $ cd req-demo
  $ camavel make:request StoreComment --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["ok"] and d["data"]["createdFiles"] == ["app/http/requests/store_comment.mli", "app/http/requests/store_comment.ml"]; print("scaffold_ok")'
  scaffold_ok

  $ grep -q "Camavel.Validation" app/http/requests/store_comment.ml && grep -q "Camavel.Form_request" app/http/requests/store_comment.ml && echo "uses_validation_and_form_request"
  uses_validation_and_form_request

  $ cat > dune-project <<'EOF'
  > (lang dune 3.25)
  > EOF
  $ cat > dune <<'EOF'
  > (library
  >  (name req_compile_probe)
  >  (modules store_comment)
  >  (libraries camavel camavel_http))
  > EOF
  $ cp app/http/requests/store_comment.mli app/http/requests/store_comment.ml .
  $ rm -rf app shared bin test
  $ dune build req_compile_probe.cma && echo "compiled_ok"
  compiled_ok
