Verify camavel make:policy scaffolds Camavel.Gate.decision policy pairs and compiles cleanly:

  $ unset CLICOLOR_FORCE OCAML_COLOR
  $ export OCAML_COLOR=never
  $ camavel new ./policy-demo --db sqlite --json > /dev/null
  $ cd policy-demo
  $ camavel make:policy Comment --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["ok"] and d["data"]["createdFiles"] == ["app/policies/comment_policy.mli", "app/policies/comment_policy.ml"] and d["data"]["usesGate"] == "Camavel.Gate.decision"; print("policy_scaffold_ok")'
  policy_scaffold_ok

  $ grep -q "Camavel.Gate.decision" app/policies/comment_policy.mli && grep -q "Camavel.Gate.allow_if" app/policies/comment_policy.ml && echo "uses_camavel_gate"
  uses_camavel_gate

  $ cat > dune-project <<'EOF'
  > (lang dune 3.25)
  > EOF
  $ cat > dune <<'EOF'
  > (library
  >  (name policy_compile_probe)
  >  (modules comment_policy)
  >  (libraries camavel camavel_http camavel_shared))
  > EOF
  $ cp app/policies/comment_policy.mli app/policies/comment_policy.ml .
  $ rm -rf app shared bin test
  $ dune build policy_compile_probe.cma && echo "policy_compiled_ok"
  policy_compiled_ok
