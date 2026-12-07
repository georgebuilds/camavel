Tests for camavel skills:check --include-docs positive, compile-fail, expect-error, and negative diagnostics:

  $ unset CLICOLOR_FORCE OCAML_COLOR
  $ export OCAML_COLOR=never

1. Create a minimal standalone project and docs fixture with positive and compile-fail ocaml check blocks:

  $ mkdir -p fixture_app/shared fixture_app/app fixture_app/bin fixture_app/database/migrations fixture_docs
  $ printf '(lang dune 3.25)\n(name fixture_app)\n' > fixture_app/dune-project
  $ printf '(library (name fixture_app_app))\n' > fixture_app/app/dune
  $ printf '(executable (name main))\n' > fixture_app/bin/dune
  $ python3 -c '
  > from pathlib import Path
  > skills = [
  >   "env-and-tx", "contracts-and-ts", "migrations-and-schema",
  >   "models-and-queries", "routes-and-pages", "testing-and-cli"
  > ]
  > for sk in skills:
  >   d = Path("fixture_app/.agents/skills") / sk
  >   d.mkdir(parents=True, exist_ok=True)
  >   (d / "SKILL.md").write_text(
  >     f"---\nname: {sk}\ndescription: Minimal fixture skill.\n---\n\n# {sk}\n\n```ocaml\nlet decision = Camavel.Gate.allow\n```\n",
  >     encoding="utf-8",
  >   )
  > Path("fixture_docs/guide.md").write_text(
  >   "# Sample Guide\n\n"
  >   "```ocaml\nlet illustrative_untagged_block = does_not_exist ()\n```\n\n"
  >   "```ocaml check\nlet ok_decision : Camavel.Gate.decision = Camavel.Gate.allow_if true ~reason:\"ok\"\n```\n\n"
  >   "```ocaml check compile-fail\n"
  >   "(* expect-error: Type string is not compatible with type Camavel.Secret.t *)\n"
  >   "let (_ : Camavel.Secret.t Camavel_shared.Contract.t) = Camavel_shared.Contract.string\n"
  >   "```\n",
  >   encoding="utf-8",
  > )
  > '

2. Verify skills:check --include-docs passes on positive + compile-fail snippets and skips untagged ocaml fences:

  $ camavel skills:check --root ./fixture_app --include-docs --docs-dir ./fixture_docs --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["schemaVersion"] == 1 and d["ok"] is True and d["data"]["checkedSkills"] == 6 and d["data"]["checkedDocFiles"] == 1 and d["data"]["compiledDocPositiveSnippets"] == 1 and d["data"]["compiledDocCompileFailSnippets"] == 1 and d["data"]["compileFailVerified"] == 1 and d["data"]["findingCount"] == 0, d; print("include_docs_ok")'
  include_docs_ok

3. Verify min-doc-snippets floor fails cleanly with rule min_snippets:

  $ camavel skills:check --root ./fixture_app --include-docs --docs-dir ./fixture_docs --min-doc-snippets 24 --json 2>/dev/null; echo "rc=$?"
  {"schemaVersion":1,"ok":false,"command":"skills:check","data":{"skillsRoot":".agents/skills","checkedSkills":6,"snippetsChecked":8,"compiledSnippets":8,"mlxSnippetsChecked":0,"tsxSnippetsChecked":0,"compiledSkillSnippets":6,"compileFailVerified":1,"docsRoot":"$TESTCASE_ROOT/./fixture_docs","checkedDocFiles":1,"compiledDocSnippets":2,"compiledDocPositiveSnippets":1,"compiledDocCompileFailSnippets":1,"findingCount":1,"findings":[{"skill":"$TESTCASE_ROOT/./fixture_docs","source":"$TESTCASE_ROOT/./fixture_docs","line":1,"rule":"min_snippets","detail":"Expected at least 24 positive 'ocaml check' documentation snippets, found 1."}]},"errors":[{"code":"min_snippets","message":"$TESTCASE_ROOT/./fixture_docs:1 [min_snippets]: Expected at least 24 positive 'ocaml check' documentation snippets, found 1.","details":{"skill":"$TESTCASE_ROOT/./fixture_docs","source":"$TESTCASE_ROOT/./fixture_docs","line":1,"rule":"min_snippets","detail":"Expected at least 24 positive 'ocaml check' documentation snippets, found 1."}}]}
  rc=1

4. Negative tests: injected type error, unexpected compile-fail pass, and expect-error mismatch all exit 1 with exact diagnostics:

  $ python3 -c '
  > from pathlib import Path
  > Path("fixture_docs/bad_cases.md").write_text(
  >   "# Bad Cases\n\n"
  >   "```ocaml check\n"
  >   "let broken : int = \"not_an_int\"\n"
  >   "```\n\n"
  >   "```ocaml check compile-fail\n"
  >   "let unexpectedly_valid = 1 + 1\n"
  >   "```\n\n"
  >   "```ocaml check compile-fail\n"
  >   "(* expect-error: Type string is not compatible with type Camavel.Secret.t *)\n"
  >   "let wrong_error = Nonexistent_module.value\n"
  >   "```\n",
  >   encoding="utf-8",
  > )
  > '

  $ camavel skills:check --root ./fixture_app --include-docs --docs-dir ./fixture_docs --json 2>/dev/null > bad_out.json; echo "bad_rc=$?"; python3 -c '
  > import json
  > d = json.load(open("bad_out.json", encoding="utf-8"))
  > assert d["ok"] is False and d["data"]["findingCount"] == 3, d
  > rules = sorted(f["rule"] for f in d["data"]["findings"])
  > assert rules == ["compile_fail_error_mismatch", "compile_fail_unexpected_pass", "ocaml_typecheck_failed"], rules
  > lines = {f["rule"]: f["line"] for f in d["data"]["findings"]}
  > assert lines["ocaml_typecheck_failed"] == 4, lines
  > print("negative_rules_ok", ",".join(rules))
  > '
  bad_rc=1
  negative_rules_ok compile_fail_error_mismatch,compile_fail_unexpected_pass,ocaml_typecheck_failed
