Tests for camavel new scaffolding, package-only --framework-path vendoring, bundled .agents/skills/ invariants, and camavel skills:check error reporting:

  $ unset CLICOLOR_FORCE OCAML_COLOR
  $ export OCAML_COLOR=never

1. camavel new scaffolds a complete standalone SQLite app with 6 skills and CSPRNG APP_KEY:

  $ camavel new ./acme-blog --db sqlite --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["schemaVersion"] == 1 and d["ok"] is True and d["data"]["packageName"] == "acme-blog" and d["data"]["sharedLibrary"] == "acme_blog_shared" and d["data"]["appLibrary"] == "acme_blog_app" and d["data"]["database"] == "sqlite" and d["data"]["createdCount"] >= 40; print("new_ok")'
  new_ok

2. Non-empty directory guard refuses without --force (exit 1) and allows --force (exit 0):

  $ camavel new ./acme-blog --json 2>/dev/null; echo "rc=$?"
  {"schemaVersion":1,"ok":false,"command":"new","data":null,"errors":[{"code":"target_dir_not_empty","message":"Target directory './acme-blog' already exists and is not empty. Pass --force to scaffold into it.","details":{"targetDir":"./acme-blog"}}]}
  rc=1

  $ camavel new ./acme-blog --force --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["ok"]; print("new_force_ok")'
  new_force_ok

A new .env is private to its owner, --force keeps an existing one byte for byte, and the next steps install the frontend packages:

  $ ls -l acme-blog/.env | cut -c1-10
  -rw-------
  $ cp acme-blog/.env before.env && echo 'MY_SECRET=keep' | tee -a acme-blog/.env >> before.env
  $ camavel new ./acme-blog --force | grep -v '^Created'
  Kept the existing .env file unchanged.
  Next steps:
    cd ./acme-blog
    npm install
    camavel migrate
    camavel dev
  $ cmp before.env acme-blog/.env && echo kept
  kept

3. Verify .env APP_KEY length (64 hex chars) and all 6 .agents/skills/*/SKILL.md invariants:

  $ python3 - <<'PY'
  > from pathlib import Path
  > import re
  > root = Path("acme-blog")
  > env_text = (root / ".env").read_text(encoding="utf-8")
  > m = re.search(r"^APP_KEY=([0-9a-f]{64})$", env_text, flags=re.M)
  > assert m is not None, "Expected 64-hex CSPRNG APP_KEY in .env"
  > skills = [
  >     "env-and-tx",
  >     "contracts-and-ts",
  >     "migrations-and-schema",
  >     "models-and-queries",
  >     "routes-and-pages",
  >     "testing-and-cli",
  > ]
  > forbidden = ["\u2014", "\u2015", "laravel-ml", "Laravel_ml", "spike-app", "spike-dev", "Dream.", "Lwt."]
  > for sk in skills:
  >     p = root / ".agents" / "skills" / sk / "SKILL.md"
  >     assert p.exists(), f"Missing {p}"
  >     text = p.read_text(encoding="utf-8")
  >     lines = text.splitlines()
  >     assert len(lines) <= 160, f"{sk} exceeded 160 lines: {len(lines)}"
  >     assert lines[0].strip() == "---" and f"name: {sk}" in text and "description:" in text
  >     assert "```ocaml" in text
  >     for tok in forbidden:
  >         assert tok not in text, f"{sk} contains forbidden token {tok!r}"
  > for f in ["Dockerfile", ".dockerignore", "compose.prod.yaml", "Caddyfile", ".env.production.example"]:
  >     assert (root / f).exists(), f"Missing deployment template {f}"
  > compose_text = (root / "compose.prod.yaml").read_text(encoding="utf-8")
  > assert "name: acme-blog-prod" in compose_text
  > assert "camavel_internal" not in compose_text
  > assert "camavel_db_net:" in compose_text and "camavel_egress:" in compose_text
  > assert "      - camavel_db_net\n      - camavel_egress\n\n  scheduler:" in compose_text
  > assert "      - camavel_edge\n      - camavel_db_net\n      - camavel_egress\n    healthcheck:" in compose_text
  > assert "    networks:\n      - camavel_db_net\n    healthcheck:" in compose_text
  > assert "bin/main.exe" in (root / "Dockerfile").read_text(encoding="utf-8")
  > print("skills_invariants_ok", len(skills))
  > PY
  skills_invariants_ok 6

4. Negative camavel skills:check test reports exact SKILL.md line number on broken snippet:

  $ python3 - <<'PY'
  > from pathlib import Path
  > p = Path("acme-blog/.agents/skills/env-and-tx/SKILL.md")
  > text = p.read_text(encoding="utf-8")
  > text += "\n```ocaml\nlet broken_demo () = Camavel.Validation.does_not_exist ()\n```\n"
  > p.write_text(text, encoding="utf-8")
  > PY

  $ camavel skills:check --root ./acme-blog --json 2>/dev/null | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["schemaVersion"] == 1 and d["ok"] is False and d["data"]["findingCount"] >= 1; hits = [x for x in d["data"]["findings"] if x["skill"] == "env-and-tx" and x["rule"] == "ocaml_typecheck_failed" and x["line"] > 35]; assert hits, d["data"]["findings"]; print("broken_snippet_caught", hits[0]["skill"], hits[0]["rule"], hits[0]["line"] > 35)'
  broken_snippet_caught env-and-tx ocaml_typecheck_failed True

5. Invalid --framework-path exits 2 with invalid_framework_path without creating target directory:

  $ camavel new ./bad-fw-app --framework-path ./does-not-exist --json 2>/dev/null > bad_fw.json; echo "rc=$?"
  rc=2

  $ python3 - <<'PY'
  > import json
  > from pathlib import Path
  > d = json.loads(Path("bad_fw.json").read_text(encoding="utf-8"))
  > assert d["schemaVersion"] == 1 and d["ok"] is False
  > assert d["errors"][0]["code"] == "invalid_framework_path", d["errors"]
  > assert not Path("bad-fw-app").exists()
  > print("invalid_fw_ok")
  > PY
  invalid_fw_ok

6. Valid --framework-path creates acyclic package-only vendor/camavel/{dune,dune-project,packages}:

  $ mkdir -p fake_fw/packages/camavel fake_fw/starter fake_fw/pilots
  $ printf '(lang dune 3.25)\n' > fake_fw/dune-project
  $ printf '(library (name camavel))\n' > fake_fw/packages/camavel/dune
  $ camavel new ./vendored-app --db sqlite --framework-path ./fake_fw --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["schemaVersion"] == 1 and d["ok"] is True; print("vendored_new_ok")'
  vendored_new_ok

  $ python3 - <<'PY'
  > from pathlib import Path
  > vc = Path("vendored-app/vendor/camavel")
  > assert vc.is_dir() and not vc.is_symlink()
  > dune_txt = (vc / "dune").read_text(encoding="utf-8")
  > assert "(dirs packages)" in dune_txt and "camavel_cli" in dune_txt, dune_txt
  > assert (vc / "dune-project").is_symlink()
  > assert (vc / "packages").is_symlink()
  > assert not (vc / "starter").exists()
  > assert not (vc / "pilots").exists()
  > print("vendor_layout_ok")
  > PY
  vendor_layout_ok
