Tests for camavel new --melange scaffolding, doctor Melange probes, and contract:generate melange_direct:

  $ unset CLICOLOR_FORCE OCAML_COLOR
  $ export OCAML_COLOR=never

1. camavel new --melange --db sqlite scaffolds a standalone Melange + reason-react project:

  $ camavel new ./blog-melange --melange --db sqlite --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["schemaVersion"] == 1 and d["ok"] is True and d["data"]["packageName"] == "blog-melange" and d["data"]["frontend"] == "melange-react" and d["data"]["sharedLibrary"] == "blog_melange_shared" and d["data"]["appLibrary"] == "blog_melange_app" and d["data"]["uiLibrary"] == "blog_melange_ui" and d["data"]["database"] == "sqlite" and d["data"]["createdCount"] >= 50; print("new_melange_sqlite_ok")'
  new_melange_sqlite_ok

2. camavel new --melange --db postgres scaffolds a PostgreSQL Melange + reason-react project:

  $ camavel new ./blog-melange-pg --melange --db postgres --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["schemaVersion"] == 1 and d["ok"] is True and d["data"]["frontend"] == "melange-react" and d["data"]["database"] == "postgres"; print("new_melange_pg_ok")'
  new_melange_pg_ok

3. Verify standalone Melange files, rewritten library names, Vite paths, and mlx dialect:

  $ python3 - <<'PY'
  > from pathlib import Path
  > root = Path("blog-melange")
  > dp = (root / "dune-project").read_text(encoding="utf-8")
  > assert "(dialect" in dp and "(name mlx)" in dp and "camavel_inertia_melange" in dp
  > app_mlx = (root / "frontend/app.mlx").read_text(encoding="utf-8")
  > assert "Blog_melange_shared" in app_mlx and "Blog_melange_ui" in app_mlx
  > assert "Starter_shared" not in app_mlx and "Starter_melange_ui" not in app_mlx
  > app_js = (root / "resources/js/app.js").read_text(encoding="utf-8")
  > assert "../../_build/default/frontend/output/frontend/app.js" in app_js
  > vite_js = (root / "vite.config.js").read_text(encoding="utf-8")
  > assert '"_build/default/frontend/output"' in vite_js
  > assert not (root / "vite.config.ts").exists()
  > assert not (root / "tsconfig.json").exists()
  > pg_env = (Path("blog-melange-pg") / ".env").read_text(encoding="utf-8")
  > assert "DB_CONNECTION=postgres" in pg_env and "postgresql://" in pg_env
  > print("melange_scaffold_invariants_ok")
  > PY
  melange_scaffold_invariants_ok

4. Inside the Melange project, camavel doctor --json enforces Melange checks, camavel migrate runs cleanly, and contract:generate returns melange_direct:

  $ cd blog-melange
  $ camavel doctor --json | python3 -c 'import json, sys; d = json.load(sys.stdin); by_id = {c["id"]: c for c in d["data"]["checks"]}; assert d["ok"] is True and by_id["melange_compiler"]["required"] is True and by_id["melange_compiler"]["status"] == "pass" and by_id["mlx_react_ppx"]["required"] is True and by_id["mlx_react_ppx"]["status"] == "pass"; print("doctor_melange_ok")'
  doctor_melange_ok

  $ camavel migrate --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["schemaVersion"] == 1 and d["ok"] is True; print("migrate_melange_ok")'
  migrate_melange_ok

  $ camavel contract:generate --check --app-bin ../../../../starter-melange/bin/main.exe --fixtures-dir test/fixtures/contracts --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["schemaVersion"] == 1 and d["ok"] is True and d["data"]["status"] == "melange_direct" and d["data"]["codegenSkipped"] is True and d["data"]["customFixturesVerified"] >= 1 and d["data"]["driftedFiles"] == []; print("contract_melange_direct_ok")'
  contract_melange_direct_ok
