Tests for camavel new --react scaffolding, conflict rejection, doctor probes, migrate, and React contract:generate:

  $ unset CLICOLOR_FORCE OCAML_COLOR
  $ export OCAML_COLOR=never

1. Conflicting --react --melange exits 2 with conflicting_frontend_flags:

  $ camavel new ./bad-both --react --melange --json 2>/dev/null; echo "rc=$?"
  {"schemaVersion":1,"ok":false,"command":"new","data":null,"errors":[{"code":"conflicting_frontend_flags","message":"Flags --react and --melange are mutually exclusive; choose one frontend starter.","details":null}]}
  rc=2

2. camavel new --react --db sqlite scaffolds a standalone TypeScript React project:

  $ camavel new ./acme-react --react --db sqlite --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["schemaVersion"] == 1 and d["ok"] is True and d["data"]["packageName"] == "acme-react" and d["data"]["frontend"] == "react-ts" and d["data"]["sharedLibrary"] == "acme_react_shared" and d["data"]["appLibrary"] == "acme_react_app" and d["data"]["database"] == "sqlite" and d["data"]["createdCount"] >= 50; print("new_react_sqlite_ok")'
  new_react_sqlite_ok

3. camavel new --react --db postgres scaffolds a PostgreSQL TypeScript React project:

  $ camavel new ./acme-react-pg --react --db postgres --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["schemaVersion"] == 1 and d["ok"] is True and d["data"]["frontend"] == "react-ts" and d["data"]["database"] == "postgres"; print("new_react_pg_ok")'
  new_react_pg_ok

4. Verify standalone React files, rewritten identifiers, zero Melange/PPX dependencies, and opam lint:

  $ python3 - <<'PY'
  > import json
  > from pathlib import Path
  > root = Path("acme-react")
  > dp = (root / "dune-project").read_text(encoding="utf-8")
  > opam = (root / "acme-react.opam").read_text(encoding="utf-8")
  > for forbidden in ["melange", "mlx", "reason-react", "camavel_inertia_melange", "preprocess"]:
  >     assert forbidden not in dp, f"Unexpected {forbidden} in dune-project"
  >     assert forbidden not in opam, f"Unexpected {forbidden} in acme-react.opam"
  > pkg = json.loads((root / "package.json").read_text(encoding="utf-8"))
  > assert pkg["name"] == "acme-react"
  > assert pkg["dependencies"]["@inertiajs/react"] == "3.11.0"
  > assert pkg["dependencies"]["react"] == "19.1.10"
  > assert pkg["devDependencies"]["typescript"] == "5.9.3"
  > assert pkg["devDependencies"]["vite"] == "8.4.6"
  > assert pkg["devDependencies"]["@vitejs/plugin-react"] == "6.4.0"
  > assert pkg["engines"]["node"] == ">=22.12.0"
  > entry = (root / "resources/js/app.tsx").read_text(encoding="utf-8")
  > assert 'import "@vitejs/plugin-react/preamble";' in entry
  > assert (root / "resources/js/lib/usePatchForm.ts").exists()
  > assert (root / "resources/js/pages/Posts/Edit.tsx").exists()
  > assert (root / "resources/js/generated/patch.ts").exists()
  > patch_ts = (root / "resources/js/generated/patch.ts").read_text(encoding="utf-8")
  > assert 'from "vue"' not in patch_ts and "buildPatchPayload" in patch_ts
  > bin_main = (root / "bin/main.ml").read_text(encoding="utf-8")
  > assert '"resources/js/generated"' in bin_main
  > assert '"test/fixtures/contracts"' in bin_main
  > assert "Acme_react_shared" in bin_main and "Acme_react_app" in bin_main
  > assert "Starter_shared" not in bin_main and "Starter_app" not in bin_main
  > app_ml = (root / "app/application.ml").read_text(encoding="utf-8")
  > assert "?(react_refresh = false)" in app_ml
  > assert "resources/js/app.tsx" in app_ml
  > dockerfile = (root / "Dockerfile").read_text(encoding="utf-8")
  > assert "npm run typecheck" in dockerfile and "npm run build" in dockerfile
  > assert "debian-13-ocaml-5.5" in dockerfile and "debian:trixie-slim" in dockerfile
  > assert "/usr/bin/opam-2.6 --version" in dockerfile and "2.6.1" in dockerfile
  > assert "COPY --chown=opam:opam dune-project dune *.opam ./" in dockerfile
  > pg_env = (Path("acme-react-pg") / ".env").read_text(encoding="utf-8")
  > assert "DB_CONNECTION=postgres" in pg_env and "postgresql://" in pg_env
  > print("react_scaffold_invariants_ok")
  > PY
  react_scaffold_invariants_ok

  $ opam lint --strict --warnings=@1..99 acme-react/acme-react.opam | sed 's|.*/||g'
  acme-react.opam: Passed.

5. Inside the React project, camavel doctor keeps Melange non-fatal, camavel migrate passes, and contract:generate --check passes with target react:

  $ cd acme-react
  $ camavel doctor --json | python3 -c 'import json, sys; d = json.load(sys.stdin); by_id = {c["id"]: c for c in d["data"]["checks"]}; assert d["ok"] is True and by_id["melange_compiler"]["required"] is False and by_id["mlx_react_ppx"]["required"] is False and "typescript_compiler" in by_id and by_id["typescript_compiler"]["required"] is False; print("doctor_react_ok")'
  doctor_react_ok

  $ camavel migrate --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["schemaVersion"] == 1 and d["ok"] is True; print("migrate_react_ok")'
  migrate_react_ok

  $ camavel contract:generate --check --app-bin ../../../../starter-react/bin/main.exe --fixtures-dir test/fixtures/contracts --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["schemaVersion"] == 1 and d["ok"] is True and d["data"]["status"] == "up_to_date" and d["data"]["target"] == "react" and d["data"]["driftedFiles"] == []; print("contract_react_check_ok")'
  contract_react_check_ok
