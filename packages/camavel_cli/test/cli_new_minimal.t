Tests for camavel new --minimal clean framework scaffold and localized home:

  $ unset CLICOLOR_FORCE OCAML_COLOR
  $ export OCAML_COLOR=never

1. Minimal flag composes with frontend selection and keeps the existing conflict guard:

  $ camavel new ./bad-minimal --minimal --react --melange --json 2>/dev/null; echo "rc=$?"
  {"schemaVersion":1,"ok":false,"command":"new","data":null,"errors":[{"code":"conflicting_frontend_flags","message":"Flags --react and --melange are mutually exclusive; choose one frontend starter.","details":null}]}
  rc=2

2. Minimal Vue scaffold uses the current framework and reports the clean profile:

  $ camavel new ./minimal-vue --minimal --framework-path "$DUNE_SOURCEROOT" --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["schemaVersion"] == 1 and d["ok"] is True and d["data"]["minimal"] is True and d["data"]["frontend"] == "vue-ts"; print("minimal_vue_ok")'
  minimal_vue_ok

3. Framework migrations are renumbered 0001 through 0005 and no demo schema remains:

  $ python3 - <<'PY'
  > from pathlib import Path
  > root = Path("minimal-vue")
  > migrations = sorted(p.name for p in (root / "database/migrations").iterdir())
  > assert migrations == [
  >     "0001_create_accounts_and_sessions.sql",
  >     "0001_create_accounts_and_sessions.sqlite.sql",
  >     "0002_create_jobs.sql",
  >     "0002_create_jobs.sqlite.sql",
  >     "0003_create_password_resets_and_auth_throttles.sql",
  >     "0003_create_password_resets_and_auth_throttles.sqlite.sql",
  >     "0004_create_mail_outbox_audit.sql",
  >     "0004_create_mail_outbox_audit.sqlite.sql",
  >     "0005_create_cache_and_scheduler_locks.sql",
  >     "0005_create_cache_and_scheduler_locks.sqlite.sql",
  > ], migrations
  > env = (root / ".env").read_text(encoding="utf-8")
  > assert "DEFAULT_TEAM_SLUG" not in env and "POSTS_PER_PAGE" not in env
  > assert not (root / "app/domain/posts.ml").exists()
  > assert not (root / "shared/posts_contract.ml").exists()
  > assert not (root / "app/models/publishing.ml").exists()
  > assert (root / "app/http/controllers/home.ml").exists()
  > for auth_page in ["Login", "Register", "ForgotPassword", "ResetPassword"]:
  >     assert (root / "resources/js/pages/Auth" / (auth_page + ".vue")).exists()
  > for locale in ["en_US", "es", "fr"]:
  >     assert (root / "lang" / (locale + ".json")).exists()
  > app = (root / "app/application.ml").read_text(encoding="utf-8")
  > assert "Accept_language.negotiate" in app
  > assert "shared_props_resolver ~env" in app
  > assert "default_lang:default_lang_resolver" in app
  > assert "Accept-Language" in app
  > schedule = (root / "app/console/schedule_kernel.ml").read_text(encoding="utf-8")
  > assert "framework.sessions.prune_expired" in schedule
  > assert "framework.sanctum.prune_tokens" not in schedule
  > dockerfile = (root / "Dockerfile").read_text(encoding="utf-8")
  > assert "COPY --chown=root:root lang /srv/camavel/lang" in dockerfile
  > print("minimal_clean_layout_ok")
  > PY
  minimal_clean_layout_ok

  $ grep -R -E "DEFAULT_TEAM_SLUG|POSTS_PER_PAGE|posts_index|post_attachments|Posts/Index|Team_slug|cm-post|Camavel Publishing" minimal-vue/app minimal-vue/shared minimal-vue/bin minimal-vue/resources minimal-vue/database minimal-vue/.env || true
  $ grep -R -E "data-page-component=\"Posts|Back to posts|Model.Publishing" minimal-vue/app minimal-vue/shared minimal-vue/bin minimal-vue/resources minimal-vue/database minimal-vue/.env || true

4. The generated project builds with zero formatting diff:

  $ cd minimal-vue
  $ dune build --profile ci @all @fmt

5. The five migrations apply cleanly and create only framework tables:

  $ camavel migrate --database-url sqlite3://storage/app.sqlite --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["ok"] is True and d["data"]["appliedVersions"] == ["0001", "0002", "0003", "0004", "0005"]; print("minimal_migrate_ok")'
  minimal_migrate_ok

  $ python3 - <<'PY'
  > import sqlite3
  > tables = {row[0] for row in sqlite3.connect("storage/app.sqlite").execute("SELECT name FROM sqlite_master WHERE type = 'table'")}
  > required = {"users", "sessions", "jobs", "failed_jobs", "password_reset_tokens", "auth_rate_buckets", "mail_outbox_audit", "cache_entries", "rate_limit_windows", "scheduler_leases"}
  > assert required <= tables, sorted(required - tables)
  > assert "posts" not in tables and "post_attachments" not in tables, sorted(tables)
  > print("minimal_tables_ok")
  > PY
  minimal_tables_ok

6. The generated server negotiates Accept-Language into HTML lang and Inertia shared props:

  $ python3 - <<'PY'
  > import os, subprocess, time, urllib.request
  > env = dict(os.environ, PORT="19871", CAMAVEL_DOTENV_PATH=".env")
  > env.pop("DATABASE_URL", None)
  > env.pop("DB_CONNECTION", None)
  > proc = subprocess.Popen(["./_build/default/bin/main.exe"], env=env, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
  > try:
  >     for _ in range(100):
  >         try:
  >             req = urllib.request.Request("http://127.0.0.1:19871/", headers={"Accept-Language": "fr-CA, es;q=0.8"})
  >             with urllib.request.urlopen(req, timeout=0.5) as resp:
  >                 body = resp.read().decode("utf-8")
  >                 assert resp.status == 200
  >                 assert 'lang="fr"' in body, body[:500]
  >                 assert '"locale":"fr"' in body, body[:500]
  >                 assert "Une application Camavel" in body, body[:500]
  >                 assert "Accept-Language" in resp.headers.get("Vary", "")
  >                 print("minimal_locale_http_ok")
  >                 break
  >         except (OSError, AssertionError):
  >             time.sleep(0.05)
  >     else:
  >         raise SystemExit("minimal server did not return negotiated locale")
  > finally:
  >     proc.terminate()
  >     try:
  >         proc.wait(timeout=5)
  >     except subprocess.TimeoutExpired:
  >         proc.kill()
  >         proc.wait()
  > PY
  minimal_locale_http_ok

7. Minimal Vue contracts are current and the router has no blog routes:

  $ ./_build/default/bin/main.exe --camavel-contract-generate --target vue --out resources/js/generated --fixtures-dir test/fixtures/contracts --check | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["status"] == "up_to_date" and d["driftedFiles"] == []; print(d["status"])'
  up_to_date

  $ ./_build/default/bin/main.exe --camavel-route-list-json | python3 -c 'import json, sys; d = json.load(sys.stdin); names = {r["name"] for r in d["routes"]}; assert "home" in names and "login.show" in names and not any("posts" in n for n in names), names; print("minimal_routes_ok")'
  minimal_routes_ok

8. A minimal React scaffold uses the same clean backend and its generated React contracts:

  $ cd ..
  $ camavel new ./minimal-react --minimal --react --framework-path "$DUNE_SOURCEROOT" --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["ok"] is True and d["data"]["minimal"] is True and d["data"]["frontend"] == "react-ts"; print("minimal_react_ok")'
  minimal_react_ok

  $ test -f minimal-react/resources/js/pages/Home.tsx
  $ test -f minimal-react/resources/js/pages/Auth/Login.tsx
  $ test ! -e minimal-react/resources/js/pages/Posts
  $ test ! -e minimal-react/resources/js/components/AttachmentPanel.tsx
  $ python3 -c 'import json; p=json.load(open("minimal-react/package.json")); assert "test:unit" not in p["scripts"]; print("react_package_ok")'
  react_package_ok

  $ cd minimal-react
  $ dune build --profile ci @all @fmt

  $ ./_build/default/bin/main.exe --camavel-contract-generate --target react --out resources/js/generated --fixtures-dir test/fixtures/contracts --check | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["status"] == "up_to_date" and d["driftedFiles"] == []; print(d["status"])'
  up_to_date

9. A minimal Melange scaffold compiles its Home and Auth pages:

  $ cd ..
  $ camavel new ./minimal-melange --minimal --melange --framework-path "$DUNE_SOURCEROOT" --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["ok"] is True and d["data"]["minimal"] is True and d["data"]["frontend"] == "melange-react"; print("minimal_melange_ok")'
  minimal_melange_ok

  $ test -f minimal-melange/frontend/pages/Home.mlx
  $ test ! -e minimal-melange/frontend/pages/Posts
  $ test ! -e minimal-melange/frontend/components/Attachment_panel.mlx

  $ cd minimal-melange
  $ dune build --profile ci @all @melange @fmt
