CLI verification for migrate, migrate:status, migrate:pretend, migrate:check-drift, and make:migration.

  $ unset DATABASE_URL

1. Offline make:migration scaffolding (CamelCase, --nontx, --sqlite-override, --sequential, invalid name):

  $ mkdir -p work_migs
  $ camavel make:migration AddPostTags --migrations-dir work_migs --nontx --sqlite-override --json > make1.json
  $ python3 -m json.tool make1.json > /dev/null
  $ python3 -c '
  > import json
  > d = json.load(open("make1.json"))
  > assert d["schemaVersion"] == 1 and d["ok"] is True and d["command"] == "make:migration"
  > assert d["data"]["name"] == "add_post_tags"
  > assert d["data"]["txMode"] == "non_transactional"
  > assert len(d["data"]["version"]) == 14
  > files = d["data"]["createdFiles"]
  > assert len(files) == 2 and files[0].endswith("_add_post_tags.sql") and files[1].endswith("_add_post_tags.sqlite.sql")
  > first_line = open(files[0]).readline().strip()
  > assert first_line == "-- camavel: transaction=false", first_line
  > print("make_nontx_ok")
  > '
  make_nontx_ok

  $ camavel make:migration "../bad-path" --migrations-dir work_migs --json > make_bad.json 2> make_bad.err
  [2]
  $ python3 -m json.tool make_bad.json > /dev/null

2. Sequential make:migration after 0001..0008:

  $ mkdir -p seq_migs
  $ cp starter_migrations/* seq_migs/
  $ camavel make:migration add-audit-log --migrations-dir seq_migs --sequential --json > make_seq.json
  $ python3 -c '
  > import json
  > d = json.load(open("make_seq.json"))
  > assert d["ok"] is True and d["data"]["version"] == "0009" and d["data"]["name"] == "add_audit_log"
  > print("make_seq_ok")
  > '
  make_seq_ok

3. Offline migrate:pretend for postgres and sqlite:

  $ camavel migrate:pretend --dialect postgres --migrations-dir starter_migrations --json > pretend_pg.json
  $ camavel migrate:pretend --dialect sqlite --migrations-dir starter_migrations --json > pretend_sq.json
  $ python3 -c '
  > import json
  > for p, dial in [("pretend_pg.json", "postgres"), ("pretend_sq.json", "sqlite")]:
  >     d = json.load(open(p))
  >     assert d["schemaVersion"] == 1 and d["ok"] is True
  >     assert d["data"]["dialect"] == dial and d["data"]["migrationCount"] == 8
  >     assert d["data"]["statementCount"] >= 10
  > print("pretend_ok")
  > '
  pretend_ok

4. Apply 0001..0008 via .env DATABASE_URL fallback, idempotency, status, and check-drift on SQLite 3:

  $ mkdir -p app_migs
  $ cp starter_migrations/* app_migs/
  $ chmod u+w app_migs/*
  $ printf 'DATABASE_URL=sqlite3://%s/app.sqlite3\n' "$PWD" > .env
  $ camavel migrate --migrations-dir app_migs --json > up1.json
  $ camavel migrate --migrations-dir app_migs --json > up2.json
  $ camavel migrate:status --migrations-dir app_migs --json > st1.json
  $ camavel migrate:check-drift --migrations-dir app_migs --json > drift1.json
  $ python3 -c '
  > import json
  > u1 = json.load(open("up1.json"))
  > u2 = json.load(open("up2.json"))
  > st = json.load(open("st1.json"))
  > dr = json.load(open("drift1.json"))
  > assert u1["ok"] is True and u1["data"]["appliedCount"] == 8 and u1["data"]["alreadyAppliedCount"] == 0
  > assert u2["ok"] is True and u2["data"]["appliedCount"] == 0 and u2["data"]["alreadyAppliedCount"] == 8
  > assert st["ok"] is True and st["data"]["appliedCount"] == 8 and st["data"]["pendingCount"] == 0
  > assert dr["ok"] is True and dr["data"]["matches"] is True and dr["data"]["diffs"] == []
  > print("sqlite_lifecycle_ok")
  > '
  sqlite_lifecycle_ok

5. Single-byte tamper causes migrate:status and migrate to exit 5 with checksum_mismatch:

  $ printf ' ' >> app_migs/0002_create_posts.sqlite.sql
  $ camavel migrate:status --migrations-dir app_migs --json > st_tamper.json 2> st_tamper.err
  [5]
  $ camavel migrate --migrations-dir app_migs --json > up_tamper.json 2> up_tamper.err
  [5]
  $ python3 -c '
  > import json
  > for p in ["st_tamper.json", "up_tamper.json"]:
  >     d = json.load(open(p))
  >     assert d["schemaVersion"] == 1 and d["ok"] is False
  >     assert d["errors"][0]["code"] == "checksum_mismatch"
  >     det = d["errors"][0]["details"]
  >     assert det["expectedChecksumSha256"] != det["actualChecksumSha256"]
  > print("tamper_exit5_ok")
  > '
  tamper_exit5_ok
