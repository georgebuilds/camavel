CLI end-to-end verification for spike-migrate using an isolated SQLite database.

  $ MIGRATE=../../bin/migrate_main.exe
  $ mkdir -p work_migrations
  $ cp ../../database/migrations/*.sql work_migrations/
  $ chmod u+w work_migrations/*.sql
  $ DB_FILE="$PWD/cli_test.sqlite3"
  $ DB_URL="sqlite3://$DB_FILE"

Fresh up applies 0001..0004 and emits pure schemaVersion 1 JSON on stdout:

  $ "$MIGRATE" up --database-url "$DB_URL" --migrations-dir work_migrations --json 2>up1.err | python3 -c 'import json,sys; d=json.load(sys.stdin); assert d["schemaVersion"]==1 and d["command"]=="up" and d["appliedVersions"]==["0001","0002","0003","0004"]; print("ok", d["appliedCount"])'
  ok 4

Idempotent re-run applies 0 migrations:

  $ "$MIGRATE" up --database-url "$DB_URL" --migrations-dir work_migrations --json 2>up2.err | python3 -c 'import json,sys; d=json.load(sys.stdin); assert d["appliedCount"]==0 and d["alreadyAppliedCount"]==4; print("idempotent", d["appliedCount"], d["alreadyAppliedCount"])'
  idempotent 0 4

Status emits schemaVersion 1 JSON with all 4 migrations applied:

  $ "$MIGRATE" status --database-url "$DB_URL" --migrations-dir work_migrations --json 2>status.err | python3 -c 'import json,sys; d=json.load(sys.stdin); assert d["schemaVersion"]==1 and len(d["migrations"])==4 and all(m["status"]=="applied" for m in d["migrations"]); print("status_ok", len(d["migrations"]))'
  status_ok 4

Clean check-drift exits 0 with matches=true:

  $ "$MIGRATE" check-drift --database-url "$DB_URL" --migrations-dir work_migrations --json 2>drift1.err | python3 -c 'import json,sys; d=json.load(sys.stdin); assert d["schemaVersion"]==1 and d["matches"] is True and d["diffs"]==[]; print("drift_clean")'
  drift_clean

Pretend renders deterministic SQL for both sql and ddl sources without a database:

  $ "$MIGRATE" pretend --source sql --dialect postgres --migrations-dir work_migrations | grep -c "^-- ==="
  4
  $ "$MIGRATE" pretend --source ddl --dialect postgres | grep -c "^-- ==="
  4
  $ "$MIGRATE" pretend --source ddl --dialect sqlite | grep -c "^-- ==="
  4

Out-of-band DDL edit triggers check-drift exit code 5 with explicit diffs:

  $ sqlite3 "$DB_FILE" "ALTER TABLE posts ADD COLUMN rogue_col TEXT; DROP INDEX idx_post_attachments_post_id;"
  $ "$MIGRATE" check-drift --database-url "$DB_URL" --migrations-dir work_migrations --json >drift2.json 2>drift2.err; echo "exit=$?"
  exit=5
  $ python3 -c 'import json; d=json.load(open("drift2.json")); names={(x["objectKind"],x["tableName"],x["objectName"]) for x in d["diffs"]}; assert not d["matches"] and ("column","posts","rogue_col") in names and ("index","post_attachments","idx_post_attachments_post_id") in names; print("drift_detected", len(d["diffs"]))'
  drift_detected 2

Tampering with an applied migration halts status and up with exit code 3:

  $ printf "\n-- tampered\n" >> work_migrations/0002_create_posts.sqlite.sql
  $ "$MIGRATE" status --database-url "$DB_URL" --migrations-dir work_migrations --json >tamper_status.json 2>tamper_status.err; echo "status_exit=$?"
  status_exit=3
  $ "$MIGRATE" up --database-url "$DB_URL" --migrations-dir work_migrations --json >tamper_up.json 2>tamper_up.err; echo "up_exit=$?"
  up_exit=3
  $ python3 -c 'import json; d=json.load(open("tamper_up.json")); assert d["schemaVersion"]==1 and d["errorKind"]=="checksum_mismatch" and d["version"]=="0002"; print("tamper_ok", d["version"])'
  tamper_ok 0002

Restore 0002, then test failed_nontx blocking (exit 4) and resolve --delete-record recovery:

  $ cp ../../database/migrations/0002_create_posts.sqlite.sql work_migrations/
  $ cp migrations_nontx/0006_broken_nontx.sql work_migrations/
  $ "$MIGRATE" up --database-url "$DB_URL" --migrations-dir work_migrations --json >nontx1.json 2>nontx1.err; echo "nontx_fail_exit=$?"
  nontx_fail_exit=1
  $ "$MIGRATE" up --database-url "$DB_URL" --migrations-dir work_migrations --json >nontx2.json 2>nontx2.err; echo "nontx_blocked_exit=$?"
  nontx_blocked_exit=4
  $ "$MIGRATE" resolve --database-url "$DB_URL" --version 0006 --delete-record --json >resolve.json 2>resolve.err; echo "resolve_exit=$?"
  resolve_exit=0
  $ rm work_migrations/0006_broken_nontx.sql
  $ "$MIGRATE" up --database-url "$DB_URL" --migrations-dir work_migrations --json >recover.json 2>recover.err; echo "recover_exit=$?"
  recover_exit=0
