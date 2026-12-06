CLI verification for camavel queue:failed, queue:retry, and make:job upcasters:

  $ unset CLICOLOR_FORCE OCAML_COLOR
  $ export OCAML_COLOR=never
  $ unset DATABASE_URL

1. Migrate a fresh SQLite 3 database and verify queue:failed starts empty:

  $ mkdir -p app_migs
  $ cp starter_migrations/* app_migs/
  $ chmod u+w app_migs/*
  $ DB_URL="sqlite3://$PWD/queue_cli.sqlite3"
  $ camavel migrate --database-url "$DB_URL" --migrations-dir app_migs --json > mig.json
  $ camavel queue:failed --database-url "$DB_URL" --json > failed_empty.json
  $ python3 -c '
  > import json
  > d = json.load(open("failed_empty.json"))
  > assert d["schemaVersion"] == 1 and d["ok"] is True and d["command"] == "queue:failed"
  > assert d["data"]["dialect"] == "sqlite" and d["data"]["count"] == 0 and d["data"]["failedJobs"] == []
  > print("empty_failed_ok")
  > '
  empty_failed_ok

2. Seed two failed_jobs rows and test queue:failed filtering + queue:retry error codes and replay:

  $ sqlite3 "$PWD/queue_cli.sqlite3" "INSERT INTO failed_jobs (original_job_id, queue, job_name, payload_version, payload, last_error) VALUES (11, 'default', 'posts.notify_published', 1, '{\"post_id\":\"p1\"}', 'timeout'), (12, 'mail', 'camavel.mail:auth.welcome', 1, '{\"user\":\"u1\"}', '503');"
  $ camavel queue:failed --queue default --database-url "$DB_URL" --json > failed_def.json
  $ python3 -c '
  > import json
  > d = json.load(open("failed_def.json"))
  > assert d["ok"] is True and d["data"]["count"] == 1 and d["data"]["queueFilter"] == "default"
  > assert d["data"]["failedJobs"][0]["originalJobId"] == "11"
  > print("filtered_failed_ok")
  > '
  filtered_failed_ok

  $ camavel queue:retry --database-url "$DB_URL" --json > retry_missing_sel.json 2>/dev/null
  [2]
  $ camavel queue:retry 1 --all --database-url "$DB_URL" --json > retry_conflict.json 2>/dev/null
  [2]
  $ camavel queue:retry 99999 --database-url "$DB_URL" --json > retry_missing_id.json 2>/dev/null
  [1]
  $ python3 -c '
  > import json
  > m = json.load(open("retry_missing_sel.json"))
  > c = json.load(open("retry_conflict.json"))
  > nf = json.load(open("retry_missing_id.json"))
  > assert m["ok"] is False and m["errors"][0]["code"] == "invalid_retry_selector"
  > assert c["ok"] is False and c["errors"][0]["code"] == "invalid_retry_selector"
  > assert nf["ok"] is False and nf["errors"][0]["code"] == "failed_job_not_found"
  > print("retry_errors_ok")
  > '
  retry_errors_ok

  $ camavel queue:retry 1 --database-url "$DB_URL" --json > retry_one.json
  $ camavel queue:retry --all --queue mail --database-url "$DB_URL" --json > retry_all.json
  $ python3 -c '
  > import json
  > r1 = json.load(open("retry_one.json"))
  > ra = json.load(open("retry_all.json"))
  > assert r1["ok"] is True and r1["data"]["mode"] == "single" and r1["data"]["retriedCount"] == 1
  > assert ra["ok"] is True and ra["data"]["mode"] == "all" and ra["data"]["retriedCount"] == 1
  > print("retry_replay_ok")
  > '
  retry_replay_ok

  $ sqlite3 "$PWD/queue_cli.sqlite3" "SELECT count(*) FROM failed_jobs; SELECT count(*) FROM jobs WHERE attempts = 0;"
  0
  2

3. Verify make:job scaffolds upcasters = []:

  $ mkdir -p sample_proj/app/jobs sample_proj/bin sample_proj/shared sample_proj/database/migrations
  $ printf '(lang dune 3.25)\n(name sample_proj)\n' > sample_proj/dune-project
  $ printf '(library (name sample_proj_app))\n' > sample_proj/app/dune
  $ printf '(executable (name main))\n' > sample_proj/bin/dune
  $ printf '(library (name sample_proj_shared))\n' > sample_proj/shared/dune
  $ (cd sample_proj && camavel make:job SendDigest --queue mail --json) > make_job.json
  $ python3 -c '
  > import json
  > d = json.load(open("make_job.json"))
  > assert d["ok"] is True
  > src = open("sample_proj/app/jobs/send_digest.ml").read()
  > assert "upcasters = []" in src, src
  > print("make_job_upcasters_ok")
  > '
  make_job_upcasters_ok
