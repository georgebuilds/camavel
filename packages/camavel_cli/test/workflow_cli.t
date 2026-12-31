CLI verification for camavel workflow:list, workflow:inspect, workflow:retry, and workflow:cancel:

  $ unset CLICOLOR_FORCE OCAML_COLOR
  $ export OCAML_COLOR=never
  $ unset DATABASE_URL

1. Migrate a fresh SQLite 3 database with 0001..0009 + opt-in 0010_create_workflows and verify workflow:list starts empty:

  $ mkdir -p app_migs
  $ cp starter_migrations/* app_migs/
  $ cp workflow_migrations/* app_migs/
  $ chmod u+w app_migs/*
  $ DB_URL="sqlite3://$PWD/workflow_cli.sqlite3"
  $ camavel migrate --database-url "$DB_URL" --migrations-dir app_migs --json > mig.json
  $ camavel migrate:check-drift --database-url "$DB_URL" --migrations-dir app_migs --json > drift.json
  $ camavel workflow:list --database-url "$DB_URL" --json > list_empty.json
  $ python3 -c '
  > import json
  > m = json.load(open("mig.json"))
  > dr = json.load(open("drift.json"))
  > d = json.load(open("list_empty.json"))
  > assert m["ok"] is True
  > assert dr["ok"] is True
  > assert d["schemaVersion"] == 1 and d["ok"] is True and d["command"] == "workflow:list"
  > assert d["data"]["dialect"] == "sqlite" and d["data"]["count"] == 0 and d["data"]["runs"] == []
  > print("empty_workflow_list_ok")
  > '
  empty_workflow_list_ok

2. Seed a failed workflow run with one completed memoized step and one failed step, plus a parked run with compensation and a parked run without compensation:

  $ sqlite3 "$PWD/workflow_cli.sqlite3" "
  > INSERT INTO workflow_runs (id, workflow_name, workflow_version, idempotency_key, queue, status, input_json, last_error, correlation_id)
  > VALUES
  >   ('wfr_failed_1', 'order.fulfill', 1, 'ord-1', 'default', 'failed', '{\"orderId\":1,\"nested\":[{\"password\":\"sample-private-value\"}]}', 'timeout', 'corr-1'),
  >   ('wfr_parked_comp', 'order.fulfill', 1, 'ord-2', 'default', 'waiting_event', '{\"orderId\":2}', NULL, 'corr-2'),
  >   ('wfr_parked_plain', 'order.notify', 1, 'ord-3', 'default', 'sleeping', '{\"orderId\":3}', NULL, 'corr-3');
  > INSERT INTO workflow_steps (run_id, step_key, step_kind, sequence_no, status, attempts, max_attempts, has_compensation, output_json, last_error)
  > VALUES
  >   ('wfr_failed_1', 'charge', 'run', 1, 'completed', 1, 3, 1, '\"ch_01\"', NULL),
  >   ('wfr_failed_1', 'ship', 'run', 2, 'failed', 3, 3, 0, NULL, 'timeout'),
  >   ('wfr_parked_comp', 'charge', 'run', 1, 'completed', 1, 1, 1, '\"ch_02\"', NULL);
  > INSERT INTO workflow_events (run_id, event_name, payload_json)
  > VALUES ('wfr_parked_comp', 'approval', '{\"approved\":true}');
  > "

3. Verify workflow:list filtering and invalid status exit code 2:

  $ camavel workflow:list --status failed --database-url "$DB_URL" --json > list_failed.json
  $ camavel workflow:list --status bogus --database-url "$DB_URL" --json > list_bad_status.json 2>/dev/null
  [2]
  $ python3 -c '
  > import json
  > ok = json.load(open("list_failed.json"))
  > bad = json.load(open("list_bad_status.json"))
  > assert ok["ok"] is True and ok["data"]["count"] == 1
  > assert ok["data"]["runs"][0]["id"] == "wfr_failed_1"
  > assert ok["data"]["runs"][0]["correlationId"] == "corr-1"
  > assert bad["ok"] is False and bad["errors"][0]["code"] == "invalid_workflow_status"
  > print("list_filter_ok")
  > '
  list_filter_ok

4. Verify workflow:inspect JSON payload and not-found exit code 1:

  $ camavel workflow:inspect wfr_failed_1 --database-url "$DB_URL" --json > inspect_ok.json
  $ camavel workflow:inspect wfr_missing --database-url "$DB_URL" --json > inspect_missing.json 2>/dev/null
  [1]
  $ python3 -c '
  > import json
  > d = json.load(open("inspect_ok.json"))
  > nf = json.load(open("inspect_missing.json"))
  > assert d["schemaVersion"] == 1 and d["ok"] is True and d["command"] == "workflow:inspect"
  > assert d["data"]["run"]["id"] == "wfr_failed_1"
  > assert d["data"]["run"]["input"]["nested"][0]["password"] == "[REDACTED]"
  > assert "sample-private-value" not in json.dumps(d)
  > assert len(d["data"]["steps"]) == 2
  > assert d["data"]["steps"][0]["stepKey"] == "charge" and d["data"]["steps"][0]["status"] == "completed"
  > assert d["data"]["steps"][1]["stepKey"] == "ship" and d["data"]["steps"][1]["status"] == "failed"
  > assert nf["ok"] is False and nf["errors"][0]["code"] == "workflow_run_not_found"
  > print("inspect_ok")
  > '
  inspect_ok

5. Verify workflow:retry preserves memoized completed steps and resets failed step + enqueues tick job:

  $ camavel workflow:retry wfr_parked_comp --database-url "$DB_URL" --json > retry_not_failed.json 2>/dev/null
  [1]
  $ camavel workflow:retry wfr_failed_1 --database-url "$DB_URL" --json > retry_ok.json
  $ python3 -c '
  > import json
  > nf = json.load(open("retry_not_failed.json"))
  > ok = json.load(open("retry_ok.json"))
  > assert nf["ok"] is False and nf["errors"][0]["code"] == "workflow_run_not_failed"
  > assert ok["ok"] is True and ok["data"]["previousStatus"] == "failed" and ok["data"]["status"] == "running"
  > assert ok["data"]["tickJobId"] is not None
  > print("retry_ok")
  > '
  retry_ok
  $ sqlite3 "$PWD/workflow_cli.sqlite3" "SELECT step_key, status, attempts, output_json FROM workflow_steps WHERE run_id = 'wfr_failed_1' ORDER BY sequence_no ASC;"
  charge|completed|1|"ch_01"
  ship|running|0|

6. Verify workflow:cancel triggers compensating when compensatable steps exist and cancelled immediately when none exist:

  $ camavel workflow:cancel wfr_parked_comp --reason "ops_abort" --database-url "$DB_URL" --json > cancel_comp.json
  $ camavel workflow:cancel wfr_parked_plain --database-url "$DB_URL" --json > cancel_plain.json
  $ camavel workflow:cancel wfr_parked_plain --database-url "$DB_URL" --json > cancel_again.json 2>/dev/null
  [1]
  $ python3 -c '
  > import json
  > c1 = json.load(open("cancel_comp.json"))
  > c2 = json.load(open("cancel_plain.json"))
  > c3 = json.load(open("cancel_again.json"))
  > assert c1["ok"] is True and c1["data"]["status"] == "compensating" and c1["data"]["tickJobId"] is not None
  > assert c2["ok"] is True and c2["data"]["status"] == "cancelled" and c2["data"]["tickJobId"] is None
  > assert c3["ok"] is False and c3["errors"][0]["code"] == "workflow_run_already_terminal"
  > print("cancel_ok")
  > '
  cancel_ok
