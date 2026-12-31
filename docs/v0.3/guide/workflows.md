---
title: Durable step workflows
description: "Build crash-safe multi-step workflows with Camavel.Workflow over SQLite 3 and PostgreSQL 16: typed Step.run memoization, slot-free Step.sleep and Step.wait_event parking, reverse-order saga compensation, and camavel workflow:* operator commands."
---

<script setup lang="ts">
import { withBase } from 'vitepress'
</script>

# Durable step workflows

`Camavel.Workflow` provides zero-PPX, transactional multi-step workflow orchestration built directly on top of `Camavel_db.Tx`, `Camavel_db.Jobs`, `Camavel_db.Worker`, and `Camavel_db.Trace_context`. Workflows run on your existing `camavel queue:work` workers with zero extra opam dependencies and zero separate workflow daemon.

## Opt-in SQL schema (`0010_create_workflows`)

Starter applications keep migrations `0001..0008` unchanged. When an application opts into durable workflows, copy the dual-dialect migration files from `packages/camavel_db/migrations/workflows/` (`0010_create_workflows.sql` and `0010_create_workflows.sqlite.sql`) into your application's `database/migrations/` directory and apply them with `camavel migrate`.

The opt-in schema creates three tables across both PostgreSQL 16 and SQLite 3 WAL:

- **`workflow_runs`:** Tracks run status (`running`, `waiting_sleep`, `waiting_event`, `compensating`, `completed`, `failed`, `cancelled`), idempotency uniqueness on `(workflow_name, idempotency_key)`, W3C trace correlation fields, wait deadlines, and cancellation requests.
- **`workflow_steps`:** Memoizes completed step outputs and compensation status keyed by `(run_id, step_key)` with monotonically assigned `sequence_no`.
- **`workflow_events`:** Buffers incoming external signals keyed by `(run_id, event_name)` with optional deduplication on `(run_id, event_name, idempotency_key)`.

Because `Camavel_db.Workflow_store.ensure_registered ()` is called lazily when you register workflows on a `Jobs.Registry.t`, applications that do not opt into `0010_create_workflows` keep passing `camavel db:check` without creating unused tables.

## Defining typed workflows, durable steps, and compensations

Compose codecs from `Camavel.Workflow.Codec` (or derive them directly from any `Camavel_shared.Contract.t` via `Codec.of_contract`), bind durable memoized steps with `Step.run`, park without occupying worker slots via `Step.sleep` and `Step.wait_event`, and attach reverse-order saga rollbacks with `~compensate`:

```ocaml check
open Camavel

type order_input = {
  order_id : string;
  amount_cents : int;
}

let order_input_codec : order_input Workflow.Codec.t =
  Workflow.Codec.make
    ~encode:(fun o ->
      `Assoc [ ("order_id", `String o.order_id); ("amount_cents", `Int o.amount_cents) ])
    ~decode:(function
      | `Assoc fields -> (
          match (List.assoc_opt "order_id" fields, List.assoc_opt "amount_cents" fields) with
          | Some (`String order_id), Some (`Int amount_cents) ->
              Ok { order_id; amount_cents }
          | _ -> Error "invalid order_input")
      | _ -> Error "expected JSON object")

let fulfill_order : (order_input, string) Workflow.spec =
  Workflow.define
    ~name:"orders.fulfill"
    ~version:1
    ~queue:"default"
    ~lease_s:30.0
    ~input:order_input_codec
    ~output:Workflow.Codec.string
    ~run:(fun ctx input ->
      let reservation_id =
        Workflow.Step.run ctx
          ~name:"reserve_inventory"
          ~codec:Workflow.Codec.string
          ~retry:Workflow.Retry.default
          ~compensate:(fun _res_id -> Ok ())
          (fun () -> Ok ("res-" ^ input.order_id))
      in
      let payment_id =
        Workflow.Step.run ctx
          ~name:"charge_payment"
          ~codec:Workflow.Codec.string
          ~retry:Workflow.Retry.once
          ~compensate:(fun _pay_id -> Ok ())
          (fun () -> Ok ("pay-" ^ reservation_id))
      in
      Workflow.Step.sleep ctx ~name:"grace_window" ~duration_s:30.0;
      match
        Workflow.Step.wait_event ctx
          ~name:"await_warehouse_confirm"
          ~event_name:"warehouse.confirmed"
          ~codec:Workflow.Codec.string
          ~timeout_s:3600.0
          ()
      with
      | Ok tracking -> payment_id ^ ":" ^ tracking
      | Error `Timed_out -> payment_id ^ ":timed_out")
    ()
```

### Crash recovery and deterministic replay

When a worker receives `SIGKILL` mid-step, the underlying `camavel.workflow.tick` job lease expires and a surviving worker claims the run:

1. Steps already committed to `workflow_steps` return their persisted `'a` value directly from `Step.run` without re-running the side-effect closure, while still re-binding their `~compensate` closure in memory.
2. The interrupted step resumes from its uncommitted point and advances to completion.
3. If a step exhausts its `Workflow.Retry.t` budget or `Workflow.cancel` is requested, the engine transitions the run into `compensating` and executes every completed step's `~compensate` handler in strict reverse completion order (`sequence_no DESC`), persisting `compensated_at` per step so a crash mid-compensation resumes without duplicating finished compensations.
4. An exception in the workflow body outside a step also fails the run immediately and compensates its completed steps. Errors from the workflow tables themselves, such as a lost database connection, retry the tick instead.
5. A worker that does not have the run's workflow version postpones the tick by 30 seconds, for up to a day, so that a worker with that version can take it during a rolling deployment.
6. `camavel workflow:retry` continues a failed run from its last completed step. If the run failed after its rollback had started, the retry finishes the rollback and does not run forward again.

## Atomic start, signals, cancellation, and worker registration

Start, signal, and cancel runs inside your existing `Camavel_db.Tx.transaction` blocks so workflow rows and domain writes commit or roll back together:

```ocaml check
open Camavel

let wire_and_start_order
    (env : Env.t)
    ~(jobs_registry : Camavel_db.Jobs.Registry.t)
    ~(spec : (string, string) Workflow.spec)
    ~(order_id : string) =
  let wf_registry = Workflow.Registry.create () in
  Workflow.Registry.register wf_registry spec;
  Workflow.Registry.register_on_jobs_registry
    ~jobs_registry
    ~workflow_registry:wf_registry
    ~clock:env.clock
    ();
  Camavel_db.Tx.transaction env.db (fun tx ->
    match Workflow.start tx spec ~idempotency_key:("order:" ^ order_id) order_id with
    | Ok (Workflow.Started run) | Ok (Workflow.Already_started run) -> Ok run.id
    | Error msg -> Error msg)

let deliver_warehouse_signal (env : Env.t) ~(run_id : string) ~(tracking : string) =
  Camavel_db.Tx.transaction env.db (fun tx ->
    Workflow.signal tx
      ~run_id
      ~event_name:"warehouse.confirmed"
      ~idempotency_key:("tracking:" ^ tracking)
      ~codec:Workflow.Codec.string
      tracking)
```

Calling `Workflow.start` twice with the same `(spec.name, idempotency_key)` uses `Camavel_db.Tx.savepoint_on_unique` to return `Ok (Already_started existing)` without poisoning the enclosing transaction or enqueueing a duplicate tick job. Incoming `Workflow.signal` calls before `Step.wait_event` parks are buffered in `workflow_events` and claimed immediately when the workflow reaches that step.

## Operator CLI (`camavel workflow:*`)

Inspect, retry, and cancel durable workflow runs from the CLI with standard `--json` envelopes and automatic secret redaction on step payloads:

```bash
# List recent workflow runs filtered by status or workflow name
camavel workflow:list --status waiting_event --limit 25 --json

# Inspect full step history, sequence order, compensation timestamps, and events
camavel workflow:inspect wf_01J... --json

# Re-enqueue a failed workflow run for another execution pass
camavel workflow:retry wf_01J... --json

# Request graceful cancellation and reverse-order saga compensation
camavel workflow:cancel wf_01J... --reason "operator_abort" --json
```

Browse the full module signatures in the <a :href="withBase('/api/camavel/Camavel/Workflow/index.html')" target="_self"><code>Camavel.Workflow</code> API reference</a> and <a :href="withBase('/api/camavel_db/Camavel_db/Workflow_store/index.html')" target="_self"><code>Camavel_db.Workflow_store</code> API reference</a>.
