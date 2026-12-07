---
name: env-and-tx
description: Use when writing direct-style Eio handlers, Executor_pool password hashing, applicative validation, database transactions, transactional mail queuing, or compensating storage cleanup.
---

# Env and Transactions

## Direct-style capabilities (`Camavel.Env`)
- Read runtime capabilities (`clock`, `fs`, `net`, `executor_pool`, `db`, `sessions`, `mail`, `storage`, `local_cache`, `cache`, `rate_limiter`, `telemetry`, `shutdown`) directly from `Camavel.Env.t`.
- Propagate request correlation IDs and W3C `traceparent` headers automatically through `Camavel_db.Trace_context` (`Eio.Fiber.key`): `Camavel.Telemetry.http_middleware` binds incoming headers, `Camavel_db.Jobs.enqueue` embeds `"_camavel_meta"`, `Jobs.decode_payload` strips `"_camavel_meta"` before upcasters and `decode_json`, and `Camavel.Telemetry.worker_around_handler` restores the originating `correlationId` and `traceId` in background workers.
- Emit structured single-line NDJSON logs via `Camavel.Telemetry.Log` (scrubbed recursively by `Camavel.Telemetry.Redactor`), attach lock-free W3C span exporters via `Camavel.Telemetry.Hooks`, and inspect pool saturation and queue lag via `Camavel.Telemetry.Metrics`.
- Distinguish process-local L1 memory (`env.local_cache`, `Camavel.Cache.Process_local`) from multi-instance shared SQL cache (`env.cache`, `Camavel.Cache.Shared_multi_instance`), use `Camavel.Cache.Typed` with `Camavel_shared.Contract.t` for self-healing schema evolution, and rely on built-in `Single_flight` fiber coalescing on `remember`.
- Attach distributed HTTP throttling via `Camavel_http.Rate_limit` over `env.rate_limiter` using `Key_by.ip` or `Key_by.user_or_ip` (CIDR-verified through `Trusted_proxy`), and register recurring maintenance tasks in `Starter_app.Console.Schedule_kernel` with `Camavel.Schedule.Task.without_overlapping`.
- Do not introduce custom monad stacks for controllers or domain logic; return `('a, 'err) result` values directly in Eio fibers.
- Offload CPU-bound Argon2id hashing and verification to `env.executor_pool` (`Camavel.Auth.Password.hash ~pool:env.executor_pool` and `verify_user_or_dummy`) strictly outside open database transactions so neither the accept loop nor a database connection stalls.
- Accumulate all input validation errors in one pass with `Camavel.Validation.Syntax` (`let+` and `and+`) and decode JSON or HTML form bodies with `Camavel.Form_request`.
- Register managed startup and teardown hooks with `Camavel.Application.with_resource` so resources clean up in LIFO order on shutdown.

## Single-connection transactions (`Camavel_db.Tx`)
- Execute multi-statement writes inside `Camavel_db.Tx.transaction env.db` so one checked-out connection owns the transaction end to end.
- Wrap tentative unique writes in `Camavel.Validation.savepoint_on_unique_field` (backed by `Camavel_db.Tx.savepoint_on_unique`) so PostgreSQL `23505` and SQLite unique violations translate into `Field_errors.t` without poisoning outer transactions with `25P02`.
- Keep outbound HTTP requests, synchronous mail delivery, and object-storage writes outside `Tx.t`. `Camavel.Mail.send_now` checks `Camavel_db.Tx.is_active_in_fiber ()` and rejects calls inside an active transaction with `Error \`Mail_io_inside_transaction`.
- Enqueue durable background jobs and typed mailables atomically on the active transaction with `Camavel_db.Jobs.enqueue tx` and `Camavel.Mail.queue tx`; rolled-back transactions leave zero queued rows.
- Orchestrate crash-safe multi-step workflows with `Camavel.Workflow` (`Workflow.define`, `Workflow.Step.run`, slot-free `Step.sleep` and `Step.wait_event`, reverse-order `~compensate` sagas, and atomic `Workflow.start tx` / `Workflow.signal tx` / `Workflow.cancel tx`) after opting into `0010_create_workflows` and calling `Workflow.Registry.register_on_jobs_registry`.
- Define payload schema upgrades inline on `Camavel_db.Jobs.spec` via `upcasters : (int * Camavel_db.Jobs.upcaster) list` (or `Camavel_db.Jobs.make_spec`), and run concurrent lease-fenced background workers via `Camavel_db.Worker` (`Camavel_db.Pg_listener` uses one dedicated `libpq` `LISTEN camavel_jobs` socket isolated from `Pool.t`; pass `--no-listen` behind transaction-mode poolers).
- When promoting an uploaded blob before a transaction, run compensating `env.storage.delete` cleanup outside `Tx.t` wrapped in `Eio.Cancel.protect` whenever the transaction fails or cancels.

```ocaml
let hash_and_queue_welcome (env : Camavel.Env.t)
    ~(user_id : Starter_shared.Ids.User_id.t) ~(email : string)
    ~(password : Starter_app.Domain.Password_plain.t) =
  match
    Camavel.Auth.Password.hash ~pool:env.executor_pool
      (Starter_app.Domain.Password_plain.expose_for_hashing password)
  with
  | Error _ as err -> err
  | Ok encoded_hash ->
      let _in_tx : bool = Camavel_db.Tx.is_active_in_fiber () in
      Camavel_db.Tx.transaction env.db (fun tx ->
          let payload : Starter_app.Mail.Welcome_mail.payload =
            { user_id; recipient_email = email; display_name = None }
          in
          let job_id =
            Camavel.Mail.queue tx Starter_app.Mail.Welcome_mail.mailable payload
          in
          Ok (encoded_hash, job_id))

let promote_with_compensation (env : Camavel.Env.t)
    (staged : Camavel_http.Multipart.staged_file)
    (record_in_tx : Camavel_db.Tx.t -> Camavel.Storage.Key.t -> ('a, 'e) result)
    =
  match Camavel.Storage.store_staged env.storage ~namespace:"attachments" staged
  with
  | Error err -> Error (`Storage err)
  | Ok (key, _meta) -> (
      let cleanup () =
        Eio.Cancel.protect (fun () ->
            ignore (env.storage.delete ~key:(Camavel.Storage.Key.to_string key)))
      in
      try
        match
          Camavel_db.Tx.transaction env.db (fun tx -> record_in_tx tx key)
        with
        | Ok _ as ok -> ok
        | Error err ->
            cleanup ();
            Error (`Domain err)
      with exn ->
        cleanup ();
        raise exn)
let build_starter_worker_config (env : Camavel.Env.t)
    (dialect : Camavel_db.Dialect.t) =
  let _delay : float =
    Camavel_db.Jobs.compute_backoff_s
      (Camavel_db.Jobs.Exponential { base_s = 1.0; max_s = 60.0; jitter = true })
      ~attempt:2
  in
  Camavel_db.Worker.default_config ~queues:[ "default"; "mail" ] ~concurrency:4
    ~around_handler:(Camavel.Telemetry.worker_around_handler env.telemetry)
    ~on_job_event:(Camavel.Telemetry.worker_on_job_event env.telemetry)
    dialect

let define_order_workflow () =
  Camavel.Workflow.define ~name:"orders.confirm" ~version:1
    ~input:Camavel.Workflow.Codec.string ~output:Camavel.Workflow.Codec.string
    ~run:(fun ctx order_id ->
      Camavel.Workflow.Step.run ctx ~name:"reserve"
        ~codec:Camavel.Workflow.Codec.string
        ~compensate:(fun _ -> Ok ())
        (fun () -> Ok ("res-" ^ order_id)))
    ()
```

## Verification
- Run `dune runtest` to verify Executor_pool Argon2id offload, savepoint unique translation, transactional `Mail.queue`, durable `Camavel_db.Worker` execution, and compensating upload rollback across SQLite 3 and PostgreSQL 16.
