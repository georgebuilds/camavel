---
title: Package a reusable extension
description: "Compose reusable configuration decoders, LIFO Camavel.Application resources, and closure-record service drivers without global registries or cloud SDK bloat."
---

# Recipe: Package a reusable extension

Because Camavel represents application lifecycle and runtime services as plain OCaml records (`Camavel.Application.t`, `Camavel.Config.Source.t`, `Camavel.Storage.t`, `Camavel.Mail.t`, `Camavel.Cache.t`), packaging a reusable extension does not require global plugins or PPX magic.

## 1. Decode extension config applicatively

Reuse `Camavel.Config.Source.Syntax` (`let+` and `and+`) so extension configuration errors merge cleanly into the application's startup `Boot_error.t`:

```ocaml check
type webhook_config = {
  endpoint : string;
  signing_secret : Camavel.Secret.t;
}

let decode_webhook_config (src : Camavel.Config.Source.t) =
  let open Camavel.Config.Source.Syntax in
  let+ endpoint = Camavel.Config.Source.require_nonempty src ~key:"WEBHOOK_URL"
  and+ raw_secret =
    Camavel.Config.Source.require_nonempty src ~key:"WEBHOOK_SECRET"
  in
  let signing_secret =
    match Camavel.Secret.of_nonempty_token raw_secret with
    | Ok secret -> secret
    | Error `Empty -> assert false
  in
  { endpoint; signing_secret }

let wire_webhook_resource (cfg : webhook_config) (app : Camavel.Application.t) =
  Camavel.Application.with_resource ~label:("webhook:" ^ cfg.endpoint)
    ~acquire:(fun ~sw:_ -> cfg)
    ~release:(fun _ -> ())
    app
```

## 2. Isolate optional cloud SDKs in a separate Dune workspace

If your extension pulls in heavy third-party or cloud-specific packages, keep it in a separate `drivers/<name>/` directory with its own `dune-project` and workspace overlay (following `drivers/s3/` and `dune-workspace.s3`). Verify isolation with `scripts/audit-licenses.py`:

```bash
python3 scripts/audit-licenses.py --mode minimum --package camavel_cli --dune-dir . --json
```

## 3. Integrate with `Config.fingerprint`, `Jobs.Registry`, and explicit `.mli` cutoffs

- Include non-secret extension settings in deterministic diagnostics alongside `Camavel.Config.fingerprint` while keeping `Camavel.Secret.t` fields excluded and redacted.
- Register transactional background jobs and mailables with `Camavel_db.Jobs.Registry.t` (for example via `Camavel.Mail.Outbox.register`) so workers discover extension handlers without global mutable state.
- Expose a crisp `.mli` file for every public module so Dune preserves incremental `.cmi` compilation cutoffs for downstream apps.
