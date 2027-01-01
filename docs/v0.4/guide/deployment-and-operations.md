---
title: Deployment and operations
description: "Package Camavel into a stripped native ocamlopt 5.5.2 release container on Debian 13 as UID 10001, run production checks, and rehearse database upgrades."
---

# Deployment and operations

Local development with `camavel new` and `camavel dev` runs natively without Docker. When you ship to production, Camavel ships a three-phase native `ocamlopt` `Dockerfile`, a hardened `compose.prod.yaml` and `Caddyfile` stack, preflight configuration checks (`camavel config:check`), container-native HTTP probes (`camavel healthcheck`), and an automated chaos verification suite (`scripts/chaos-drill.py`).

## Three-phase native `ocamlopt` container (`Dockerfile`)

The production `Dockerfile` separates build-time toolchains from the runtime container across three isolated build phases:

1. **OCaml native builder (`ocaml/opam:debian-13-ocaml-5.5`).** Selects bundled opam `2.6.1` explicitly, updates the container's opam root, and installs the repository dependencies with `--locked`. OCaml remains at `5.5.2`. Generated standalone applications resolve published dependencies from their generated `.opam` manifests. The build strips both ELF binaries and retains the Argon2 dependency required by password authentication.
2. **Vite asset builder (`node:22-trixie-slim`).** Installs the npm lockfile and builds content-hashed bundles and `public/build/.vite/manifest.json`. Vue and TypeScript React also run `npm run typecheck`.
3. **Minimal non-root runtime (`debian:trixie-slim`, UID `10001:10001`).** Installs `ca-certificates`, `libargon2-1`, `libffi8`, `libpq5`, and `libsqlite3-0` plus their package dependencies. The final image checks both binaries for unresolved shared libraries and checks that the web binary loads `libargon2.so.1`.

Build the release image from the repository root. The generated standalone Dockerfiles require the application's Camavel package versions to be available in the builder's opam repository.

```bash
docker build -t camavel-app:release .
```

Optional S3, SMTP, Redis, OAuth, and TLS driver overlays remain excluded by default via the root `dune-workspace` (`(dirs :standard \ drivers)`). Pass `--build-arg DUNE_WORKSPACE=dune-workspace.drivers` (or `dune-workspace.tls` for TLS alone) only when your application opts into those packages.

CI exercises the release image under the production Compose stack with fresh volumes. The database health check waits for TCP connections before migrations start. Chromium registers an account, rejects an incorrect password, and signs in over HTTPS with persistent database sessions.

## PostgreSQL 16 to 19 backup and restore rehearsal

The production Compose default is PostgreSQL 16 with `pg_data` mounted at `/var/lib/postgresql/data`. PostgreSQL 19 is covered by integration CI. Its official image uses a volume mounted at `/var/lib/postgresql` and stores the cluster under `/var/lib/postgresql/19/docker`.

Run the rehearsal from a Camavel checkout with Docker and the native CLI built:

```bash
opam exec -- dune build packages/camavel_cli/bin/main.exe starter/bin/main.exe
opam exec -- bash scripts/rehearse-postgres-upgrade.sh
```

The script migrates an isolated 16 cluster, seeds account and session rows, dumps the database, and restores it in a single transaction on a newly initialized 19 volume. It checks that the 19 image rejects the old cluster and that a truncated archive and a schema conflict both fail without leaving a partial restore. The valid restore passes `migrate:check-drift` and `db:check`, and the restored rows persist after a container replacement. The script also restarts the original 16 cluster and confirms its data is intact.

For your own migration rehearsal, provision a fresh 19 volume with the parent mount, restore the required roles and database settings, and validate extensions and representative application data. Pause writers before taking the final backup. Preserve the stopped 16 cluster for rollback and keep its volume attached only to PostgreSQL 16. If 19 has accepted writes, plan reconciliation before restarting 16. [PostgreSQL major-version upgrade policy](https://www.postgresql.org/support/versioning/)

## Pre-cutover verification (`camavel config:check` and `Config_check`)

Run `camavel config:check --env production --json` before container replacement and as the first step of the one-shot `migrate` init container. Backed by `Camavel.Config_check`, it evaluates `Camavel.Config.decode` alongside seven production readiness checks and exits with code `3` on any failure without echoing raw secret bytes or database passwords:

1. **`app_key_entropy` (`APP_KEY`):** Decodes at least 32 bytes via `Camavel.Secret.decode_app_key`, rejects known documentation and starter placeholders via SHA-256 + `Eqaf.equal`, and requires at least `16` distinct bytes and Shannon entropy `>= 3.5` bits/byte.
2. **`app_url_https` (`APP_URL`, `APP_SECURE_COOKIES` / `SECURE_COOKIES`):** Requires an `https://` origin free of userinfo, query, or fragment, rejects loopback hosts (`localhost`, `127.0.0.1`, `0.0.0.0`, `::1`) unless `CAMAVEL_ALLOW_LOCAL_HTTPS=true`, and requires secure session cookies.
3. **`database_url_postgres` (`DATABASE_URL`):** Requires PostgreSQL (`postgresql://...`) unless `CAMAVEL_ALLOW_SQLITE_IN_PRODUCTION=true` (which emits a warning).
4. **`vite_manifest_present` (`PUBLIC_DIR`):** Rejects `CAMAVEL_VITE_ORIGIN` in production, resolves `build/.vite/manifest.json` (or `build/manifest.json`), and confirms every referenced JS and CSS file exists with size `> 0`.
5. **`trusted_proxies_cidr` (`TRUSTED_PROXIES`):** Requires bounded reverse-proxy CIDRs on TCP listeners (unless `CAMAVEL_DIRECT_HTTP_EDGE=true` or direct in-app TLS is configured with `TLS_CERT_PATH` and `TLS_KEY_PATH`) and rejects `0.0.0.0/0`, `::/0`, IPv4 prefixes `< /8`, and IPv6 prefixes `< /16`.
6. **`production_drivers_and_probes` (`SESSION_DRIVER`, `MAIL_DRIVER`, `CAMAVEL_ENABLE_CHAOS_PROBES`):** Rejects `SESSION_DRIVER=memory`, rejects `MAIL_DRIVER=capture` unless `CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION=true`, validates credentials for opted-in HTTP mail or S3 drivers, and fails if `CAMAVEL_ENABLE_CHAOS_PROBES=true` without `--allow-chaos-probes`.
7. **`tls_certificate_preflight` (`TLS_CERT_PATH`, `TLS_KEY_PATH`, `TLS_SNI_MAP`, `--tls-min-days`):** Skips cleanly when neither `TLS_CERT_PATH` nor `TLS_KEY_PATH` is set (reverse-proxy deployments). When configured, uses zero-dependency pure-OCaml PEM/ASN.1 DER parsing (`Camavel.Tls_pem_check`) to verify readability, leaf certificate validity window against `--tls-min-days` (default `14`), and exact RSA, EC, or Ed25519 public-key parity between each certificate and private key without linking TLS or OpenSSL into core packages.

```ocaml check
let verify_key_quality (raw_key : string) =
  let item =
    Camavel.Config_check.check_app_key_entropy ~raw_app_key:(Some raw_key)
  in
  let bits = Camavel.Config_check.shannon_entropy_bits_per_byte raw_key in
  (item.status = Camavel.Config_check.Pass, item.code, bits)
```

## Container-native probes and `CAMAVEL_APP_BIN` `Unix.execve`

Slim runtime images do not install `curl` or `wget`, and they do not carry `dune` or `_build/`:

- **Built-in HTTP probes (`camavel healthcheck`):** The image probes `/healthz` and Compose uses `/readyz` for the web service. Compose tracks process status for migrations, queue workers, and the scheduler, which do not listen for HTTP probes. Exit codes are `0` on HTTP `200`, `1` on non-`200` (such as `503` while draining), `2` on malformed flags or URLs, and `4` on connection refusal or timeout.
- **Direct PID 1 signal delivery (`CAMAVEL_APP_BIN`):** When `camavel queue:work` or `camavel schedule:work` runs inside a container, `Camavel_cli.App_introspect` resolves `CAMAVEL_APP_BIN` (falling back to `./bin/main.exe` and `/usr/local/bin/camavel-web`) and replaces the CLI process image via `Unix.execve`. Container `SIGTERM` and `SIGKILL` signals therefore reach the Eio runtime directly without an intermediate wrapper process.

## Optional in-app pure-OCaml TLS (`camavel_driver_tls`)

Reverse-proxy TLS termination (Caddy, nginx, or a cloud load balancer) remains the default recommendation for most production deployments. When you need proxy-free HTTPS inside the Camavel binary, opt into the isolated MIT driver `camavel_driver_tls` (`drivers/tls/`, built via `dune-workspace.tls` or `dune-workspace.drivers`).

`camavel_driver_tls` uses pure-OCaml OCaml-TLS (`tls-eio`, `tls`, `x509`, `ca-certs`, `mirage-crypto-pk`) with zero OpenSSL dependency and integrates directly with `Camavel_http.Server.serve_socket` through its TLS-agnostic `?upgrade_connection` seam:

- **Hardened protocol floor:** Enforces TLS 1.3 and TLS 1.2 with strictly curated AEAD forward-secret ciphers (`Tls_config.allowed_ciphers`) and ALPN `http/1.1`, rejecting TLS 1.0, TLS 1.1, CBC suites, RC4, 3DES, and static RSA key exchange.
- **Direct-TLS HTTPS awareness:** Upgraded connections set `Camavel_http.Request.is_secure = true`, so `Camavel_http.Trusted_proxy.resolve` and `effective_scheme` report `Https` without proxy headers, automatically emitting `Strict-Transport-Security` (HSTS) and `Secure` cookies while keeping `TRUSTED_PROXIES` empty.
- **SNI multi-cert routing and atomic `SIGHUP` hot-reload:** `Cert_reloader` installs an async-signal-safe `SIGHUP` self-pipe listener that swaps the live `Tls.Config.server` atomically via `Atomic.t`. If a rotated PEM file is malformed, expired, or key-mismatched, the reloader logs an error and preserves the previously loaded valid bundle with zero dropped handshakes.
- **Optional HTTP `308` redirect:** Pass `?redirect_http_port:80` and `?redirect_canonical_host:"app.example.com"` to `Camavel_driver_tls.Server.serve` to redirect cleartext requests with `308 Permanent Redirect` while validating the `Host` header against CR/LF and injection attempts (`400 Bad Request` on invalid hosts). Without a canonical host, the server accepts only DNS names covered by an active default or SNI certificate, including matching wildcard names. Reloading certificates updates this check.

```ocaml
let serve_with_in_app_tls ~sw ~env ~http_config ~tls_config ~stop handler =
  Camavel_driver_tls.Server.serve
    ~sw
    ~env
    ~http_config
    ~tls_config
    ~bind:(Camavel_http.Server.Tcp { host = "0.0.0.0"; port = 443 })
    ~redirect_http_port:80
    ~redirect_canonical_host:"app.example.com"
    ~reload_on_sighup:true
    ~stop
    handler
```

Core `Camavel_http` remains completely TLS-agnostic; you can verify direct-TLS HTTPS scheme recognition and zero-dependency PEM preflight directly in unit tests:

```ocaml check
let verify_direct_tls_https_scheme () =
  let req =
    Camavel_http.Request.make_test ~is_secure:true Camavel_http.Method.GET "/"
  in
  let resolved =
    Camavel_http.Trusted_proxy.resolve Camavel_http.Trusted_proxy.none req
  in
  resolved.scheme = Camavel_http.Trusted_proxy.Https
```

### Post-quantum key exchange

Camavel's TLS driver does not support ML-KEM yet. To offer hybrid post-quantum key exchange, put your app behind a proxy that supports X25519MLKEM768. The proxy uses it when the visitor's browser supports it too.

This helps protect traffic recorded today from being decrypted by a future quantum computer. It covers the connection between the browser and the proxy. It does not change your certificate, sign-in or signed data.

To check a site, run this with OpenSSL 3.5 or later:

```bash
openssl s_client -connect example.com:443 -servername example.com \
  -groups X25519MLKEM768 </dev/null 2>&1 | grep "Negotiated TLS1.3 group"
```

A site that supports it prints `Negotiated TLS1.3 group: X25519MLKEM768`.

### Outbound HTTP/1.1 client (`Camavel_http.Client`) and system TLS (`Camavel_driver_tls.https_wrapper`)

Use `Camavel_http.Client` for outbound HTTP/1.1 requests (`request`, `get`, `head`, `delete`, `post_json`, `put_json`, `patch_json`, `post_form`, and `post_multipart`) with per-request Eio timeout deadlines, streaming response body byte ceilings (`max_response_bytes`), and automatic `Secret.t` token redaction across all error values. When a client has a `base_url`, it sends its default credentials (`bearer_token`, `basic_auth`, `secret_headers`, and default `Authorization`, `Proxy-Authorization`, and `Cookie` headers) only to the scheme, host, and port of that URL. Pass credentials on the individual request when you call another origin. A client without a `base_url` sends its defaults with every request.

Because `camavel_http` stays free of TLS dependencies, `https://` requests fail closed with `Https_not_configured` unless you pass a caller-supplied `?https` wrapper. `Camavel_driver_tls.https_wrapper ()` constructs a hardened TLS 1.2/1.3 `tls-eio` + `ca-certs` wrapper backed by the operating system trust store (or custom PEM anchors via `Camavel_driver_tls.Client_tls.of_ca_pem` / `of_ca_file`) that plugs directly into `Camavel_http.Client.make ~https`, `Camavel_driver_s3.S3_driver.make ~https`, `Camavel_driver_smtp.Http_mail_driver.make ~https`, and `Camavel_driver_oauth.Oauth_client.create ~https`:

```ocaml
let build_outbound_clients ~net ~clock ~s3_config ~mail_config =
  let https = Result.get_ok (Camavel_driver_tls.https_wrapper ()) in
  let http =
    Camavel_http.Client.make ~net ~clock ~https ~timeout_s:15.0
      ~max_response_bytes:(2 * 1024 * 1024) ()
  in
  let s3 =
    Camavel_driver_s3.S3_driver.make ~config:s3_config ~net ~fs ~clock ~https ()
  in
  let mail =
    Camavel_driver_smtp.Http_mail_driver.make ~config:mail_config ~net ~clock
      ~https ()
  in
  (http, s3, mail)
```

In unit tests, `Camavel_http.Client.Fake` stubs outbound requests deterministically without touching the network while still enforcing URL validation, response byte caps, deadlines, and `Secret.t` redaction:

```ocaml check
let verify_fake_http_client () =
  let token = Result.get_ok (Camavel.Secret.of_nonempty_token "sk_test_1234") in
  let fake =
    Camavel_http.Client.Fake.make ~base_url:"https://api.example.test/v1"
      ~bearer_token:token ()
  in
  Camavel_http.Client.Fake.stub_json fake ~meth:Camavel_http.Method.POST
    ~url_exact:"https://api.example.test/v1/sessions"
    (`Assoc [ ("id", `String "cs_test_1") ]);
  let client = Camavel_http.Client.Fake.client fake in
  match
    Camavel_http.Client.post_form client "/sessions" [ ("mode", "payment") ]
  with
  | Ok resp -> Camavel_http.Client.is_success resp
  | Error _ -> false
```

Run `camavel config:check --env production --tls-min-days 14 --json` before deployment or certificate rotation to validate PEM integrity, key-to-certificate parity, and remaining validity days.

## Two-phase `SIGTERM` drain and Caddy routing

`Camavel_http.Server` decouples readiness withdrawal from socket closure:

1. When `SIGTERM` arrives, `Camavel.Shutdown.is_draining` flips to `true` immediately, causing `GET /readyz` to return `503 Service Unavailable` with `{"status":"draining","draining":true}` and `Connection: close`.
2. Socket accept remains open for `SHUTDOWN_READINESS_GRACE_SECONDS` (also configurable via `CAMAVEL_READINESS_DRAIN_SECONDS`, set to `1.5` seconds in `compose.prod.yaml` against Caddy's `500 ms` active `/readyz` health check), and every HTTP response emitted during that grace window carries `Connection: close` so Caddy retires pooled HTTP/1.1 keep-alive connections without reset errors.
3. After the grace window ends, `Eio.Net.run_server` stops accepting new sockets, drains active handlers for up to `SHUTDOWN_DRAIN_SECONDS`, and drains `Camavel_db.Pool`.

When a client disconnects mid-request on a bodyless HTTP request, `Camavel_http.Server` cancels the request fiber promptly so `Camavel_db.Tx.transaction` marks the slot poisoned, disconnects the backend socket, and prevents `idle in transaction` leaks in PostgreSQL.

## Automated chaos and cutover drills (`scripts/chaos-drill.py`)

`scripts/chaos-drill.py` uses only the Python 3.11+ standard library and allocates isolated Docker Compose project names, subnets, and ephemeral localhost ports, tearing down all resources in a `finally` block:

```bash
# Offline unit selftest (no Docker required)
python3 scripts/chaos-drill.py --selftest

# Full live container drill suite against camavel-app:release
python3 scripts/chaos-drill.py --scenario all --image camavel-app:release --skip-build --json
```

The four scenarios verify:

- **`rolling-drain`:** Drives `>= 1,000` concurrent HTTP/1.1 keep-alive HTTPS requests across 16 clients through Caddy while sequentially draining `web_blue` and `web_green` with `SIGTERM`, asserting zero dropped or non-2xx responses, `/readyz` `503` transition in `<= 200 ms`, and exit code `0`.
- **`worker-sigkill`:** Sends `SIGKILL` to an active `camavel queue:work` container mid-job (with opt-in `CAMAVEL_ENABLE_CHAOS_PROBES=true`), confirms lease protection prior to expiry, and proves a surviving worker claims the expired lease and completes the post transition once (`status = 'published'`, `version = 2`, `0` remaining or failed jobs).
- **`migrate-race`:** Races two concurrent `camavel migrate --json` containers against a fresh PostgreSQL 16 database while holding advisory lock `1819436652`, confirms lock contention in `pg_locks`, verifies all eight migrations apply cleanly once, and passes `camavel migrate:check-drift --json`.
- **`mid-query-cancel`:** Aborts 8 concurrent slow transactional `GET /_chaos/pg-sleep?ms=3000` HTTPS connections at `150 ms`, confirming `pg_stat_activity` returns to `0` `idle in transaction` sessions within `1.5 s` and subsequent `/readyz` and `GET /api/posts` calls return `200`.

## Production incident diagnosis (`errorRef` and `correlationId`)

In `APP_ENV=production`, `Camavel.Error_boundary.wrap` returns strictly opaque `500` responses across HTML, JSON, and `X-Inertia` clients carrying `X-Error-Ref: err_<32-hex>`, `X-Request-Id`, and `Cache-Control: no-store, private`. Client bodies never include secrets, SQL statements, exception names, or stack frames, while server NDJSON logs (`LOG_FORMAT=json`) scrub secret literals to `<REDACTED>` and retain the full OCaml module, file, line, and `correlationId` timeline.

Follow this under-two-minute triage runbook when a user or monitor reports an `errorRef`:

1. **Locate the exception event by `errorRef`:** Filter your NDJSON log stream for the client-visible `errorRef` token (`err_...`) and read `correlationId`, `fields.path`, `fields.detail`, and `fields.backtrace` on the `http.unhandled_exception` record.
2. **Join preceding database and worker activity by `correlationId`:** Filter the same log stream on `correlationId` (with `LOG_LEVEL=debug` enabled during targeted incident capture when SQL query timings are needed) to inspect every `db.query.completed` transaction step leading up to the exception.
3. **Separate process liveness from database readiness:** Confirm `GET /healthz` continues returning `200 OK` while `GET /readyz` reports `503 Service Unavailable` (`"status": "db_unhealthy"`) during database connectivity faults, and verify `/readyz` returns to `200 OK` (`"status": "ok"`) once connectivity recovers.
4. **Verify end-to-end leak isolation and automated correlation:** Run the scripted production incident drill locally against a native release binary (verifying `camavel config:check --env production` rejects unflagged chaos probes with exit code `3`, accepts `--allow-chaos-probes` with exit code `0`, and correlates `errorRef` + `correlationId` in seconds):

```bash
python3 scripts/run-pilot-suite.py --mode prod-drill --diagnosis-max-seconds 120 --json
```

Every new project scaffolded with `camavel new` includes standalone `Dockerfile`, `.dockerignore`, `compose.prod.yaml`, `Caddyfile`, and `.env.production.example` templates. `compose.prod.yaml` separates `camavel_edge` (`caddy` and `web` for `TRUSTED_PROXIES`), `camavel_db_net` (`internal: true`, isolating `postgres`, `migrate`, `web`, `worker`, and `scheduler`), and `camavel_egress` (outbound NAT for `web` and `worker` to reach external SMTP, HTTPS APIs, and S3 without exposing PostgreSQL). For a complete step-by-step stack walkthrough, see the [Production Caddy and Docker cookbook](/v0.4/cookbook/production-caddy-docker).
