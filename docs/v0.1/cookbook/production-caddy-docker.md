---
title: Production Caddy and Docker stack
description: "Deploy a Camavel application behind Caddy 2.9 with automatic TLS, immutable hashed Vite asset caching, blocked manifest metadata, read-only non-root containers, and PostgreSQL 16."
---

# Production Caddy and Docker stack

This recipe walks through running a Camavel application with the bundled `Dockerfile`, `Caddyfile`, `compose.prod.yaml`, and `.env.production.example` files scaffolded by `camavel new`.

## 1. Prepare production environment secrets

Copy `.env.production.example` to `.env.prod` and generate a high-entropy 256-bit `APP_KEY` and PostgreSQL password:

```bash
cp .env.production.example .env.prod
printf 'APP_KEY=base64:%s\n' "$(openssl rand -base64 32)"
```

Set `APP_URL` to your public `https://` origin, set `CADDY_SITE_ADDRESS` to your domain name, and set `CADDY_TLS_CONFIG` to your ACME contact email (or keep `localhost` and `internal` with `CAMAVEL_ALLOW_LOCAL_HTTPS=true` for local staging verification).

## 2. Build the minimal release image

```bash
docker build -t camavel-app:release .
```

Verify non-root execution (`uid=10001`), resolved shared libraries, and version metadata:

```bash
docker run --rm --entrypoint /bin/sh camavel-app:release -ec '
  test "$(id -u)" = "10001"
  ldd /usr/local/bin/camavel-web /usr/local/bin/camavel
  /usr/local/bin/camavel version --json
'
```

## 3. Understand the six-service Compose topology

`compose.prod.yaml` isolates traffic across three Docker bridge networks:

- **`camavel_edge` (`172.28.0.0/24`):** Connects only `caddy` and `web` so `TRUSTED_PROXIES=172.28.0.0/24` matches Caddy's exact bridge subnet and ignores spoofed `X-Forwarded-*` headers from untrusted peers (including `worker`).
- **`camavel_db_net` (`internal: true`):** Connects `postgres`, `migrate`, `web`, `worker`, and `scheduler` with no outbound internet routing and no external host port bindings, keeping PostgreSQL strictly isolated from public ingress and external egress.
- **`camavel_egress` (bridge with outbound NAT):** Connects `web` and `worker` without `internal: true` so background mail and job workers (`camavel queue:work --queue default,mail`) and web handlers can open outbound TCP and TLS connections to external SMTP relays, Resend/Postmark HTTPS APIs, payment gateways, or S3 object storage without exposing PostgreSQL or widening `camavel_edge`.

All application containers (`migrate`, `web`, `worker`, `scheduler`) run with `user: "10001:10001"`, `read_only: true`, `cap_drop: [ALL]`, `no-new-privileges:true`, and a bounded `noexec,nosuid` `/tmp` tmpfs mount.

## 4. Additive Vite asset sync and manifest protection

During startup, the one-shot `migrate` container:

1. Copies hashed Vite bundles additively (`cp -a /srv/camavel/public/. /var/www/public/`) into the shared `public_assets` volume so clients referencing previous chunk hashes during a rolling deploy continue to receive `200 OK`.
2. Runs `/usr/local/bin/camavel config:check --env production` to block cutover on weak keys, non-HTTPS URLs, SQLite URLs, missing manifests, or overly broad proxy CIDRs.
3. Applies pending SQL migrations under PostgreSQL advisory lock `1819436652` (`camavel migrate --lock-timeout-ms 30000`) and verifies catalog parity (`camavel migrate:check-drift`).

Both `Caddyfile` and the OCaml application return `404 Not Found` for `/build/.vite/*` and `/build/manifest.json` while serving hashed `/build/*` files with `Cache-Control: public, max-age=31536000, immutable` and `X-Content-Type-Options: nosniff`.

## 5. Boot and verify the stack

```bash
docker compose --env-file .env.prod -f compose.prod.yaml up -d
docker compose --env-file .env.prod -f compose.prod.yaml ps
```

Confirm TLS termination, `Strict-Transport-Security`, immutable hashed asset caching, blocked manifest paths, and structured JSON logs with `correlationId`:

```bash
curl -kI https://localhost/readyz
curl -kI https://localhost/build/.vite/manifest.json
docker compose --env-file .env.prod -f compose.prod.yaml logs --tail=20 web
```

When tearing down an ephemeral staging stack, run `docker compose --env-file .env.prod -f compose.prod.yaml down -v`. See [Deployment and operations](/v0.1/guide/deployment-and-operations) for two-phase `SIGTERM` draining and `scripts/chaos-drill.py`.
