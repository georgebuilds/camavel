---
title: Errors and status codes
description: "Complete 400..500 content-negotiated HTTP status code and JSON envelope reference across Web, Inertia v3, HTMX 2, JSON API, Camavel_db, and Camavel.Config startup errors."
---

# Errors and status codes

Camavel maps domain, validation, authorization, upload, rate-limit, database, and transport errors into deterministic HTTP status codes and content-negotiated Web, Inertia v3, HTMX 2, and JSON API envelopes.

## HTTP status code matrix

| Status | Framework origin | Browser / Inertia v3 / HTMX 2 behavior | API JSON envelope (`/api/*` or `Accept: application/json`) |
| --- | --- | --- | --- |
| `200 OK` | Successful read or partial HTMX update | Initial HTML `<script type="application/json" data-page="app">` or XHR JSON with `X-Inertia: true` | JSON DTO (`Contract_yojson`) or HTML partial fragment |
| `302 Found` | Redirect after `GET` or `POST` | Standard redirect with single-hop session flash | `Location` header |
| `303 See Other` | Redirect after `PUT`, `PATCH`, `DELETE`, or `QUERY` | Coerced automatically by `Inertia.redirect` and `Inertia.redirect_with_errors` | `Location` header for full-page form fallback |
| `400 Bad Request` | Malformed JSON body or invalid `multipart/form-data` framing | Escaped `400` HTML error page or form summary | `{"error":"bad_request","message":"..."}` |
| `401 Unauthorized` | `Route.Auth.Authenticated` or `Auth.Verified` with anonymous session | `302` / `303` redirect to `/login` (`Vary: X-Inertia`) saving sanitized relative `auth.intended_url` on `GET` | `{"error":"unauthenticated","message":"Authentication required."}` |
| `403 Forbidden` | `Route.Auth.Verified` (unverified email) or `Camavel.Gate.Forbidden` | Escaped `403` verify-email prompt (`X-Camavel-Auth-Reason: email_unverified`) or forbidden page with `Cache-Control: no-store, private` | `{"error":"email_unverified","message":"..."}` or `{"error":"forbidden","message":"..."}` |
| `404 Not Found` | Unmatched route, `Camavel_db.Error.Record_not_found`, or `/_dev/mail` in `APP_ENV=production` | Escaped `404 Not Found` HTML document (zero disk reads on production `/_dev/mail`) | `{"error":"not_found","message":"..."}` |
| `408 Request Timeout` | `Camavel_http.Deadline.with_deadline` | Cancels request Eio switch (triggering protected `Tx.t` rollback) and returns `408` | `{"error":"request_timeout","message":"Request deadline exceeded."}` |
| `409 Conflict` | Inertia asset version mismatch (`X-Inertia-Version`) or stale optimistic `version` (`Form_request.conflict_response`) | Asset mismatch: `409` + `X-Inertia-Location`; stale `version`: Inertia `303` with `version` error bag + `flash.conflict`; HTMX: `409` + `HX-Reswap: outerHTML` | `{"error":"version_conflict","message":"...","resource":"post","id":"...","expectedVersion":1,"actualVersion":2,"latest":{...}}` |
| `413 Content Too Large` | Global `MAX_BODY_BYTES`, route `~max_body_bytes`, or `Multipart.is_payload_too_large` | Early stream cutoff, staged `.part` files unlinked, `413` with `Connection: close` | `{"error":"payload_too_large","message":"..."}` (`Connection: close`) |
| `419 Authentication Timeout` | `Camavel_http.Csrf.verify` (`Sec-Fetch-Site: cross-site`, `Origin` / `Referer` mismatch, or CSRF token mismatch) | Escaped `419` HTML or Inertia JSON error prompting CSRF refresh | `{"error":"csrf_mismatch","reason":"..."}` on session-authenticated mutating `/api/*` routes |
| `422 Unprocessable Entity` | `Camavel.Validation`, `savepoint_on_unique_field`, or `Mime_sniff` active/executable rejection | Inertia/Web: `303` / `302` redirect storing `Field_errors.t` under `X-Inertia-Error-Bag`; HTMX: `422` partial + `HX-Reswap: outerHTML` | `{"error":"validation_failed","fields":{"slug":["..."]},"firstErrors":{"slug":"..."}}` |
| `429 Too Many Requests` | `Camavel.Auth.Throttle` database rate bucket (`auth_rate_buckets`) | Redirect or HTMX `429` fragment with `Retry-After: <seconds>` | `{"error":"too_many_requests","scope":"login:acct","retryAfterSeconds":45}` + `Retry-After: 45` |
| `500 Internal Server Error` | Uncaught exception in `Camavel.Error_boundary.wrap` | Production: static generic `500` HTML displaying `errorRef` (`X-Error-Ref`) and `correlationId` (`X-Request-Id`) without SQL, stack traces, or secrets | Production: `{"error":"internal_server_error","errorRef":"err_...","correlationId":"..."}` with scrubbed NDJSON server logs carrying the captured backtrace |
| `503 Service Unavailable` | `Camavel.Health.readyz_response` (`GET` / `HEAD /readyz`) | Not a browser route; returns JSON with `Cache-Control: no-store, no-cache, must-revalidate` | `{"schemaVersion":1,"status":"draining","checks":{"shutdown":"draining","database":"skipped"}}` with `Connection: close` on `SIGTERM`, or `{"schemaVersion":1,"status":"db_unhealthy","checks":{"shutdown":"running","database":"unhealthy"}}` when `Pool.ping` fails or times out |

## Database transaction and constraint errors (`Camavel_db`)

- `Camavel.Validation.savepoint_on_unique_field` (backed by `Camavel_db.Tx.savepoint_on_unique`) translates PostgreSQL `SQLSTATE 23505` (`Unique_violation`) and SQLite unique constraint messages into `Field_errors.t` without leaving enclosing PostgreSQL transactions in `SQLSTATE 25P02`.
- `Tx_closed`, `Tx_concurrent_use`, and `Nested_pool_checkout` raise immediately as programming-error exceptions in development and tests to catch leaked handles or nested pool checkouts early.

## Startup configuration errors (`Camavel.Config.Boot_error`)

`Camavel.Config.load` never stops at the first missing variable. It accumulates every missing or invalid `.env` and process variable (including `APP_KEY`, `DATABASE_URL`, `TRUSTED_PROXIES`, `MAIL_FROM_ADDRESS`, and `CONTENT_SECURITY_POLICY`) into `Boot_error.t`, formats a human-readable list or `schemaVersion: 1` JSON object, redacts secrets and credentials, and exits with code `3`.
