---
title: Errors and status codes
description: "HTTP status code mapping across Camavel_http, Camavel_inertia, Camavel_html, Camavel_db, and Camavel.Config startup errors."
---

# Errors and status codes

Camavel maps domain, validation, security, and transport errors into predictable HTTP status codes and structured JSON or Inertia responses.

## HTTP status code matrix

| Status | Trigger | Inertia v3 / Web behavior | API / HTMX behavior |
| --- | --- | --- | --- |
| `200 OK` | Successful read or partial HTMX update | Initial HTML `<script data-page="app">` or XHR JSON with `X-Inertia: true` | JSON DTO (`Contract_yojson`) or HTML partial fragment |
| `302 Found` | Redirect after `GET` or `POST` | Standard redirect with flash stored in session | `Location` header |
| `303 See Other` | Redirect after `PUT`, `PATCH`, `DELETE`, or `QUERY` | Coerced automatically by `Inertia.redirect` / `Inertia.redirect_with_errors` | `Location` header for full-page form fallback |
| `401 Unauthorized` | Unauthenticated request on `Auth.Authenticated` or `Auth.Verified` route | Redirect to `/login` (`302` / `303`, `Vary: X-Inertia`) with sanitized `auth.intended_url` on `GET` | JSON `401` `{"error":"unauthenticated","message":"Authentication required."}` |
| `403 Forbidden` | Unverified account on `Auth.Verified` route or `Camavel.Gate.Deny` | Escaped `403` verification prompt (`X-Camavel-Auth-Reason: email_unverified`) or forbidden page with `Vary: X-Inertia` | JSON `{"error":"email_unverified",...}` or `{"error":"forbidden","message":...}` |
| `404 Not Found` | Unmatched route or `Camavel_db.Error.Record_not_found` | Escaped `404 Not Found` HTML response | JSON `{"error":"not_found",...}` |
| `409 Conflict` | Inertia asset version mismatch (`X-Inertia-Version`) or optimistic `version` conflict | `409` + `X-Inertia-Location` for asset reload; `303` with `version` error bag for stale post edits | HTMX `409` partial swap with conflict banner |
| `413 Content Too Large` | Request body exceeds `MAX_BODY_BYTES` or route `~max_body_bytes` | Streaming reader aborts early with `413` and `Connection: close` | JSON `{"error":"payload_too_large","maxBytes":...}` with `Connection: close` |
| `419` | `Sec-Fetch-Site: cross-site`, `Origin` mismatch (including `"null"`), or missing/invalid CSRF token (`Camavel_http.Csrf`) | Escaped `419` HTML or Inertia JSON `{"error":"csrf_mismatch","reason":...}` | `419` JSON on session-authenticated mutating `/api/*` routes |
| `422 Unprocessable Entity` | Validation failure (`Field_errors.t`) or unique-constraint conflict | `Inertia.redirect_with_errors` scoped under `X-Inertia-Error-Bag` | `422` HTML fragment (HTMX) or JSON field errors (API) |
| `500 Internal Server Error` | Unhandled server exception (`Camavel.Error_boundary`) | Generic production `500` HTML/JSON carrying `X-Error-Id: err_<32-hex>` without stack traces, SQL, or secrets | Generic production `500` JSON `{"error":"internal_server_error","errorId":"err_..."}` with scrubbed server logs |

## Database transaction and constraint errors (`Camavel_db`)

- `Tx.savepoint_on_unique` translates PostgreSQL `SQLSTATE 23505` (`Unique_violation`) and SQLite unique constraint messages into typed domain errors without leaving PostgreSQL transactions in `25P02`.
- `Tx_closed`, `Tx_concurrent_use`, and `Nested_pool_checkout` raise immediately as programming-error exceptions in development and tests to catch leaked handles or nested pool checkouts early.

## Startup configuration errors (`Camavel.Config.Boot_error`)

`Camavel.Config.load` never throws mid-boot on the first missing variable. It accumulates every missing or invalid `.env` and process variable into `Boot_error.t`, formats a human-readable list or `schemaVersion: 1` JSON object, redacts `APP_KEY` and `DATABASE_URL` credentials, and exits with code `3`.
