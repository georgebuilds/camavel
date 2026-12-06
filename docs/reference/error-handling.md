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
| `401 Unauthorized` | Unauthenticated request on `Auth.Authenticated` route | Redirect to login route or `401` response | JSON `401` |
| `403 Forbidden` | Unverified account on `Auth.Verified` route or failed policy check | `403 Forbidden` response | JSON `{"error":"forbidden"}` |
| `404 Not Found` | Unmatched route or missing database entity | `404 Not Found` response | JSON `{"error":"not_found"}` |
| `409 Conflict` | Inertia asset version mismatch (`X-Inertia-Version`) or optimistic `version` conflict | `409` + `X-Inertia-Location` for asset reload; `303` with `version` error bag for stale post edits | HTMX `409` partial swap with conflict banner |
| `413 Content Too Large` | Request body exceeds `MAX_BODY_BYTES` or handler `~max_bytes` | Streaming reader aborts early with `413` | `413 Content Too Large` |
| `419` | Missing or invalid CSRF token, or `Origin` mismatch (`Camavel_http.Csrf`) | `419` JSON `{"error":"invalid_csrf_token"}` | `419` response |
| `422 Unprocessable Entity` | Validation failure (`Field_errors.t`) or unique-constraint conflict | `Inertia.redirect_with_errors` scoped under `X-Inertia-Error-Bag` | `422` HTML fragment (HTMX) or JSON field errors (API) |
| `500 Internal Server Error` | Unhandled server exception or `camavel dev` compile error | In `camavel dev`, live HTML/JSON diagnostic overlay subscribed to `/_dev/events` | Generic `500` in production without secret leakage |

## Database transaction and constraint errors (`Camavel_db`)

- `Tx.savepoint_on_unique` translates PostgreSQL `SQLSTATE 23505` (`Unique_violation`) and SQLite unique constraint messages into typed domain errors without leaving PostgreSQL transactions in `25P02`.
- `Tx_closed`, `Tx_concurrent_use`, and `Nested_pool_checkout` raise immediately as programming-error exceptions in development and tests to catch leaked handles or nested pool checkouts early.

## Startup configuration errors (`Camavel.Config.Boot_error`)

`Camavel.Config.load` never throws mid-boot on the first missing variable. It accumulates every missing or invalid `.env` and process variable into `Boot_error.t`, formats a human-readable list or `schemaVersion: 1` JSON object, redacts `APP_KEY` and `DATABASE_URL` credentials, and exits with code `3`.
