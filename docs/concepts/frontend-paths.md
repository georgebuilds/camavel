---
title: Inertia v3 and Camavel_html parity
description: "How Vue 3 + Inertia v3 and zero-PPX Camavel_html + HTMX share one domain layer, CSRF pipeline, validation bag format, and 3-state Patch semantics."
---

# Inertia v3 and `Camavel_html` parity

Teams choosing between a client-rendered SPA and server-rendered hypermedia often end up maintaining two incompatible web frameworks. Camavel ships both `Camavel_inertia` (Inertia v3 + Vue 3 + Vite 6) and `Camavel_html` (zero-PPX HTML5 + HTMX 2) over the exact same backend architecture.

## Shared server invariants

Both frontend paths flow through identical backend modules:

- **Domain and models:** `starter/app/domain/posts.ml` and `starter/app/models/publishing.ml` do not know whether the caller renders JSON, Inertia props, or HTML fragments.
- **Access-indexed routes:** Both `/posts` (Inertia) and `/html/posts` (HTMX) live in `starter/shared/web_paths.ml` with identical `Auth.Authenticated` guarantees.
- **CSRF and Origin checks:** `Camavel_http.Csrf` validates both Inertia's `X-XSRF-TOKEN` header and `Camavel_html`'s `_csrf` hidden field / `Hx.csrf_header`.
- **3-state `Patch.t` updates:** `Edit.vue` uses `usePatchForm` (`keepField`, `clearField`, `setField`), while `Posts_html` uses `Camavel_html.Forms.patch_text_fieldset` and `Forms.parse_patch_mode` to produce the exact same `Keep | Clear | Set` value.
- **Optimistic `version` conflict handling:** Stale saves return structured field errors (`version`) in Inertia (`303` redirect with error bag) and HTMX (`409` partial swap or `303` redirect).

## Why `Camavel_html` avoids PPX preprocessors

During design benchmarks comparing zero-PPX combinators against JSX PPX syntax and `TyXML`:

- Zero-PPX `Camavel_html` adds **0** external opam packages (`Stdlib` + `Camavel_shared` + `Camavel_http` only).
- Warm compile latency is `80.9 ms` median with crisp 5-line `ocamlc` type errors instead of 64-line polymorphic-variant walls.
- Stock `ocaml-lsp-server` and `ocamlformat` work on every view file with full completion on `Camavel_html.Hx.*` and `Web_paths.*`.

## Single JSON script-escaper across surfaces

`Camavel_html.escape_json_for_script` is reused by `Camavel_inertia` to render `<script type="application/json" data-page="app">`, by `Camavel_html` for `hx-headers`, and by transactional HTML mailers, ensuring one audited escaping routine protects every surface.
