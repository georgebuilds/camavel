---
title: Frontend, Inertia, and views
description: "Inertia v3 wire protocol with Vue 3 and Vite 6 alongside zero-PPX Camavel_html and Hx.* HTMX server-rendered views."
---

# Frontend, Inertia, and views

Camavel supports two first-class frontend paths that share the exact same domain layer, GADT routes, CSRF guards, and validation error bags:

1. **Inertia v3 + Vue 3 + Vite 6 (`Camavel_inertia`):** SPA navigation with typed TypeScript contracts generated from OCaml.
2. **Zero-PPX server HTML + HTMX 2 (`Camavel_html`):** Pure OCaml HTML5 combinators with automatic escaping and typed route/form helpers.

## Inertia v3 wire protocol (`Camavel_inertia`)

`Camavel_inertia` implements the Inertia v3 specification without coupling to a specific JavaScript framework:

- **Initial HTML payload:** Emits `<script type="application/json" data-page="app">` escaped via `Camavel_html.escape_json_for_script` (rewriting `</`, `<!--`, `U+2028`, and `U+2029` while keeping valid RFC 8259 JSON).
- **XHR visits:** Responds with `application/json`, `X-Inertia: true`, and `Vary: X-Inertia` when the request carries `X-Inertia: true`.
- **Redirect coercion:** `Inertia.redirect` and `Inertia.redirect_to` emit `303 See Other` for `PUT`, `PATCH`, `DELETE`, and `QUERY` requests so browsers follow redirects with `GET`, and `302 Found` for `GET` and `POST`.
- **Asset version conflicts:** `Inertia.check_version` returns `409 Conflict` with `X-Inertia-Location` when `X-Inertia-Version` does not match the current Vite manifest digest, triggering a clean full-page reload.
- **Top-level `flash` and error bags:** Flash messages live on top-level `flash` (kept out of browser history state on Back navigation), while validation errors honor `X-Inertia-Error-Bag`.
- **Opt-in `BigInt` revival:** Whenever `Contract.uses_bigint spec.props` is `true`, `Camavel_inertia.render` emits `"bigIntegers": true` and `"preserveBigIntegers": true` so `@inertiajs/vue3` revives `{"$bigint": "..."}` into native JavaScript `BigInt`.

## Vite 6 dev and production assets

`Camavel_inertia.Vite` resolves assets automatically:

- When `CAMAVEL_VITE_ORIGIN` is set (automatically injected by `camavel dev`), root shells load `@vite/client` and `resources/js/app.ts` directly from Vite HMR.
- In production, `Camavel_inertia.Vite` reads `public/build/.vite/manifest.json`, emits hashed CSS `<link>` and deferred `<script type="module">` tags, and hashes the manifest into `asset_version`.

## Zero-PPX server HTML and HTMX (`Camavel_html`)

`Camavel_html` depends only on `Stdlib`, `Camavel_shared`, and `Camavel_http`, does not use PPX preprocessors, and works out of the box with `ocaml-lsp-server` and `ocamlformat`:

- All `text` content and `attr` values are escaped automatically into a streaming `Buffer.t`.
- `a_route` and `form_route` accept typed `Camavel_shared.Route.t` descriptors; `form_route` inserts hidden `_csrf` and `_method` inputs automatically for `PUT`, `PATCH`, and `DELETE` routes.
- `unsafe_external_href` blocks `javascript:`, `data:`, and `vbscript:` URI schemes.
- `Camavel_html.Hx` provides typed `hx_get`, `hx_post`, `hx_patch`, `hx_delete`, `hx_target`, `hx_swap`, `csrf_header`, and `is_htmx_fragment` helpers.

```ocaml check
let render_post_row (post_id : Starter_shared.Ids.Post_id.t)
    (csrf : Camavel_http.Csrf.token) (post_title : string) =
  let open Camavel_html in
  article
    [ class_ "post-row" ]
    [
      h3 [] [ text post_title ];
      a_route
        ~attrs:
          [
            hx_get Starter_shared.Web_paths.html_posts_edit post_id;
            hx_target "#post-editor";
            Hx.csrf_header csrf;
          ]
        Starter_shared.Web_paths.html_posts_edit post_id
        [ text "Edit post" ];
    ]
```

## Choosing between Vue 3 + Inertia and `Camavel_html` + HTMX

Both paths are wired side-by-side in `starter/` (`/posts` for Inertia v3 + Vue 3 and `/html/posts` for `Camavel_html` + HTMX). You can use Inertia for rich interactive workspaces, `Camavel_html` for public pages, admin tools, and transactional emails, or combine both in one application.
