---
name: routes-and-pages
description: Use when declaring access-indexed GADT routes, Inertia v3 + Vue 3 pages, or zero-PPX Camavel_html + HTMX views.
---

# Routes and Pages

## Access-indexed GADT routing (`Camavel_shared.Route`, `Camavel_http.Router`)
- Declare browser and API route descriptors in `shared/web_paths.ml` and `shared/api_paths.ml` using `Route.Auth.Public`, `Route.Auth.Authenticated`, or `Route.Auth.Verified`.
- Bind routes in `app/routes/web.ml` and `app/routes/api.ml` with `Router.public`, `Router.authenticated`, and `Router.verified`; the type system injects `Session.Principal.t` or `Verified_principal.t` statically and rejects access-level downgrades at compile time.
- Browser redirects store sanitized relative targets under `Router.Web.intended_url_session_key` (`"auth.intended_url"`) and reject protocol-relative or external URLs.
- Inspect the resolved route table with `camavel route:list --json`.

## Resource authorization and edge security (`Camavel.Gate`, `Trusted_proxy`, `Security`, `Error_boundary`)
- Express resource policies as pure synchronous OCaml functions returning `Camavel.Gate.decision` (`Post_policy`, `Attachment_policy`), scaffold new policies with `camavel make:policy <Name>`, and re-verify policies inside transactional services (`Services.Publishing_service`) so CLI tasks and background workers cannot bypass authorization.
- Configure reverse proxies via `TRUSTED_PROXIES` (`Camavel_http.Trusted_proxy`); forwarded headers are ignored when the socket peer is untrusted, and `Security.middleware` applies CSP, `nosniff`, `Referrer-Policy`, `X-Frame-Options`, conditional HSTS, body caps, and dev/test `Response_leak_guard`.
- Wrap HTTP handlers with `Camavel.Error_boundary.wrap` so production `500` responses and structured logs scrub `Secret.t`, `Database_url.t`, SQL text, and stack traces while preserving `Eio.Cancel.Cancelled`.

## Inertia v3 + Vue 3 pages (`Camavel_inertia`)
- Render typed `Inertia.Page.t` values from controllers; initial document loads emit `<script type="application/json" data-page="app">` with `bigIntegers`, `preserveBigIntegers`, top-level `flash`, `303` redirect coercion on mutating verbs, and `409` `X-Inertia-Location` on asset-version mismatch.
- Import generated URL builders from `resources/js/generated/routes.ts` inside Vue components instead of hard-coding route strings.

## Zero-PPX server HTML and HTMX (`Camavel_html`)
- Build escaped server HTML views with `Camavel_html` combinators, typed `a_route` / `form_route` helpers, and `Camavel_html.Hx.*` HTMX attributes.

```ocaml
let render_post_card_link (post_id : Starter_shared.Ids.Post_id.t) heading =
  let open Camavel_html in
  article
    [ class_ "post-card" ]
    [
      a_route
        ~attrs:
          [
            hx_get Starter_shared.Web_paths.html_posts_edit post_id;
            hx_target "#editor";
          ]
        Starter_shared.Web_paths.html_posts_edit post_id
        [ text heading ];
    ]
```

## Verification
- Run `camavel route:list --json`, `camavel contract:generate --check --json`, and `npm run typecheck && npm run build`.
