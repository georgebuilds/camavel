---
name: routes-and-pages
description: Use when declaring access-indexed GADT routes, pure Gate policies, Form_request negotiation, Multipart streaming uploads, RFC 5987 downloads, Inertia v3 pages, or Camavel_html views.
---

# Routes and Pages

## Access-indexed GADT routing (`Camavel_shared.Route`, `Camavel_http.Router`)
- Declare browser and API route descriptors in `shared/web_paths.ml` and `shared/api_paths.ml` using `Route.Auth.Public`, `Route.Auth.Authenticated`, or `Route.Auth.Verified`.
- Bind routes in `app/routes/web.ml` and `app/routes/api.ml` with `Router.public`, `Router.authenticated`, and `Router.verified`; the type system injects `Session.Principal.t` or `Verified_principal.t` statically and rejects access-level downgrades at compile time.
- Browser redirects store sanitized relative targets under `Router.Web.intended_url_session_key` (`"auth.intended_url"`) and reject external or protocol-relative URLs.

```ocaml compile-fail
(* expect-error: Type Camavel_shared.Route.Auth.authenticated is not compatible with type Camavel_shared.Route.Auth.public *)
let _bad_mount =
  Camavel_http.Router.public Starter_shared.Web_paths.posts_edit
    (fun () _id _req -> Camavel_http.Response.empty Camavel_http.Status.ok)
```

## Pure policies, Form_request, and browser security (`Camavel.Gate`, `Trusted_proxy`, `Security`)
- Express resource policies as pure zero-I/O functions returning `Camavel.Gate.decision` (`Post_policy`, `Attachment_policy`), scaffold new policies with `camavel make:policy <Name>`, and re-verify policies inside `Services.Publishing_service` transactions so CLI tasks and background jobs cannot bypass ownership.
- Validate JSON and HTML forms with `Camavel.Form_request` (`invalid_response` and `conflict_response` negotiate Inertia `303` + `X-Inertia-Error-Bag`, HTMX `422`/`409` + `HX-Reswap: outerHTML`, and JSON API `422`/`409` automatically).
- Configure reverse proxies with `TRUSTED_PROXIES` (`Camavel_http.Trusted_proxy`); wrap handlers with `Camavel.Telemetry.http_middleware` (`X-Request-Id` and W3C `traceparent` propagation), `Camavel.Error_boundary.wrap` (production `500` scrubbing emitting `X-Error-Ref`, `X-Request-Id`, and `{"error":"internal_server_error","errorRef":"err_...","correlationId":"..."}`), `Security.middleware` (CSP, `nosniff`, `X-Frame-Options`, conditional HSTS, body caps), and `Camavel.Health.middleware` ahead of session loading.
- Export `Starter_shared.Api_paths.healthz` (`GET /healthz`) and `Starter_shared.Api_paths.readyz` (`GET /readyz`) so `camavel route:list` and `routes.ts` stay aligned; keep `/healthz` strictly free of database and session I/O, and let `/readyz` run bounded `Camavel_db.Pool.ping` (`SELECT 1`) while flipping immediately to `503 {"status":"draining"}` with `Connection: close` on `SIGTERM`.

## Streaming uploads and hardened downloads (`Multipart`, `Mime_sniff`, `Content_disposition`)
- Authorize `Attachment_policy.upload` before reading multipart bodies, stream with `Camavel_http.Multipart.parse_request` (512-byte magic-byte `Mime_sniff`, early `413` caps, `0o600` `.tmp/*.part` staging), and serve authorized downloads with `Camavel_http.Content_disposition.download_headers` (RFC 5987 `filename*=UTF-8''...`, `nosniff`, `Content-Security-Policy: sandbox`).

## Inertia v3 (Vue 3, TypeScript React, or Melange + `reason-react`) and `Camavel_html` + HTMX
- Render typed `Inertia.Page.t` values from the same server controllers regardless of frontend: Vue 3 SFCs (`starter/`) and TypeScript React `.tsx` pages (`starter-react/`, `camavel new <dir> --react`) import URL builders from `resources/js/generated/routes.ts`, while Melange + `reason-react` `.mlx` pages (`camavel new <dir> --melange`) call `Camavel_shared.Route.url` directly in OCaml and mount pages with `Camavel_inertia_melange.{App,Page,Link,Head,Dom_attrs,use_form}`.
- Enable Vite React Fast Refresh in development on TypeScript React (`entry_key:"resources/js/app.tsx"`) and Melange (`entry_key:"resources/js/app.js"`) apps via `Camavel_inertia.Config.make ~react_refresh:true ...`; the server omits the preamble in production manifests and when `react_refresh:false` on Vue 3 apps.
- Build escaped HTMX companion views with zero-PPX `Camavel_html` and `Hx.*`.
- Keep all server packages (`packages/camavel*`, `app/`) free of PPX preprocessing; isolate `mlx` and `reason-react-ppx` strictly inside `(modes melange)` frontend stanzas.

```tsx
import { Head, Link } from "@inertiajs/react";
import type { PostDto } from "@/generated/types";
import { routes } from "@/generated/routes";

export function PostHeader({ post }: { post: PostDto }) {
  return (
    <section className="cm-header-row">
      <Head title={post.title} />
      <Link href={routes.postsEdit(post.id)} data-testid="edit-link">
        Edit {post.title}
      </Link>
    </section>
  );
}
```

```mlx
let render_posts_header ~(title : string) ~(create_href : string) () =
  let open Camavel_inertia_melange in
  <section className="page-header">
    <Head title />
    <h1>(React.string title)</h1>
    <Link href=create_href testid="create-post-link">
      (React.string "New Post")
    </Link>
  </section>
```

```ocaml
let authorize_and_render_download_headers
    ~(verified : Camavel_http.Session.Verified_principal.t)
    ~(active_team : Starter_shared.Ids.Team_slug.t)
    (post : Starter_app.Domain.Posts.post) =
  let _auth : (unit, Camavel.Gate.Error.t) result =
    Camavel.Gate.authorize
      (Starter_app.Policies.Post_policy.publish ~verified ~active_team post)
  in
  Camavel_http.Content_disposition.download_headers ~filename:"report.pdf"
    ~mime_type:"application/pdf" ~byte_size:1024L
    ~sha256_hex:"e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
```

## Verification
- Run `camavel route:list --json`, `camavel contract:generate --check --json` (checks TypeScript drift on Vue 3 and React apps with auto-detected `--target vue|react`, or reports `melange_direct` on Melange apps), and `npm run build` (plus `npm run typecheck` on Vue 3 or React, or `dune build @melange` on Melange).
