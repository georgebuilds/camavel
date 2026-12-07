---
title: Inertia v3 compatibility
description: "Audited Inertia v3 protocol compatibility matrix across Camavel_inertia, Vue 3, TypeScript React, and Melange + React, backed by golden wire fixtures."
---

# Inertia v3 compatibility

`Camavel_inertia` implements the Inertia v3 server wire protocol without coupling your OCaml server to a specific JavaScript UI framework. This reference classifies all nineteen Inertia v3 protocol and client capabilities across all three shipped starter frontends, linking every `Supported` claim directly to executable golden wire fixtures in `packages/camavel_inertia/test/fixtures/protocol_v3/`.

## Audited upstream adapters

| Adapter package | Pinned version | Starter surface |
| --- | --- | --- |
| `@inertiajs/core` | `3.11.0` | Shared Inertia v3 client protocol runtime and `$bigint` JSON parser |
| `@inertiajs/vue3` | `3.11.0` | Default `starter/` (Vue 3 + TypeScript + `Contract_ts`) |
| `@inertiajs/react` | `3.11.0` | Optional `starter-react/` (`camavel new --react` + `Contract_ts --target react`) and `starter-melange/` (`camavel new --melange` + `Camavel_inertia_melange`) |

## Capability tiers

- **`Supported`:** Implemented, documented, and backed by one or more deterministic `PV3-*` golden wire fixtures verified on the OCaml server (`test_protocol_v3_fixtures.ml`), in Node 22 against `@inertiajs/core@3.11.0` (`scripts/verify-inertia-fixtures.mjs`), and in Melange (`test_protocol_v3_melange.ml`).
- **`Experimental`:** Available in `0.1.x` for early adopters and covered by unit tests, with client ergonomic details still settling before `1.0`.
- **`Planned`:** Explicitly outside `v0.1` scope and scheduled for the post-0.1 roadmap. Each planned row lists the supported `v0.1` pattern to use today.

## Protocol and client capability matrix

| Capability ID | Protocol feature and headers | Status | Server OCaml API | Vue 3 and Melange API | Golden fixtures |
| --- | --- | --- | --- | --- | --- |
| `html-json-script-boot` | HTML5 root view with `<div id="app"></div>` and escaped `<script type="application/json" data-page="app">` | `Supported` | `Camavel_inertia.render`, `Root_view.render`, `escape_json_for_script` | `createInertiaApp`; `Camavel_inertia_melange.App.mount` | `PV3-01A`, `PV3-01B`, `PV3-01C` |
| `xhr-json-visit` | `X-Inertia: true` JSON page responses and `Vary: X-Inertia` cache separation | `Supported` | `Camavel_inertia.is_inertia_request`, `render` | `router.visit`, `<Link>`; `Router.visit`, `Link.make` | `PV3-02A`, `PV3-08A` |
| `shared-props-manifest` | Per-request shared props and top-level `sharedProps: string[]` key manifest | `Supported` | `Config.make ~shared_props`, `render ?shared` | `usePage().props`; `Page.decode_shared` | `PV3-02A`, `PV3-02C` |
| `top-level-flash` | Top-level `page.flash` one-time session notifications excluded from `page.props` | `Supported` | `Camavel_http.Session.put_flash_message`, `Camavel_inertia.render` | `usePage().flash`; `Page.flash_string` | `PV3-02B`, `PV3-02C` |
| `asset-version-409` | `X-Inertia-Version` mismatch detection on `GET` returning `409 Conflict` and `X-Inertia-Location` | `Supported` | `Vite.resolve`, `Config.asset_version`, `check_version` | Automatic full-document reload in `@inertiajs/core` | `PV3-03A`, `PV3-03B`, `PV3-08D` |
| `external-location-redirect` | External or cross-app redirect (`409` with `X-Inertia-Location` on XHR; `302` with `Location` on browser navigation) | `Supported` | `Camavel_inertia.location` | Automatic `window.location` redirect in `@inertiajs/core` | `PV3-03C`, `PV3-03D` |
| `redirect-303-coercion` | `303 See Other` status enforcement after `PUT`, `PATCH`, `DELETE`, and `QUERY` (`302` on `GET` and `POST`) | `Supported` | `Camavel_inertia.redirect`, `redirect_to` | `useForm().patch` / `delete`; `Form.patch`, `Form.delete` | `PV3-04A`, `PV3-04B` |
| `partial-reloads-lazy` | `X-Inertia-Partial-Component`, `Partial-Data`, `Partial-Except`, `X-Inertia-Reset`, and on-demand `~lazy_props` | `Supported` | `Camavel_inertia.render ?lazy_props` | `router.reload({ only, except })`; `Router.get ?only`, `Link ?only` | `PV3-05A`, `PV3-05B`, `PV3-05C`, `PV3-05D`, `PV3-08B`, `PV3-08C` |
| `scoped-error-bags` | Default and named `X-Inertia-Error-Bag` validation bags with same-origin `Referer` redirect defense | `Supported` | `error_bag_of_request`, `redirect_with_errors` | `useForm` `errorBag`; `use_form ?error_bag`, `Page.errors ?bag` | `PV3-04C`, `PV3-04D`, `PV3-06A`, `PV3-06B`, `PV3-06C` |
| `bigint-preservation` | Lossless 64-bit integers (`bigIntegers: true`, `preserveBigIntegers: true`, `{"$bigint": "..."}`, and decimal string IDs) | `Supported` | `Contract.int64_bigint`, `Ids.Make_int64_id`, `Camavel_inertia.render` | Native JS `bigint` revival; `Contract_melange.decode` | `PV3-07A`, `PV3-07B`, `PV3-07C` |
| `tri-state-patch-forms` | 3-state `Patch.t` partial update payloads (`Keep` omitted, `Clear` as `null`, `Set v` encoded) | `Supported` | `Camavel_shared.Patch.t`, `Contract.Obj.patch_field`, `Contract_yojson.decode` | Generated `Patch<T>` in Vue `usePatchForm`; `Camavel_inertia_melange.use_form` | `PV3-07D`, `PV3-07E` |
| `multipart-streaming-uploads` | Streaming `multipart/form-data` file uploads with Inertia redirect and scoped error bag feedback | `Supported` | `Camavel_http.Multipart`, `Camavel.Storage`, `redirect_with_errors` | Vue `useForm` `File`; `Router.post_multipart` and `Form_data.t` | `PV3-06B` |
| `vite-react-refresh-preamble` | Opt-in `@vitejs/plugin-react` `/@react-refresh` HMR script preamble in dev mode | `Experimental` | `Camavel_inertia.Config.make ?react_refresh`, `Root_view.render` | `starter-melange` Vite 6 dev server | Experimental in `0.1.x` (covered by `test_camavel_inertia`) |
| `async-prefetch-and-progress` | Client hover and mount link prefetching and custom progress bar configuration | `Experimental` | Standard `GET` `Camavel_inertia.render` responses | Vue `<Link prefetch>`; Melange `Link` prefetch bindings settling | Experimental in `0.1.x` |
| `deferred-and-merged-props` | `deferredProps` post-mount fetch groups, `mergeProps` / `deepMergeProps`, and `scrollProps` | `Planned` | Post-0.1 roadmap; use `render ?lazy_props` today | Use explicit `router.reload({ only })` or HTMX fragments today | Post-0.1 roadmap |
| `history-encryption` | Browser `history.state` WebCrypto payload encryption (`encryptHistory` and `clearHistory`) | `Planned` | Post-0.1 roadmap; rely on server `Session.t` and `Secret.t` | Omit sensitive secrets from client page props | Post-0.1 roadmap |
| `precognition-live-validation` | Real-time field validation via `Precognition: true` and `Precognition-Validate-Only` headers | `Planned` | Post-0.1 roadmap; validate via `Camavel.Validation` on submit | Submit via `useForm` / `use_form` or a typed JSON endpoint | Post-0.1 roadmap |
| `node-ssr-sidecar` | JavaScript DOM pre-rendering through an external Node.js SSR daemon (`createServer`) | `Planned` | Post-0.1 optional sidecar; `Camavel_html` renders pure-OCaml SSR today | Pair `Camavel_html` public pages with Inertia workspaces in one router | Post-0.1 roadmap |
| `typescript-react-starter` | Dedicated `.tsx` TypeScript and `@inertiajs/react` scaffold alongside Vue 3 and `--melange` | `Supported` | `Camavel_inertia.render`, `Camavel_http.Contract_ts` (`?target:React`), `camavel new --react` | `starter-react/` (`@inertiajs/react@3.11.0`, `usePatchForm.ts`, `Posts/Edit.tsx`, `routes.ts`) | `PV3-01A`, `PV3-07A`, `PV3-07D` |

## Typed partial reloads and named error bags

On the OCaml server, pass `~lazy_props` to `Camavel_inertia.render` so expensive datasets run only when a partial reload explicitly requests them via `X-Inertia-Partial-Data` or `X-Inertia-Reset` and does not exclude them via `X-Inertia-Partial-Except`. Validation failures store field messages in `Session.t` scoped by `X-Inertia-Error-Bag` and redirect safely back to a verified same-origin `Referer` (coercing `PUT`, `PATCH`, `DELETE`, and `QUERY` to `303 See Other`):

```ocaml check
let render_post_edit ~(config : Camavel_inertia.Config.t)
    ~(session : Camavel_http.Session.t) ~(req : Camavel_http.Request.t)
    ~(load_audit_log : unit -> Yojson.Safe.t)
    (props : Starter_shared.Posts_contract.posts_edit_props) :
    Camavel_http.Response.t =
  let spec =
    Camavel_inertia.Page.make ~component:"Posts/Edit"
      ~props:Starter_shared.Posts_contract.posts_edit_props
  in
  Camavel_inertia.render ~config ~session ~req ~title:"Edit post"
    ~lazy_props:[ ("auditLog", load_audit_log) ]
    spec props

let fail_post_edit ~(session : Camavel_http.Session.t)
    ~(req : Camavel_http.Request.t) ~(post_id : Starter_shared.Ids.Post_id.t)
    (errors : (string * string list) list) : Camavel_http.Response.t =
  let fallback =
    Camavel_shared.Route.url Starter_shared.Web_paths.posts_edit post_id
  in
  Camavel_inertia.redirect_with_errors ~session ~req ~fallback errors
```

On the Vue 3 client, trigger a partial reload with `router.reload` and scope mutation errors with `errorBag`:

```ts check
import { router } from '@inertiajs/vue3'
import { routes } from '@/generated/routes'
import type { PostId } from '@/generated/scalars'

export function reloadAuditLog(): void {
  router.reload({
    only: ['auditLog'],
  })
}

export function patchPostTitle(postId: PostId, title: string, version: number): void {
  router.patch(
    routes.postsUpdate(postId),
    { title, version },
    {
      errorBag: 'postEdit',
      preserveScroll: true,
    },
  )
}
```

On the TypeScript React client (`camavel new --react`), `@inertiajs/react` uses the same generated `routes.ts` helpers and `errorBag` protocol:

```tsx check
import { router } from '@inertiajs/react'
import { routes } from '@/generated/routes'
import type { PostId } from '@/generated/scalars'

export function ReloadAuditButton({ postId }: { postId: PostId }) {
  const reload = () => router.reload({ only: ['auditLog'] })
  const save = () =>
    router.patch(
      routes.postsUpdate(postId),
      { version: 1 },
      { errorBag: 'postEdit', preserveScroll: true },
    )
  return (
    <div>
      <button type="button" onClick={reload}>Reload audit log</button>
      <button type="button" onClick={save}>Save version</button>
    </div>
  )
}
```

## Post-0.1 boundaries and recommended patterns

Four Inertia v3 capabilities are intentionally outside the current protocol core so the server runtime remains small, deterministic, and free of a mandatory JavaScript runtime in production:

- **Deferred and merged props (`deferredProps`, `mergeProps`, `deepMergeProps`, `scrollProps`):** `Camavel_inertia.render` does not emit post-mount deferred fetch groups or client array merge markers yet. Use `Camavel_inertia.render ?lazy_props` paired with explicit `router.reload({ only: ['auditLog'] })` calls or render incremental fragments with `Camavel_html` and HTMX.
- **Precognition live validation (`Precognition: true`, `Precognition-Validate-Only`):** `Camavel_inertia` does not negotiate mid-keystroke `204` Precognition probes yet. Validate on submission with `Camavel.Validation` and `Camavel_inertia.redirect_with_errors` (using named `X-Inertia-Error-Bag` headers when a page hosts multiple forms), or expose a typed `Contract.t` JSON validation endpoint.
- **Client history encryption (`encryptHistory`, `clearHistory`):** Camavel does not encrypt browser `history.state` blobs with WebCrypto yet. Keep credentials, tokens, and private configuration inside `HttpOnly` server sessions (`Camavel_http.Session.t`) and `Camavel.Config.Secret.t` rather than serializing them into page props.
- **Node.js SSR sidecar (`createServer`):** Camavel does not require a Node.js SSR daemon. Render public, SEO-sensitive routes directly in OCaml with zero-PPX `Camavel_html` alongside authenticated Inertia workspaces inside the same `Camavel_http.Router`.

## Verifying wire conformance locally

Run the server OCaml fixture runner, the Melange fixture round-trip suite, and the cross-runtime verifier against `@inertiajs/core@3.11.0` and this matrix:

```bash
dune runtest packages/camavel_inertia packages/camavel_inertia_melange
node scripts/verify-inertia-fixtures.mjs --selftest --json
node scripts/verify-inertia-fixtures.mjs --json
```

See [Frontend, Inertia, and views](/v0.1/guide/frontend-and-views) for setup walkthroughs, [Inertia v3 and `Camavel_html` parity](/v0.1/concepts/frontend-paths) for architectural invariants, and [Roadmap and status](/v0.1/reference/roadmap) for release milestones.
