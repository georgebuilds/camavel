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
- **`Planned`:** Explicitly scheduled for a dedicated upcoming release, with the supported pattern to use today listed in the table.

## Protocol and client capability matrix

| Capability ID | Protocol feature and headers | Status | Server OCaml API | Vue 3 and Melange API | Golden fixtures |
| --- | --- | --- | --- | --- | --- |
| `html-json-script-boot` | HTML5 root view with `<div id="app"></div>`, escaped `<script type="application/json" data-page="app">`, server-side `<head>` nodes, dynamic `lang`, and `body_class` | `Supported` | `Camavel_inertia.render ?lang ?body_class ?head`, `Config.make ?default_head ?default_lang`, `Root_view.render`, `escape_json_for_script` | `createInertiaApp`; `Camavel_inertia_melange.App.mount` | `PV3-01A`, `PV3-01B`, `PV3-01C` |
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
| `deferred-and-merged-props` | `deferredProps` post-mount fetch groups, `mergeProps` / `prependProps` / `deepMergeProps`, `matchPropsOn`, and `scrollProps` | `Supported` | `Camavel_inertia.Prop.{always,optional,defer,merge,deep_merge,scroll}`, `render ?props` | Vue `<Deferred>`, `router.reload({ reset })`; Melange `Deferred.make`, `Router.reload`, `Page.*_props_raw` | `PV3-10A`, `PV3-10B`, `PV3-10C`, `PV3-10D` |
| `history-encryption` | Browser `history.state` WebCrypto payload encryption (`encryptHistory` and `clearHistory`) | `Supported` | `Config.make ?encrypt_history`, `render ?encrypt_history ?clear_history`, `mark_clear_history`, `clear_history_on_logout` | Automatic WebCrypto history encryption in `@inertiajs/core`; Melange `Page.encrypt_history_raw`, `clear_history_raw` | `PV3-11A`, `PV3-11B`, `PV3-11C`, `PV3-11D` |
| `precognition-live-validation` | Real-time field validation via `Precognition: true`, `Precognition-Validate-Only`, and `Precognition-Success: true` | `Supported` | `Camavel_inertia.Precognition`, `Camavel.Form_request.precognition_or_run_{raw,contract}` | `laravel-precognition` in `@inertiajs/vue3`; Melange `use_precognition_form` | `PV3-09A`, `PV3-09B`, `PV3-09C`, `PV3-09D` |
| `node-ssr-sidecar` | Opt-in JavaScript DOM pre-rendering through an external Node.js SSR daemon (`createServer`) with bounded timeout and client fallback | `Supported` | `Camavel_inertia.Ssr`, `Config.make ?ssr`, `Root_view.ssr_payload` | Optional `starter/resources/js/ssr.ts` (`npm run build:ssr`, `createSSRApp` hydration) | `PV3-12A`, `PV3-12B`, `PV3-12C`, `PV3-12D` |
| `typescript-react-starter` | Dedicated `.tsx` TypeScript and `@inertiajs/react` scaffold alongside Vue 3 and `--melange` | `Supported` | `Camavel_inertia.render`, `Camavel_http.Contract_ts` (`?target:React`), `camavel new --react` | `starter-react/` (`@inertiajs/react@3.11.0`, `usePatchForm.ts`, `Posts/Edit.tsx`, `routes.ts`) | `PV3-01A`, `PV3-07A`, `PV3-07D` |

## Typed partial reloads, deferred props, Precognition, and history encryption

On the OCaml server, pass typed `Camavel_inertia.Prop.t` wrappers via `~props` to `Camavel_inertia.render` for deferred groups, shallow/deep merges, and infinite scroll metadata, enable history encryption globally or per response, and route live form validation probes through `Camavel.Form_request.precognition_or_run_raw` so write callbacks do not run on `Precognition: true` requests:

```ocaml check
let render_posts_dashboard ~(config : Camavel_inertia.Config.t)
    ~(session : Camavel_http.Session.t) ~(req : Camavel_http.Request.t)
    ~(load_metrics : unit -> Yojson.Safe.t) ~(load_feed : unit -> Yojson.Safe.t)
    (props : Starter_shared.Posts_contract.posts_index_props) :
    Camavel_http.Response.t =
  let spec =
    Camavel_inertia.Page.make ~component:"Posts/Index"
      ~props:Starter_shared.Posts_contract.posts_index_props
  in
  Camavel_inertia.render ~config ~session ~req ~title:"Posts"
    ~encrypt_history:true
    ~props:
      [
        ("metrics", Camavel_inertia.Prop.defer ~group:"analytics" load_metrics);
        ("feed", Camavel_inertia.Prop.merge ~match_on:[ "id" ] load_feed);
      ]
    spec props

let validate_or_create_post ~(session : Camavel_http.Session.t)
    ~(req : Camavel_http.Request.t)
    ~(persist : string -> Camavel_http.Response.t) : Camavel_http.Response.t =
  Camavel.Form_request.precognition_or_run_raw ~session
    ~fallback_url:"/posts/create" ~req
    ~validate:(fun raw ->
      Result.bind
        (Camavel.Form_request.Raw_input.field_opt raw "title")
        (Camavel.Validation.trimmed_non_empty ~field:"title"))
    ~on_submit:persist ()
```

On the Vue 3 client, trigger partial reloads and reset merged props with `router.reload`, or scope mutation errors with `errorBag`:

```ts check
import { router } from '@inertiajs/vue3'
import { routes } from '@/generated/routes'
import type { PostId } from '@/generated/scalars'

export function reloadAuditLog(): void {
  router.reload({
    only: ['auditLog'],
  })
}

export function resetMergedFeed(): void {
  router.reload({
    only: ['feed'],
    reset: ['feed'],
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

On the Melange + `reason-react` client, render deferred groups with `Camavel_inertia_melange.Deferred` and reset merged collections with `Camavel_inertia_melange.Router.reload`:

```mlx check
let render_deferred_analytics ~(views : int) () =
  let open Camavel_inertia_melange in
  <Deferred
    data=[ "metrics" ]
    fallback=(<span>(React.string "Loading analytics...")</span>)>
    <section>
      <span>(React.string ("Views: " ^ string_of_int views))</span>
      <button
        type_="button"
        onClick=(fun _ -> Router.reload ~only:[ "feed" ] ~reset:[ "feed" ] ())>
        (React.string "Reset feed")
      </button>
    </section>
  </Deferred>
```

## Optional Node.js SSR sidecar and runtime boundary

Node.js SSR is strictly opt-in (`?ssr:None` by default). Production OCaml deployments do not require Node.js when SSR is disabled, and zero sockets open. When an application configures `CAMAVEL_INERTIA_SSR_URL` (validated loopback `http://127.0.0.1:<port>/render`, `http://localhost:<port>/render`, `http://[::1]:<port>/render`, or `unix:///abs/path.sock`), `Camavel_inertia.Ssr` enforces a bounded `250 ms` Eio timeout, a `2 MiB` response limit, and an atomic circuit breaker (`Closed`, `Open`, `Half_open`). It strips any sidecar-emitted `data-page` script, validates the single root `<div id="app">`, and delegates `<script type="application/json" data-page="app">` emission exclusively to `Camavel_html.preescaped_json_script`. If the sidecar times out, crashes, or returns malformed markup, `Camavel_inertia.render` falls back cleanly to client-rendered `200 OK` HTML. If a recovery probe is cancelled, the next eligible render can probe again.

All three starter frontends (`starter/` for Vue 3, `starter-react/` for TypeScript React, and `starter-melange/` for Melange + React) share the same client-agnostic `Camavel_inertia` protocol surface.

## Verifying wire conformance locally

Run the server OCaml fixture runner, the Melange fixture round-trip suite, and the cross-runtime verifier against `@inertiajs/core@3.11.0` and this matrix:

```bash
dune runtest packages/camavel_inertia packages/camavel_inertia_melange
node scripts/verify-inertia-fixtures.mjs --selftest --json
node scripts/verify-inertia-fixtures.mjs --json
```

See [Frontend, Inertia, and views](/v0.1/guide/frontend-and-views) for setup walkthroughs, [Inertia v3 and `Camavel_html` parity](/v0.1/concepts/frontend-paths) for architectural invariants, and [Roadmap and status](/v0.1/reference/roadmap) for release milestones.
