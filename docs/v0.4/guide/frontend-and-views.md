---
title: Frontend, Inertia, and views
description: "Inertia v3 wire protocol with Vue 3, TypeScript React (.tsx), or Melange + reason-react (.mlx) and Vite 8 alongside zero-PPX Camavel_html and Hx.* HTMX server-rendered views."
---

# Frontend, Inertia, and views

Camavel supports four first-class frontend paths that share the exact same domain layer, GADT routes, CSRF guards, and validation error bags:

1. **Inertia v3 + Vue 3 + Vite 8 (`Camavel_inertia` + `Contract_ts`):** SPA navigation with typed TypeScript contracts generated from OCaml (`starter/`, default).
2. **Inertia v3 + TypeScript React + Vite 8 (`Camavel_inertia` + `Contract_ts --target react`):** React 19 `.tsx` components using framework-agnostic generated `Patch<T>`, `types.ts`, and `routes.ts` paired with a typed `usePatchForm` hook over `@inertiajs/react` (`starter-react/`, `camavel new --react`).
3. **Inertia v3 + Melange + `reason-react` + Vite 8 (`Camavel_inertia` + `Camavel_inertia_melange`):** End-to-end OCaml `.mlx` components that decode `Camavel_shared.Contract.t` directly in the browser without TypeScript code generation (`starter-melange/`, `camavel new --melange`).
4. **Zero-PPX server HTML + HTMX 2 (`Camavel_html`):** Pure OCaml HTML5 combinators with automatic escaping and typed route and form helpers.

## Inertia v3 wire protocol (`Camavel_inertia`)

`Camavel_inertia` implements the Inertia v3 specification without coupling to a specific JavaScript framework:

- **Initial HTML payload:** Emits `<script type="application/json" data-page="app">` escaped via `Camavel_html.escape_json_for_script` (rewriting `</`, `<!--`, `U+2028`, and `U+2029` while keeping valid RFC 8259 JSON).
- **Server-rendered `<head>`, `lang`, and `body_class`:** Configure request-scoped `?default_head:(Camavel_http.Request.t -> Camavel_html.node list)` and `?default_lang:(Camavel_http.Request.t -> Camavel_http.Session.t -> string)` on `Camavel_inertia.Config.make`, or override per response with `?lang`, `?body_class`, and `?head` on `Camavel_inertia.render`. Initial HTML responses emit `default_head req @ head` inside `<head>` right after `<title>` so social crawlers receive `og:*`, Twitter Card, canonical, font, and JSON-LD tags without running a Node.js SSR daemon, while `X-Inertia: true` XHR JSON responses skip both resolvers and leave the JSON page object unchanged.
- **XHR visits:** Responds with `application/json`, `X-Inertia: true`, and `Vary: X-Inertia` when the request carries `X-Inertia: true`.
- **Redirect coercion:** `Inertia.redirect` and `Inertia.redirect_to` emit `303 See Other` for `PUT`, `PATCH`, `DELETE`, and `QUERY` requests so browsers follow redirects with `GET`, and `302 Found` for `GET` and `POST`.
- **Asset version conflicts:** `Inertia.check_version` returns `409 Conflict` with `X-Inertia-Location` when `X-Inertia-Version` does not match the current Vite manifest digest, triggering a clean full-page reload.
- **Top-level `flash` and error bags:** Flash messages live on top-level `flash` (kept out of browser history state on Back navigation), while validation errors honor `X-Inertia-Error-Bag`.
- **Opt-in `BigInt` revival:** Whenever `Contract.uses_bigint spec.props` or any `Prop.*_contract` wrapper uses `Contract.int64_bigint`, `Camavel_inertia.render` emits `"bigIntegers": true` and `"preserveBigIntegers": true` so `@inertiajs/vue3` and `@inertiajs/react` revive `{"$bigint": "..."}` into native JavaScript `BigInt`.
- **Deferred, merged, deep-merged, and scroll props (`Camavel_inertia.Prop`):** Pass `~props` with `Prop.always`, `Prop.optional`, `Prop.defer ?group`, `Prop.merge ?strategy ?match_on`, `Prop.deep_merge ?match_on`, and `Prop.scroll ~meta` to emit `deferredProps`, `mergeProps`, `prependProps`, `deepMergeProps`, `matchPropsOn`, and `scrollProps` while skipping deferred thunks on initial load and honoring `X-Inertia-Reset` and `X-Inertia-Infinite-Scroll-Merge-Intent`.
- **Precognition live validation (`Camavel_inertia.Precognition` + `Camavel.Form_request`):** Use `Form_request.precognition_or_run_raw` or `precognition_or_run_contract` to negotiate `Precognition: true` and `Precognition-Validate-Only`, returning `204 No Content` (`Precognition-Success: true`, `Vary: Precognition`) or scoped `422` JSON field errors without executing write callbacks.
- **History encryption and logout clearing:** Set `CAMAVEL_INERTIA_ENCRYPT_HISTORY=true` (or per-response `~encrypt_history:true`) and attach `Camavel_inertia.clear_history_on_logout` so post-logout responses emit `clearHistory: true` once without leaking internal flags into `page.flash` or `page.props`.
- **Optional Node.js SSR sidecar (`Camavel_inertia.Ssr`):** Opt in with `CAMAVEL_INERTIA_SSR_URL` (loopback HTTP or Unix socket) and `npm --prefix starter run build:ssr` (`starter/resources/js/ssr.ts` with automatic `createSSRApp` hydration in `starter/resources/js/app.ts`). Default builds (`?ssr:None`) do not require Node.js in production, and enabled deployments fall back gracefully to client-rendered `200 OK` HTML on timeout (`250 ms` default) or circuit-breaker open state.

For the full audited 19-capability matrix across `@inertiajs/vue3` and `@inertiajs/react` backed by golden wire fixtures, see [Inertia v3 compatibility](/v0.4/reference/inertia-compatibility).

### Localization shared props and `Accept-Language`

`Camavel_http.Accept_language.negotiate` parses client language ranges and q-values, distinguishes exact locale matches from same-language regional fallbacks, honors more-specific `q=0` exclusions, and returns a deterministic fallback. The minimal scaffold negotiates `en_US`, `es`, and `fr`, loads the matching `lang/<locale>.json` catalog, and exposes `locale` and `translations` through Inertia shared props while using the BCP 47 tag for `<html lang>`:

```ocaml check
let negotiate_locale (req : Camavel_http.Request.t) =
  Camavel_http.Accept_language.negotiate
    (Camavel_http.Request.header req "Accept-Language")

let negotiate_lang_attribute (req : Camavel_http.Request.t) =
  negotiate_locale req
  |> String.map (fun c -> if c = '_' then '-' else c)
```

Applications can pass the negotiated catalog through `Config.make ~shared_props`, and use the same value in `~default_lang`. Locale responses should vary on `Accept-Language` (the minimal scaffold adds that header automatically). A session-backed locale override can wrap this resolver by checking the session first and validating the value against the supported catalog list.

### Per-request `<head>`, `lang`, and `body_class`

Use `Config.make ~default_head ~default_lang` for site-wide `<head>` tags and session or header locale resolution, and pass `?lang`, `?body_class`, and `?head` to `Camavel_inertia.render` for page-specific social metadata, canonical links, or JSON-LD:

```ocaml check
let configure_inertia_with_seo ~(assets : Camavel_inertia.Vite.resolved_assets)
    () : Camavel_inertia.Config.t =
  let open Camavel_html in
  Camavel_inertia.Config.make
    ~asset_version:(fun () -> assets.asset_version)
    ~default_lang:(fun _req session ->
      Option.value ~default:"en"
        (Camavel_http.Session.get session ~key:"locale"))
    ~default_head:(fun req ->
      [
        link
          [
            rel "canonical";
            attr "href" ("https://example.com" ^ Camavel_http.Request.path req);
          ];
      ])
    assets

let render_posts_with_social_head ~(config : Camavel_inertia.Config.t)
    ~(session : Camavel_http.Session.t) ~(req : Camavel_http.Request.t)
    (props : Starter_shared.Posts_contract.posts_index_props) :
    Camavel_http.Response.t =
  let open Camavel_html in
  let spec =
    Camavel_inertia.Page.make ~component:"Posts/Index"
      ~props:Starter_shared.Posts_contract.posts_index_props
  in
  Camavel_inertia.render ~config ~session ~req ~title:"Posts"
    ~body_class:"cm-body posts-layout"
    ~head:
      [
        meta [ attr "property" "og:title"; content "Posts" ];
        meta [ name "twitter:card"; content "summary_large_image" ];
      ]
    spec props
```

## Inertia v3 + Melange + `reason-react` (`Camavel_inertia_melange`)

Scaffold an OCaml frontend with `camavel new ./my-app --melange`. `Camavel_inertia_melange` compiles strictly under `(modes melange)` and binds `@inertiajs/react` with zero untyped record punning:

- **Direct `Contract.t` decoding (`Contract_melange`):** Interprets `Camavel_shared.Contract.t` directly against browser `Js.Json.t` values, accepting native JS `BigInt`, `{"$bigint": "..."}`, and canonical base-10 strings while rejecting bare IEEE-754 numbers for `int64_bigint` and preserving 3-state `Patch.t` (`Keep` omits the key, `Clear` sends `null`, `Set v` sends encoded `v`).
- **Typed `Int64` IDs (`Camavel_shared.Ids.Make_int64_id`):** Represents 64-bit integer identifiers losslessly as branded base-10 strings on the wire with signed 64-bit overflow rejection on both native OCaml and Melange.
- **Typed components and forms:** Mount pages with `Camavel_inertia_melange.App.mount`, render navigation links using `Camavel_shared.Route.url` directly in OCaml, attach `data-*` attributes via `Dom_attrs`, and drive validated `PATCH` and `POST` forms with `use_form`.
- **Vite React Fast Refresh:** The React and Melange starters import `@vitejs/plugin-react/preamble` from their Vite entry modules. The Vite dev server supplies the preamble and the default Camavel Content Security Policy permits it as an external module. The TypeScript React entry loads each page on demand so Fast Refresh initializes before the page module runs.
- **Unified dev watch:** `camavel dev` watches both `bin/main.bc` and `@melange` inside a single Dune RPC daemon so frontend `.mlx` edits emit JS into `_build/default/.../frontend/output/` for Vite HMR without restarting the backend worker. `vite.config.js` includes `melangeNpmResolver` so Rollup and Vite resolve Melange runtime modules cleanly in both dev and production builds.

### Direct `Contract.t` decoding with `Contract_melange`

Because `shared/` compiles under `(modes :standard melange)`, `Contract_melange` interprets the same `Camavel_shared.Contract.t` value directly in the browser without a TypeScript generation step:

```mlx check
let render_post_card ~(title : string) ~(edit_href : string)
    ~(revision_seq : Int64.t) () =
  let open Camavel_inertia_melange in
  Dom_attrs.with_testid "post-card"
    <article className="post-card">
      <Head title />
      <h2>(React.string title)</h2>
      <span className="revision">
        (React.string (Int64.to_string revision_seq))
      </span>
      <Link href=edit_href testid="edit-post-link">
        (React.string "Edit")
      </Link>
    </article>
```

Encode and decode contracts directly with `Contract_melange`, and register typed page components with `App.page`:

```ocaml melange-check
open Camavel_shared
open Camavel_inertia_melange

let encode_subtitle_clear ~(version : Starter_shared.Ids.Int32_count.t) :
    Js.Json.t =
  let payload : Starter_shared.Posts_contract.update_post_input =
    {
      title = Patch.Keep;
      slug = Patch.Keep;
      subtitle = Patch.Clear;
      body = Patch.Keep;
      version;
    }
  in
  Contract_melange.encode Starter_shared.Posts_contract.update_post_input
    payload
```

```mlx check
open Camavel_inertia_melange

let make_index_entry () : App.page_entry =
  App.page ~name:"Posts/Index"
    ~contract:Starter_shared.Posts_contract.posts_index_props
    (fun ~(props : Starter_shared.Posts_contract.posts_index_props) ~page:_ ->
      <section className="posts-summary">
        <Head title="Posts" />
        <Link href=props.create_url testid="new-post">
          (React.string "New post")
        </Link>
      </section>)
```

## Inertia v3 + Vue 3 SFCs (`@inertiajs/vue3`)

Vue 3 single-file components consume the generated TypeScript contracts directly with `@inertiajs/vue3` `useForm`, `Link`, and `usePatchForm`:

```vue check
<script setup lang="ts">
import { Link, useForm } from '@inertiajs/vue3'
import type { CreatePostInput, PostsCreateProps } from '@/generated/types'
import { routes } from '@/generated/routes'

const props = defineProps<PostsCreateProps>()

const form = useForm<CreatePostInput>({
  title: '',
  slug: '',
  subtitle: null,
  body: '',
  publish_now: false,
})

const submit = () => form.post(props.store_url)
</script>

<template>
  <form @submit.prevent="submit">
    <Link :href="routes.postsIndex()">Back to posts</Link>
    <button type="submit" :disabled="form.processing">Create</button>
  </form>
</template>
```

For partial updates on existing posts, `usePatchForm` tracks 3-state `Patch<T>` changes (`keep`, `set`, `clear`) alongside optimistic `version` metadata:

```vue check
<script setup lang="ts">
import type { PostsEditProps, UpdatePostInput } from '@/generated/types'
import { usePatchForm } from '@/generated/patch'
import { routes } from '@/generated/routes'

const props = defineProps<PostsEditProps>()

const patchForm = usePatchForm<
  Pick<UpdatePostInput, 'title' | 'subtitle' | 'body'>,
  { version: number }
>(['title', 'subtitle', 'body'], { version: props.post.version })

const save = () =>
  patchForm.submit('patch', routes.postsUpdate(props.post.id), {
    errorBag: 'postEdit',
  })
</script>

<template>
  <button type="button" :disabled="patchForm.processing.value" @click="save">
    Save changes
  </button>
</template>
```

## Inertia v3 + TypeScript React (`.tsx`, `@inertiajs/react`)

Scaffold a TypeScript React frontend with `camavel new ./my-app --react` (no Melange, `mlx`, or Vue dependencies are installed). `Camavel_http.Contract_ts` with `~target:React` (auto-selected by `camavel contract:generate` inside React projects) emits framework-agnostic `Patch<T>`, `keep`, `clear`, `set`, and `buildPatchPayload` in `resources/js/generated/patch.ts`, paired with the typed React hook `usePatchForm` in `resources/js/lib/usePatchForm.ts`:

```tsx check
import type { FormEvent } from 'react'
import { Link, useForm } from '@inertiajs/react'
import type { CreatePostInput, PostsCreateProps } from '@/generated/types'
import { routes } from '@/generated/routes'

export function CreatePostForm({ store_url }: PostsCreateProps) {
  const form = useForm<CreatePostInput>({
    title: '',
    slug: '',
    subtitle: null,
    body: '',
    publish_now: false,
  })

  function onSubmit(ev: FormEvent) {
    ev.preventDefault()
    form.post(store_url, { errorBag: 'postCreate', preserveScroll: true })
  }

  return (
    <form onSubmit={onSubmit}>
      <Link href={routes.postsIndex()}>Back to posts</Link>
      <button type="submit" disabled={form.processing}>Create</button>
    </form>
  )
}
```

For partial updates on existing posts, `usePatchForm` mirrors patch state and optimistic `version` into refs synchronously so `clearField`, `setField`, and `rebaseVersion` followed immediately by `submit` do not read stale React closure state:

```tsx check
import type { PostsEditProps } from '@/generated/types'
import { routes } from '@/generated/routes'
import { usePatchForm } from '@/lib/usePatchForm'

const PATCH_KEYS = ['title', 'subtitle', 'body'] as const

export function SavePatchButton({ post }: PostsEditProps) {
  const patchForm = usePatchForm<
    { title: string; subtitle: string; body: string },
    { version: number }
  >(PATCH_KEYS, { version: post.version })

  return (
    <button
      type="button"
      disabled={patchForm.processing}
      onClick={() => {
        patchForm.clearField('subtitle')
        patchForm.submit('patch', routes.postsUpdate(post.id), {
          errorBag: 'postEdit',
        })
      }}
    >
      Clear subtitle (rev {String(post.revision_seq)})
    </button>
  )
}
```

Branded route parameters reject unbranded raw strings at compile time under `tsc --noEmit`:

```tsx check compile-fail
// expect-error: is not assignable to parameter of type 'PostId'
import { Link } from '@inertiajs/react'
import { routes } from '@/generated/routes'

export function BrokenPostLink() {
  return <Link href={routes.postsEdit('raw-unbranded-string')}>Broken</Link>
}
```

## Vite 8 dev and production assets

Use Node.js 22.12.0 or later for the Vite 8 starters. Vue uses `@vitejs/plugin-vue` 6 and TypeScript 6 with `vue-tsc`. TypeScript 7 is pending support from Vue's typechecker. The React and Melange starters use `@vitejs/plugin-react` 6. Vite's default production browser targets include Chrome and Edge 111, Firefox 114, and Safari 16.4. [Vite migration guide](https://vite.dev/guide/migration)

`Camavel_inertia.Vite` resolves assets automatically:

- When `CAMAVEL_VITE_ORIGIN` is set (automatically injected by `camavel dev`, defaulting to port `18350` on Vue 3, `18351` on Melange, and `18352` on TypeScript React), root shells load `@vite/client` and the configured entry (`resources/js/app.ts` on Vue 3, `resources/js/app.tsx` on TypeScript React, or `resources/js/app.js` on Melange) directly from Vite HMR.
- In production, `Camavel_inertia.Vite` reads `public/build/.vite/manifest.json`, emits hashed CSS `<link>` and deferred `<script type="module">` tags, and hashes the manifest into `asset_version`.

Set `base: command === "build" ? "/build/" : "/"` when updating an older app's Vite config. Vite 8 serves the development client and entry under its configured base. The root development base keeps Camavel's script URLs valid, while the production base serves bundles under `/build/`.

Custom React applications can opt into the inline preamble with `~react_refresh:true` if their development CSP already permits it. This preamble supports both the named runtime exports in `@vitejs/plugin-react` 6 and the default runtime export in older releases.

### Confined static file streaming and byte ranges (`Camavel_http.Static`)

Use `Camavel_http.Static` to serve compiled Vite bundles, images, fonts, WebAssembly, and audio or video assets directly from `public/` (with or without a reverse proxy):

- **Kernel-confined path resolution:** Opens the asset root inside `Eio.Path.with_subtree` and resolves every segment with `~follow:false`, blocking path traversal (`..`, percent-encoded `%2e%2e`, backslashes, NUL bytes), symlinks (internal or external), dotfiles (`deny_dotfiles = true` by default), special files, and caller-configured `deny_path` exclusions with `404 Not Found`.
- **64 KiB streaming and `HEAD` support:** Streams responses in `65_536`-byte chunks (`Body.Stream`) without loading whole files into memory, emits accurate `Content-Type` headers across web, image, font, audio (`audio/ogg`, `audio/mpeg`), and video extensions (with custom `mime_types` overrides), and serves `HEAD` with full metadata and an empty body.
- **`ETag`, `304 Not Modified`, and `Cache-Control` rules:** Supports weak metadata ETags (`Etag.Weak`, default), streaming SHA-256 strong ETags (`Etag.Strong`), and `Etag.Disabled`, evaluates `If-None-Match` (`304 Not Modified`) and `If-Range` per RFC 9110, and matches ordered `Cache_rule` predicates (`prefix`, `extension`, `content_type_prefix`, `custom`).
- **RFC 9110 single-range `206 Partial Content`:** Advertises `Accept-Ranges: bytes` and streams bounded (`bytes=start-end`), open-ended (`bytes=start-`), and suffix (`bytes=-len`) byte ranges with `Content-Range`, returning `416 Range Not Satisfiable` (`Content-Range: bytes */total`) for invalid or out-of-bounds ranges.

```ocaml check
let configure_static_middleware (env : Camavel.Env.t) :
    Camavel_http.Middleware.t =
  let static =
    Camavel_http.Static.make ~fs:env.fs ~root:env.config.public_dir
      ~url_prefix:"/" ~etag:Camavel_http.Static.Etag.Weak
      ~cache_rules:
        [
          Camavel_http.Static.Cache_rule.prefix "build/"
            "public, max-age=31536000, immutable";
          Camavel_http.Static.Cache_rule.content_type_prefix "audio/"
            "public, max-age=86400";
        ]
      ~deny_dotfiles:true
      ~deny_path:(fun rel -> String.equal rel "build/manifest.json")
      ()
  in
  Camavel_http.Static.middleware static
```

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

## Choosing a frontend path

Use `starter/` for Inertia v3 + Vue 3 + TypeScript (default), `starter-react/` (`camavel new <dir> --react`) for Inertia v3 + React 19 + TypeScript `.tsx` with Vite React Fast Refresh, or `starter-melange/` (`camavel new <dir> --melange`) for end-to-end OCaml Inertia v3 + Melange + `reason-react` pages. All three starters share the exact same server backend and `/html/posts` (`Camavel_html` + HTMX) companion views.
