---
title: Inertia v3 and Camavel_html parity
description: "How Vue 3 + Inertia v3, TypeScript React + Inertia v3, Melange + reason-react + Inertia v3, and zero-PPX Camavel_html + HTMX share one domain layer, CSRF pipeline, validation bag format, and 3-state Patch semantics."
---

# Inertia v3 and `Camavel_html` parity

Teams choosing between a TypeScript SPA, an OCaml/Melange SPA, and server-rendered hypermedia often end up maintaining incompatible web stacks. Camavel ships four first-class frontend paths over the exact same backend architecture:

1. **Inertia v3 + Vue 3 + Vite 6 (`Camavel_inertia` + `Contract_ts`):** Standard Vue 3 TypeScript SFCs consuming generated contracts and route helpers (`starter/`, default).
2. **Inertia v3 + TypeScript React + Vite 6 (`Camavel_inertia` + `Contract_ts --target react`):** React 19 `.tsx` components consuming framework-agnostic generated `Patch<T>`, `types.ts`, and `routes.ts` paired with the typed `usePatchForm` hook (`starter-react/`, `camavel new --react`).
3. **Inertia v3 + Melange + `reason-react` + Vite 6 (`Camavel_inertia` + `Camavel_inertia_melange`):** End-to-end OCaml `.mlx` components that interpret `Camavel_shared.Contract.t` directly via `Contract_melange` without TypeScript code generation (`starter-melange/`, `camavel new --melange`).
4. **Zero-PPX server HTML + HTMX 2 (`Camavel_html`):** Pure OCaml HTML5 combinators with automatic escaping and typed route and form helpers.

## Shared server invariants

All four frontend paths flow through identical backend modules:

- **Domain and models:** `starter/app/domain/posts.ml` and `starter/app/models/publishing.ml` do not know whether the caller renders JSON, Vue 3 Inertia props, TypeScript React Inertia props, Melange + `reason-react` Inertia props, or HTMX fragments.
- **Access-indexed routes:** `/posts` (Inertia) and `/html/posts` (HTMX) live in `starter/shared/web_paths.ml` with identical `Auth.Authenticated` guarantees. Vue 3 and TypeScript React import generated `routes.ts`; Melange calls `Camavel_shared.Route.url` directly in OCaml.
- **CSRF and Origin checks:** `Camavel_http.Csrf` validates Inertia's `X-XSRF-TOKEN` header across Vue 3, TypeScript React, and Melange clients as well as `Camavel_html`'s `_csrf` hidden field and `Hx.csrf_header`.
- **3-state `Patch.t` updates:** `Edit.vue` uses Vue's `usePatchForm`, `Edit.tsx` uses React's `usePatchForm` (`starter-react/resources/js/lib/usePatchForm.ts`) over generated `buildPatchPayload`, `Edit.mlx` uses `Camavel_inertia_melange.use_form` with `Camavel_shared.Patch.t` (`Keep | Clear | Set`), and `Posts_html` uses `Camavel_html.Forms.patch_text_fieldset` and `Forms.parse_patch_mode` to produce the exact same wire semantics.
- **Optimistic `version` conflict handling:** Stale saves return structured field errors (`version`) in Inertia (`303` redirect with error bag) and HTMX (`409` partial swap or `303` redirect).

## Strict PPX isolation across server and frontend

Camavel keeps every native server package (`packages/camavel*`, `app/`) completely free of PPX preprocessors:

- Zero-PPX `Camavel_html` adds **0** external opam packages (`Stdlib` + `Camavel_shared` + `Camavel_http` only), maintains fast warm compile times (`80.9 ms` median) with concise `ocamlc` diagnostics, and works with stock `ocaml-lsp-server` and `ocamlformat`.
- `Camavel_inertia_melange` and `starter-melange/frontend` compile strictly under `(modes melange)`, isolating `mlx` and `reason-react-ppx` inside browser compilation units so neither preprocessor can ever link into native server binaries.

```ocaml melange-check
open Camavel_inertia_melange

let decode_post_props (raw : Js.Json.t) :
    (Starter_shared.Posts_contract.post_dto, string) result =
  Contract_melange.decode Starter_shared.Posts_contract.post_dto raw
```

```mlx check
open Camavel_shared
open Camavel_inertia_melange

let render_edit_link ~(post : Starter_shared.Posts_contract.post_dto) =
  let edit_href = Route.url Starter_shared.Web_paths.posts_edit post.id in
  <div className="post-row">
    <Link href=edit_href testid="post-edit-link">
      (React.string post.title)
    </Link>
  </div>
```

```mlx check
open Camavel_shared
open Camavel_inertia_melange

let render_patch_submit ~(post : Starter_shared.Posts_contract.post_dto) () =
  let form =
    use_form ~contract:Starter_shared.Posts_contract.update_post_input
      ~initial:
        {
          title = Patch.Keep;
          slug = Patch.Keep;
          subtitle = Patch.Keep;
          body = Patch.Keep;
          version = post.version;
        }
      ()
  in
  let on_click _ev =
    form.patch (Route.url Starter_shared.Web_paths.posts_update post.id)
  in
  <button type_="button" disabled=form.processing onClick=on_click>
    (React.string "Save patch")
  </button>
```

TypeScript React `.tsx` components consume the same generated `routes.ts` and `types.ts` contracts with branded `PostId` parameters:

```tsx check
import { Link } from '@inertiajs/react'
import type { PostDto } from '@/generated/types'
import { routes } from '@/generated/routes'

export function PostEditLink({ post }: { post: PostDto }) {
  return (
    <div className="post-row">
      <Link href={routes.postsEdit(post.id)} data-testid="post-edit-link">
        {post.title} (rev {String(post.revision_seq)})
      </Link>
    </div>
  )
}
```

## Single JSON script-escaper across surfaces

`Camavel_html.escape_json_for_script` is reused by `Camavel_inertia` to render `<script type="application/json" data-page="app">` across Vue 3, TypeScript React, and Melange + `reason-react` apps, by `Camavel_html` for `hx-headers`, and by transactional HTML mailers, ensuring one audited escaping routine protects every surface. See [Inertia v3 compatibility](/v0.1/reference/inertia-compatibility) for the full fixture-backed wire matrix across Vue 3, TypeScript React, and Melange + React.
