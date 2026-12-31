---
title: Routing and contracts
description: "Declare bidirectional access-indexed GADT routes in shared/, enforce compile-time principal injection in Camavel_http.Router, and generate deterministic TypeScript contracts."
---

# Routing and contracts

Camavel keeps HTTP routes, request inputs, and Inertia page props synchronized across OCaml and TypeScript from a single `Stdlib`-only library (`shared/`) compiled under `(modes :standard melange)`.

## Bidirectional access-indexed GADT routes

Routes are declared once using `Camavel_shared.Route` in `shared/web_paths.ml` and `shared/api_paths.ml`. Each route carries two type parameters:

1. `'params` describing the typed path parameter tuple (for example `unit` or `Ids.Post_id.t`).
2. `'access` indexing the route's authentication tier (`Auth.public`, `Auth.authenticated`, or `Auth.verified`).

```ocaml check
let route_url_example (post_id : Starter_shared.Ids.Post_id.t) =
  let open Camavel_shared.Route in
  let edit_path = url Starter_shared.Web_paths.posts_edit post_id in
  let index_path = url Starter_shared.Web_paths.posts_index () in
  (index_path, edit_path)
```

Because URL generation (`Route.url`) and request matching share the exact same GADT value, adding or renaming a path parameter in `shared/web_paths.ml` produces immediate compiler errors in every OCaml controller, `Camavel_html` view, Melange module, and generated TypeScript caller.

## Static access enforcement in `Camavel_http.Router`

When binding routes in `app/routes/web.ml` or `app/routes/api.ml`, you must call the matching router combinator:

- `Router.public` accepts only `Auth.public` routes.
- `Router.authenticated` accepts `Auth.authenticated` routes and injects `Camavel_http.Session.Principal.t` directly into the handler signature.
- `Router.verified` accepts `Auth.verified` routes and injects `Camavel_http.Session.Verified_principal.t`.

Passing an `Auth.authenticated` route to `Router.public` does not compile, eliminating runtime `authenticated_exn` helper calls and accidental public exposure of protected endpoints.

### `HEAD` requests

A `HEAD` request uses the matching `HEAD` route if there is one, and the matching `GET` route otherwise. The server sends the headers of the `GET` response without its body. The handler, its middleware, and its access rules run as they do for `GET`, and `Request.meth` returns `HEAD`. A `405` response for a path with a `GET` route lists `HEAD` in the `Allow` header.

## Reified contracts (`Camavel_shared.Contract`)

DTOs and Inertia page props are described as runtime values of type `'a Camavel_shared.Contract.t`. From one contract value, Camavel derives:

- Server-side JSON encoding and decoding (`Camavel_http.Contract_yojson`).
- Deterministic TypeScript declarations (`Camavel_http.Contract_ts` via `camavel contract:generate`).
- Automatic `$bigint` detection (`Contract.uses_bigint`) so `Camavel_inertia` emits `"bigIntegers": true` and `"preserveBigIntegers": true` only when needed.

Width-ambiguous bare OCaml `int` is intentionally omitted from `Contract.t`. Use `Contract.int32_count`, `Contract.int64_bigint`, `Contract.id`, `Contract.iso_date`, `Contract.rfc3339_utc`, or `Contract.custom` with a checked JSON fixture under `test/fixtures/contracts/`.

```ocaml check
type status_summary = {
  slug : string;
  count : Camavel_shared.Ids.Int32_count.t;
  revision : int64;
}

let status_summary_contract : status_summary Camavel_shared.Contract.t =
  let open Camavel_shared.Contract in
  object_ ~name:"StatusSummary"
    (Obj.make (fun slug count revision -> { slug; count; revision })
    |> Obj.field "slug" string (fun s -> s.slug)
    |> Obj.field "count" int32_count (fun s -> s.count)
    |> Obj.field "revision" int64_bigint (fun s -> s.revision))

let uses_bigint_flag = Camavel_shared.Contract.uses_bigint status_summary_contract
```

## Inspecting routes and `Contract_ts` TypeScript generation

List every registered route, HTTP method, group, access tier, and typed parameter:

```bash
camavel route:list
camavel route:list --group web --json
```

Regenerate `resources/js/generated/{scalars.ts,patch.ts,types.ts,routes.ts,manifest.json}` and verify zero drift in CI:

```bash
camavel contract:generate
camavel contract:generate --check --json
```

`contract:generate --check` exits `0` when disk files match the compiled OCaml contracts and custom JSON fixtures, and exits `1` listing every drifted file otherwise.

### Generated TypeScript route helpers

Because generated route builders take branded scalar types from `resources/js/generated/scalars.ts`, TypeScript rejects plain unvalidated strings or swapped IDs:

```ts check
import type { PostId } from '@/generated/scalars'
import { routes } from '@/generated/routes'

export function buildPostUrls(postId: PostId): { edit: string; apiUpdate: string } {
  return {
    edit: routes.postsEdit(postId),
    apiUpdate: routes.apiPostsUpdate(postId),
  }
}
```

Passing an unbranded `string` where `PostId` is required does not compile:

```ts check compile-fail
// expect-error: is not assignable to parameter of type 'PostId'
import { routes } from '@/generated/routes'

export const broken = routes.postsEdit('raw-unbranded-string')
```
