---
title: Add a typed API endpoint
description: "Step-by-step recipe adding a dual-mode GADT route, a reified Camavel_shared.Contract.t DTO, a Router.authenticated handler, and generated TypeScript types."
---

# Recipe: Add a typed API endpoint

This recipe adds an authenticated JSON endpoint end to end so the route path, access tier, JSON serializer, and generated TypeScript client stay synchronized from one OCaml definition.

## 1. Declare the route and contract in `shared/`

Keep both the route descriptor and DTO contract inside your `Stdlib`-only `shared/` library so native OCaml and Melange share the exact same definitions:

```ocaml check
module Route = Camavel_shared.Route
module Contract = Camavel_shared.Contract

type post_meta_dto = {
  id : Starter_shared.Ids.Post_id.t;
  slug : string;
  version : Starter_shared.Ids.Int32_count.t;
}

let post_meta_route =
  let post_id = Route.Param.id ~name:"post_id" (module Starter_shared.Ids.Post_id) in
  Route.make ~name:"api.posts.meta" ~group:Route.Group.Api
    ~meth:Route.Method.GET ~access:Route.Auth.Authenticated
    Route.Path.(s "api" / "posts" /: post_id / "meta")

let post_meta_contract : post_meta_dto Contract.t =
  Contract.object_ ~name:"PostMetaDto"
    (Contract.Obj.make (fun id slug version -> { id; slug; version })
    |> Contract.Obj.field "id" (Contract.id (module Starter_shared.Ids.Post_id)) (fun p -> p.id)
    |> Contract.Obj.field "slug" Contract.string (fun p -> p.slug)
    |> Contract.Obj.field "version" Contract.int32_count (fun p -> p.version))

let encode_post_meta (dto : post_meta_dto) : Camavel_http.Response.t =
  Camavel_http.Response.json Camavel_http.Status.ok
    (Camavel_http.Contract_yojson.encode post_meta_contract dto)
```

## 2. Validate with `Form_request`, authorize with `Camavel.Gate`, and bind with `Router.authenticated`

Validate incoming JSON or form bodies with `Camavel.Form_request` (`invalid_response` returns structured `422` JSON on `/api/*` automatically), enforce resource ownership through a pure `Camavel.Gate` policy, and register `post_meta_route` in `app/routes/api.ml` with `Router.authenticated`:

- Because `post_meta_route` carries `Route.Auth.Authenticated`, `Router.authenticated` injects `Camavel_http.Session.Principal.t` directly into the controller.
- Attempting to register it with `Router.public` fails at compile time.
- Call `Camavel.Gate.authorize (Starter_app.Policies.Post_policy.update ~principal ~active_team post)` (mapping `Error err` via `Camavel.Gate.to_response req err` to HTTP `403` JSON).

```ocaml check
let authorize_and_negotiate_api
    ~(req : Camavel_http.Request.t)
    ~(principal : Camavel_http.Session.Principal.t)
    ~(active_team : Starter_shared.Ids.Team_slug.t)
    ~(post : Starter_app.Domain.Posts.post) =
  match
    Camavel.Gate.authorize
      (Starter_app.Policies.Post_policy.update ~principal ~active_team post)
  with
  | Error err -> Camavel.Gate.to_response req err
  | Ok () -> (
      match Starter_app.Http.Requests.Update_post.decode_request req with
      | Error (`Invalid errs) -> Camavel.Form_request.invalid_response req errs
      | Error (`Payload_too_large _) ->
          Camavel_http.Response.empty Camavel_http.Status.payload_too_large
      | Error (`Unsupported_media_type _) ->
          Camavel_http.Response.empty Camavel_http.Status.bad_request
      | Ok _patch -> Camavel_http.Response.empty Camavel_http.Status.ok)
```

Append `Route.meta post_meta_route` to `Api_paths.all_meta` and `Contract.Any post_meta_contract` to `Posts_contract.all` so `camavel route:list` and `camavel contract:generate` discover them automatically.

## 3. Regenerate TypeScript and verify

```bash
camavel route:list --group api --json
camavel contract:generate
camavel contract:generate --check --json
npm run typecheck
```

Your Vue 3 and TypeScript code can now import generated DTOs from `resources/js/generated/types.ts` and route builders from `resources/js/generated/routes.ts`:

```ts check
import type { PostId } from '@/generated/scalars'
import type { PostDto } from '@/generated/types'
import { routes } from '@/generated/routes'

export async function fetchPost(postId: PostId): Promise<PostDto> {
  const res = await fetch(routes.apiPostsShow(postId), {
    headers: { Accept: 'application/json' },
  })
  return (await res.json()) as PostDto
}
```

```ts check
import type { AttachmentDto } from '@/generated/types'
import { routes } from '@/generated/routes'

export function attachmentLinks(att: AttachmentDto): { download: string; remove: string } {
  return {
    download: routes.apiPostAttachmentsDownload(att.post_id, att.id),
    remove: routes.apiPostAttachmentsDelete(att.post_id, att.id),
  }
}
```
