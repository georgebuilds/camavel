---
title: Routing and dual-mode contracts
description: "How Camavel's access-indexed GADT routes unify URL generation, path parsing, access control, Melange builds, and generated TypeScript route helpers."
---

# Routing and dual-mode contracts

In many web frameworks, route definitions, authorization middleware, server URL builders, and frontend API paths live in four disconnected places. Camavel collapses all four into one typed OCaml value in `shared/`.

## One GADT value for matching, URLs, and access control

Every route created with `Camavel_shared.Route.make` encodes three invariants in its static type:

- **HTTP method and group:** `Group.Web` or `Group.Api` plus `Method.GET`, `POST`, `PUT`, `PATCH`, or `DELETE`.
- **Typed path parameters (`'params`):** Path segments like `Path.(s "posts" /: post_id_param / "edit")` constrain `Route.url` and the handler parameter to `Ids.Post_id.t` (not an arbitrary string or `User_id.t`).
- **Access phantom type (`'access`):** `Auth.Public`, `Auth.Authenticated`, or `Auth.Verified`.

```ocaml check
let build_post_links (post_id : Starter_shared.Ids.Post_id.t) =
  let open Camavel_shared.Route in
  let web_edit = url Starter_shared.Web_paths.posts_edit post_id in
  let api_show = url Starter_shared.Api_paths.api_posts_show post_id in
  (web_edit, api_show)
```

## Compile-time protection against route downgrades

`Camavel_http.Router` pairs each access tier with its own registration function:

- `Router.public` requires `( 'params, Route.Auth.public ) Route.t`.
- `Router.authenticated` requires `( 'params, Route.Auth.authenticated ) Route.t` and passes `Session.Principal.t` directly to your controller.
- `Router.verified` requires `( 'params, Route.Auth.verified ) Route.t` and passes `Session.Verified_principal.t`.

If someone tries to register `Web_paths.posts_edit` (`Auth.authenticated`) with `Router.public`, `ocamlc` rejects the build immediately.

## Refactor propagation across native, Melange, and Vue 3

Suppose you add a required `Team_slug.t` segment to `Web_paths.posts_edit` so its URL becomes `/teams/:team_slug/posts/:post_id/edit`:

1. `dune build` immediately flags every OCaml controller, `Camavel_html` link, and route registration that still passes a single `Post_id.t`.
2. `dune build @melange` flags every Melange caller in `shared/` clients:

```ocaml melange-check
open Camavel_shared

let melange_post_paths (post_id : Starter_shared.Ids.Post_id.t) =
  ( Route.url Starter_shared.Web_paths.posts_edit post_id,
    Route.url Starter_shared.Api_paths.api_posts_show post_id )
```

3. Running `camavel contract:generate` updates `resources/js/generated/routes.ts` so `routes.postsEdit(team_slug, post_id)` requires two typed arguments, and `npm run typecheck` (`vue-tsc --noEmit`) flags every Vue 3 template still passing one argument.
