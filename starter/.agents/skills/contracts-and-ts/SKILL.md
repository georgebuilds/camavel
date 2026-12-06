---
name: contracts-and-ts
description: Use when changing shared OCaml/TypeScript DTOs, Inertia props, Patch fields, usePatchForm, branded IDs, or compile-time secret and storage-key exclusions.
---

# Contracts and TypeScript

## Dual-mode `shared/` library (`Camavel_shared.Contract`)
- Keep `shared/` pure `Stdlib`-only OCaml compiled under `(modes :standard melange)` so both native servers and Melange builds share one source of truth.
- Define DTOs and Inertia page props using reified `Camavel_shared.Contract.t` values (`Contract.object_`, `Contract.Obj.field`, `Contract.Obj.patch_field`).
- Do not place width-ambiguous bare `int` values in wire contracts; use `Camavel_shared.Ids.Int32_count.t`, `Contract.id` branded strings, or `Contract.int64_bigint` (`$bigint`).
- Represent tri-state partial updates with `Camavel_shared.Patch.t` (`Keep | Clear | Set`) so omitted JSON keys stay distinct from explicit `null` clears. On the Vue 3 client, bind edit forms with the generated `usePatchForm` composable and `VersionConflictPayload` from `resources/js/generated/patch.ts`.
- Register custom wire codecs via `Contract.custom` with a checked JSON fixture under `test/fixtures/contracts/`.

```ocaml
type post_patch = {
  title : string Camavel_shared.Patch.t;
  subtitle : string Camavel_shared.Patch.t;
  version : Camavel_shared.Ids.Int32_count.t;
}

let post_patch_contract : post_patch Camavel_shared.Contract.t =
  let open Camavel_shared.Contract in
  object_ ~name:"PostPatch"
    (Obj.make (fun title subtitle version -> { title; subtitle; version })
    |> Obj.patch_field "title" string (fun p -> p.title)
    |> Obj.patch_field "subtitle" string (fun p -> p.subtitle)
    |> Obj.field "version" int32_count (fun p -> p.version))

let encode_post_patch (p : post_patch) : Yojson.Safe.t =
  Camavel_http.Contract_yojson.encode post_patch_contract p
```

## Compile-time secret and storage-key isolation
- Never serialize `Camavel.Secret.t` or `Camavel.Storage.Key.t` in a wire contract or mailable payload; both opaque types intentionally lack `Camavel_shared.Contract.t` combinators so secrets and disk paths cannot leak into Inertia props or JSON APIs.

```ocaml compile-fail
(* expect-error: Type string is not compatible with type Camavel.Secret.t *)
let (_ : Camavel.Secret.t Camavel_shared.Contract.t) =
  Camavel_shared.Contract.string
```

```ocaml compile-fail
(* expect-error: Type string is not compatible with type Camavel.Storage.Key.t *)
let (_ : Camavel.Storage.Key.t Camavel_shared.Contract.t) =
  Camavel_shared.Contract.string
```

## Generation and verification
- Regenerate `resources/js/generated/` with `camavel contract:generate` whenever shared routes or contracts change.
- Verify zero drift with `camavel contract:generate --check --json` and verify TypeScript and Vue SFC types with `npm run typecheck`.
