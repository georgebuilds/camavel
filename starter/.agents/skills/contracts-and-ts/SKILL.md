---
name: contracts-and-ts
description: Use when changing shared OCaml/TypeScript DTOs, Inertia props, Patch fields, branded IDs, or custom wire fixtures.
---

# Contracts and TypeScript

## Dual-mode `shared/` library (`Camavel_shared.Contract`)
- Keep `shared/` pure `Stdlib`-only OCaml compiled under `(modes :standard melange)` so both native servers and Melange builds share one source of truth.
- Define DTOs and Inertia page props using reified `Camavel_shared.Contract.t` values (`Contract.object_`, `Contract.Obj.field`, `Contract.Obj.patch_field`).
- Do not place width-ambiguous bare `int` values in wire contracts; use `Camavel_shared.Ids.Int32_count.t`, `Contract.id` branded strings, or `Contract.int64_bigint` (`$bigint`).
- Represent tri-state partial updates with `Camavel_shared.Patch.t` (`Keep | Clear | Set`) so omitted JSON keys stay distinct from explicit `null` clears.
- Register custom wire codecs via `Contract.custom` with a checked JSON fixture under `test/fixtures/contracts/`.

```ocaml
type note_patch = {
  title : string Camavel_shared.Patch.t;
  revision : int64;
}

let note_patch_contract : note_patch Camavel_shared.Contract.t =
  let open Camavel_shared.Contract in
  object_ ~name:"NotePatch"
    (Obj.make (fun title revision -> { title; revision })
    |> Obj.patch_field "title" string (fun p -> p.title)
    |> Obj.field "revision" int64_bigint (fun p -> p.revision))

let encode_note_patch (p : note_patch) : Yojson.Safe.t =
  Camavel_http.Contract_yojson.encode note_patch_contract p
```

## Compile-time secret isolation
- Never serialize `Camavel.Secret.t` in a wire contract; the type system rejects passing `Contract.string` where `Camavel.Secret.t` is expected.

```ocaml compile-fail
let (_ : Camavel.Secret.t Camavel_shared.Contract.t) =
  Camavel_shared.Contract.string
```

## Generation and verification
- Regenerate `resources/js/generated/` with `camavel contract:generate` whenever shared routes or contracts change.
- Verify zero drift with `camavel contract:generate --check --json` and verify TypeScript and Vue SFC types with `npm run typecheck`.
