---
name: contracts-and-ts
description: Use when changing shared OCaml/TypeScript DTOs, Inertia props, Patch fields, usePatchForm, branded IDs, or compile-time secret and storage-key exclusions.
---

# Contracts and TypeScript

## Dual-mode `shared/` library (`Camavel_shared.Contract`)
- Keep `shared/` pure `Stdlib`-only OCaml compiled under `(modes :standard melange)` so native servers, TypeScript codegen, and Melange frontends share one source of truth.
- Define DTOs and Inertia page props using reified `Camavel_shared.Contract.t` values (`Contract.object_`, `Contract.Obj.field`, `Contract.Obj.patch_field`).
- Do not place width-ambiguous bare `int` values in wire contracts; use `Camavel_shared.Ids.Int32_count.t`, `Contract.id` branded strings (`Ids.Make_id` or `Ids.Make_int64_id` for signed 64-bit integer IDs), or `Contract.int64_bigint` (`$bigint`).
- Represent tri-state partial updates with `Camavel_shared.Patch.t` (`Keep | Clear | Set`) so omitted JSON keys stay distinct from explicit `null` clears. On Vue 3, bind edit forms with `usePatchForm` from `resources/js/generated/patch.ts`. On TypeScript React (`--react`), `Contract_ts` emits framework-agnostic `Patch<T>` and `buildPatchPayload` in `resources/js/generated/patch.ts`, wrapped by `usePatchForm` in `resources/js/lib/usePatchForm.ts` over `@inertiajs/react`. On Melange + `reason-react`, decode props and submit patches directly with `Camavel_inertia_melange.Contract_melange` and `Camavel_inertia_melange.use_form` without generating TypeScript files.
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

```mlx
let decode_revision_label (raw : Js.Json.t) : React.element =
  let open Camavel_inertia_melange in
  match Contract_melange.decode Camavel_shared.Contract.int64_bigint raw with
  | Ok rev -> <span className="rev">(React.string (Int64.to_string rev))</span>
  | Error msg -> <span className="error">(React.string msg)</span>
```

```tsx
import type { PostsEditProps } from "@/generated/types";
import { usePatchForm } from "@/lib/usePatchForm";

export function QuickSubtitleClear({ post, update_url }: PostsEditProps) {
  const form = usePatchForm<{ subtitle: string }, { version: number }>(
    ["subtitle"],
    { version: post.version },
  );
  return (
    <button
      type="button"
      disabled={form.processing}
      onClick={() => {
        form.clearField("subtitle");
        form.submit("patch", update_url, { errorBag: "postEdit" });
      }}
    >
      Clear subtitle ({String(post.revision_seq)})
    </button>
  );
}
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
- On Vue 3 and TypeScript React apps, regenerate `resources/js/generated/` with `camavel contract:generate` (auto-selecting `--target vue` or `--target react`), check drift with `camavel contract:generate --check --json`, and verify types with `npm run typecheck`.
- On Melange apps, `camavel contract:generate --check --json` returns `status: "melange_direct"` because `Contract_melange` interprets `Contract.t` directly; verify frontend types with `dune build @melange`.
