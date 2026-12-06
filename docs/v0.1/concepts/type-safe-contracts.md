---
title: Type-safe contracts and Patch
description: "Reified Camavel_shared.Contract.t schemas, width-safe scalar types, 3-state Patch.t semantics, tagged variants, and deterministic TypeScript generation."
---

# Type-safe contracts and `Patch`

`Camavel_shared.Contract` replaces hand-maintained JSON encoders and duplicate TypeScript interfaces with single-source reified values that compile on both native OCaml and Melange.

## Width-safe scalars and branded IDs

OCaml's native `int` is 63-bit signed on 64-bit native runtimes, 31-bit on 32-bit platforms, and 32-bit in JavaScript under Melange, while JavaScript `number` loses integer precision above `2^53 - 1`. To eliminate silent truncation bugs, `Contract.t` does not include bare `int`:

- `Contract.int32_count`: Safe 32-bit counters and pagination totals (`Ids.Int32_count.t`), mapped to TypeScript `number`.
- `Contract.int64_bigint`: 64-bit identifiers and sequence numbers (`int64`), encoded as `{"$bigint": "..."}` and mapped to TypeScript `bigint` with automatic Inertia v3 `preserveBigIntegers` revival.
- `Contract.id (module Ids.Post_id)`: Branded TypeScript string types (`PostId`, `UserId`, `TeamSlug`) that prevent swapping two UUIDs by mistake.
- `Contract.iso_date` and `Contract.rfc3339_utc`: Explicit date and UTC timestamp strings.
- `Contract.custom`: Custom branded scalars (such as `HexColor`) backed by a mandatory golden JSON fixture in `test/fixtures/contracts/` verified during `camavel contract:generate`.

## Tri-state `Patch.t` semantics

In JSON partial updates (`PATCH`), an omitted field means "leave the current database value unchanged", whereas `"subtitle": null` means "clear the nullable column to `NULL`". Standard `option` types collapse both states into `None`.

`Camavel_shared.Patch.t` models all three states explicitly:

- `Patch.Keep`: Field omitted from JSON; `Patch.apply ~current Patch.Keep` returns `current`.
- `Patch.Clear`: Field sent as `null`; `Patch.apply ~current Patch.Clear` returns `None`.
- `Patch.Set v`: Field sent with a new value `v`; `Patch.apply ~current (Patch.Set v)` returns `Some v`.

```ocaml check
let apply_subtitle_patch (current : string option)
    (patch : string Camavel_shared.Patch.t) =
  Camavel_shared.Patch.apply ~current patch
```

On the frontend, `camavel contract:generate` emits `resources/js/generated/patch.ts` containing `usePatchForm`, which tracks dirty fields per control and serializes only `Set` and `Clear` keys while omitting `Keep` keys completely:

```ts check
import type { PostDto, UpdatePostInput } from '@/generated/types'
import { usePatchForm } from '@/generated/patch'

export function buildTitlePayload(post: PostDto, nextTitle: string) {
  const form = usePatchForm<
    Pick<UpdatePostInput, 'title' | 'subtitle'>,
    { version: number }
  >(['title', 'subtitle'], { version: post.version })
  form.setField('title', nextTitle)
  form.clearField('subtitle')
  return form.toPayload()
}
```

## Tagged variants and deterministic artifacts

OCaml sum types like `Draft | Published of { published_at : string }` map to discriminated TypeScript unions (`{ kind: "draft" } | { kind: "published"; published_at: string }`) via `Contract.variant`:

```ts check
import type { PostDto, PostStatusDto } from '@/generated/types'

export function formatPostStatus(status: PostStatusDto): string {
  switch (status.kind) {
    case 'draft':
      return 'Draft'
    case 'published':
      return `Published at ${status.published_at}`
  }
}

export function revisionLabel(post: PostDto): string {
  return `rev-${post.revision_seq.toString()}`
}
```

`Camavel_http.Contract_ts.generate` writes `scalars.ts`, `patch.ts`, `types.ts`, `routes.ts`, and `manifest.json` (with SHA-256 digests) deterministically with zero timestamps so `camavel contract:generate --check --json` runs cleanly in CI.
