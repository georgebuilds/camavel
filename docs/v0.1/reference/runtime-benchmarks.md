---
title: Runtime benchmarks
description: "Empirical macOS Apple M4 and Ubuntu 24.04 measurements for Camavel build footprints, warm dev reloads, Camavel_html compiles, cohttp-eio streaming, and Owned_eio pool cancellation."
---

<script setup lang="ts">
import snapshotData from '../snapshot-data.json'
const pins = snapshotData.pins
</script>

# Runtime benchmarks

All figures below were measured empirically on pinned toolchains (OCaml `{{ pins.ocaml }}`, Dune `{{ pins.dune }}`, Eio `{{ pins.eio }}`, Caqti `{{ pins.caqti }}`, `cohttp-eio` `{{ pins.cohttpEio }}`, PostgreSQL `{{ pins.postgres }}`, SQLite `3.54.1`) on macOS arm64 (Apple M4, 10 cores, 24 GiB RAM) and Ubuntu 24.04 Linux (8 vCPUs, 7.7 GiB RAM).

## 1. Build and incremental edit footprints

### macOS arm64 (Apple M4)

| Scenario | Wall-clock median | Wall-clock p95 | Peak RSS (MiB) |
| --- | --- | --- | --- |
| Cold workspace opam + Dune build | `319.67 s` (`2.31 s` cold Dune) | N/A (cold) | `563.16` (opam) / `149.66` (Dune) |
| Warm null rebuild (`@all @melange`) | `67.71 ms` | `68.77 ms` | `41.78` |
| Warm controller edit (`bin/main.bc`) | `182.46 ms` | `188.89 ms` | `80.16` |
| Warm controller edit (`bin/main.exe`) | `321.15 ms` | `330.60 ms` | `95.62` |
| Warm isolated S3 overlay edit | `220.84 ms` | `236.14 ms` | `35.97` |

### Ubuntu 24.04 Linux

| Scenario | Wall-clock median | Wall-clock p95 | Peak RSS (MiB) |
| --- | --- | --- | --- |
| Cold workspace deps + Dune build | `136.13 s` (`1.86 s` cold Dune) | N/A (cold) | `507.41` (opam) / `128.25` (Dune) |
| Warm null rebuild (`@all @melange`) | `59.58 ms` | `64.04 ms` | `43.61` |
| Warm controller edit (`bin/main.bc`) | `185.97 ms` | `197.90 ms` | `85.41` |
| Warm controller edit (`bin/main.exe`) | `328.22 ms` | `350.28 ms` | `81.38` |
| Warm isolated S3 overlay edit | `53.81 ms` | `59.66 ms` | `31.75` |

## 2. Live `camavel dev` reload latency and 50-swap stress

Measured across 5 warm trials per scenario on Apple M4 with `Dev_supervisor` (`--mode=proxy-unix-fd`, Dune RPC v1, dynamic bytecode linking, and direct `ocamlrun` spawning):

| Edit scenario | Recompiled `.ml` files | Compile median | Bytecode link median | Worker boot + first `200` | End-to-end edit-to-200 median |
| --- | --- | --- | --- | --- | --- |
| Controller body (`.mli` unchanged) | `1` | `38.98 ms` | `195.11 ms` | `64.91 ms` | `610.21 ms` |
| Server HTML view (`.mli` unchanged) | `1` | `33.85 ms` | `195.41 ms` | `62.54 ms` | `614.44 ms` |
| Model change (`0` `shared/` actions) | `1` | `29.27 ms` | `192.26 ms` | `63.07 ms` | `610.31 ms` |
| `-custom` (`byte_complete`) control | `1` | `40.06 ms` | `590.06 ms` (`3.02x` slower) | N/A | `710.72 ms` (Dune wall only) |

*(End-to-end edit-to-200 includes `~330 ms` of macOS FSEvents watcher latency plus incremental compile, link, and `~63 ms` worker boot.)*

Under a 50-swap concurrency stress run (20 concurrent Eio HTTP/1.1 keep-alive fibers, 3 injected compile-error overlays):

- `66,735` total HTTP requests completed with **`0` transport errors** and **`0` unintended `502`/`503` responses**.
- All `50/50` worker generations observed monotonically; `3/3` compile-error `500` overlays served and recovered automatically.
- Supervisor FD delta: `-2` (`49 -> 47` under load, `27 -> 27` idle); post-`SIGTERM` worker PIDs: `0`; leaked PostgreSQL sessions: `0`; RSS delta: `-3,680 KiB`.

## 3. Server HTML compile latency (`Camavel_html`)

- Added opam packages: **`0`** (`Stdlib` + `Camavel_shared` + `Camavel_http`).
- Warm `.cmo` compile median across 10 edits: **`80.9 ms`** (vs. `105.5 ms` for PPX JSX).
- Compiler diagnostic length on prop/route type errors: **`5` lines** (vs. `64` lines for `TyXML` content-model errors).
- Security fuzzing: `4 x 1,000` adversarial QCheck2 payloads passing in `0.108 s`.

## 4. HTTP streaming engine (`cohttp-eio`)

| Scenario | Measured result (`cohttp-eio`) |
| --- | --- |
| 16 MiB multipart streaming upload | `183.3 MiB/s` throughput, `1.73 MiB` peak RSS delta, `1.29 ms` concurrent `/healthz` p99 |
| 32 MiB early `413` rejection | `0.37 ms` max latency (`73,728` chunked bytes read) |
| 50x TCP `RST` mid-upload cancellation | `0.16 ms` max cancel (`0.11 ms` median), `0` FD delta, `0` fiber delta |
| 64 slowloris + 16 idle keep-alive | `2.07 s` max close, `100%` normal `200` rate (`9.56 ms` p99) |

## 5. Database pool cancellation and `LISTEN` latency (`Camavel_db`)

- **3 consecutive 1,000-cancellation runs on PostgreSQL 16 (`max_size = 4`):** `4/4` healthy slots, `0` leaked backends, `0` `idle in transaction` sessions, `0` orphaned rows across all 3 runs (`3,173` to `3,805 ms` per run).
- **Nested pool checkout detection (`Eio.Fiber.key`):** `0.0041 ms`.
- **`Pool.drain` under load:** `47.06 ms` (`in_use = 0`, `pg_stat_activity = 0`).
- **Dedicated `libpq` `LISTEN` job wakeup median:** `9.81 ms` standalone (`13.83 ms` integration suite) under a `10.0 s` poll fallback.
