---
title: Reloads and module boundaries
description: "How .mli interface cutoffs, Dune RPC v1, dynamic bytecode linking via ocamlrun, and proxy-unix-fd handoff keep camavel dev reloads near 610 ms with zero dropped requests."
---

# Reloads and module boundaries

Fast feedback loops matter as much as strong static types. `camavel dev` achieves roughly `610 ms` median warm edit-to-200 reloads on Apple Silicon (including OS file-watcher latency) and zero dropped HTTP requests across 50 consecutive reloads by combining four OCaml and Dune mechanics.

## 1. Explicit `.mli` interface cutoffs

OCaml's separate compilation model only recompiles downstream modules when a dependency's compiled interface (`.cmi`) changes. Because Camavel enforces explicit `.mli` files across framework packages (`-w +70 -warn-error +70`) and scaffolds `.mli`/`.ml` pairs via `camavel make:*`, editing the body of `app/http/controllers/posts.ml` or `app/views/posts_html.ml` without altering its `.mli` recompiles exactly **1** `.ml` file.

## 2. Dynamic C-stub bytecode linking + direct `ocamlrun`

In development, `camavel dev` builds `bin/main.bc` (dynamic bytecode linked against opam `stublibs`) rather than `-custom` (`byte_complete`) or native `ocamlopt` executables:

- Dynamic bytecode linking takes `~195 ms` vs. `~590 ms` for `-custom` Mach-O executables (`3.02x` faster link).
- `Dev_supervisor` resolves `ocamlrun` once at startup and spawns `[ ocamlrun; "_build/default/.../main.bc" ]` directly, bypassing the `#!/bin/sh` launcher wrapper and avoiding macOS first-exec vnode scanning (`~63 ms` worker boot to `READY\n`).

## 3. Single Dune watch process over Dune RPC v1

Running `dune build` repeatedly fights over `_build/.lock`. Instead, `Dev_supervisor` launches one `dune build --watch` process (excluding `storage` and `node_modules`) and subscribes to build progress and diagnostics over `_build/.rpc/dune` using `Dune_rpc.V1`.

## 4. `proxy-unix-fd` zero-drop cutover and compile overlays

In the default `--mode=proxy-unix-fd` transport:

- `Dev_supervisor` owns the public TCP listener permanently.
- Each freshly built worker generation receives a private Unix domain socket (`CAMAVEL_LISTEN_FD`) and a readiness pipe (`CAMAVEL_READY_FD`).
- Once the new worker writes `READY\n`, the supervisor switches routing atomically and sends `SIGTERM` to the retired worker so in-flight requests drain cleanly.
- If a build fails, the supervisor serves an HTML or JSON `500` diagnostic overlay immediately (pushing live recovery events over `/_dev/events` SSE) rather than serving stale `200 OK` responses from an older worker.
