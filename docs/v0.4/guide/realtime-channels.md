---
title: Realtime channels (SSE and WebSockets)
description: "Stream live updates over zero-extra-dependency Camavel_http.Realtime Server-Sent Events (SSE) and RFC 6455 WebSockets with Gate authorization, CSWSH Origin protection, bounded backpressure, and pluggable brokers."
---

<script setup lang="ts">
import { withBase } from 'vitepress'
</script>

# Realtime channels (SSE and WebSockets)

`Camavel_http.Realtime` provides production Server-Sent Events (SSE) and RFC 6455 WebSocket channels directly inside core `camavel_http` with zero additional opam dependencies. Handlers run in direct-style Eio, reuse `Camavel.Gate` for channel authorization, enforce strict `Origin` checks against Cross-Site WebSocket Hijacking (CSWSH), bound per-connection queues, and drain cleanly on `SIGTERM`.

## Typed channels and Gate authorization

Define channels with validated names (`^[a-z0-9][a-z0-9._:/-]{0,127}$`) and a `Camavel_shared.Contract.t` payload schema so server broadcasts stay aligned with your frontend types. Bridge any `Camavel.Gate` policy into `Realtime.Hub.create` using `Camavel.Gate.authorize_channel`:

```ocaml check
open Camavel_shared
open Camavel_http

type comment_event = {
  post_id : string;
  body : string;
}

let comment_contract : comment_event Contract.t =
  Contract.object_
    ~name:"CommentEvent"
    Contract.Obj.(
      make (fun post_id body -> { post_id; body })
      |> field "post_id" Contract.string (fun c -> c.post_id)
      |> field "body" Contract.string (fun c -> c.body))

let comment_channel ~post_id =
  Realtime.Channel.make
    ~name:("posts:" ^ post_id)
    ~event_name:"comment.created"
    ~contract:comment_contract

let make_hub () =
  let authorizer =
    Camavel.Gate.authorize_channel (fun ~principal ~channel ~request:_ ->
        let prefix = "users:" ^ Ids.User_id.to_string principal.user_id in
        if String.starts_with ~prefix channel || String.starts_with ~prefix:"posts:" channel
        then Camavel.Gate.Allow
        else Camavel.Gate.Deny "Channel access denied")
  in
  let config =
    {
      Realtime.Hub.default_config with
      allowed_origins = [ "https://app.example.com" ];
      max_queue_depth = 64;
      backpressure = Realtime.Hub.Disconnect_slow_consumer;
    }
  in
  Realtime.Hub.create ~config ~authorizer ()
```

## Serving SSE and WebSockets on `Camavel_http.Server`

`Camavel_http.Server` flushes SSE chunks immediately as each event arrives and supports raw HTTP/1.1 `101 Switching Protocols` upgrades through `Response.upgrade` without changing `Response.Body.t`.

```ocaml check
open Camavel_http

let sse_endpoint ~hub ~principal (req : Request.t) : Response.t =
  Realtime.sse ~hub ~channel:"posts:42" ~retry_ms:3000 ~principal req

let ws_endpoint ~hub ~principal (req : Request.t) : Response.t =
  Realtime.websocket ~hub ~initial_channels:[ "posts:42" ] ~principal req

let broadcast_comment ~hub ~clock ~post_id body =
  match
    Realtime.Channel.make
      ~name:("posts:" ^ post_id)
      ~event_name:"comment.created"
      ~contract:Camavel_shared.Contract.string
  with
  | Ok ch -> Realtime.Hub.publish hub ~clock ch body
  | Error msg -> Error msg
```

### Server-Sent Events (SSE)

- **Headers:** `Content-Type: text/event-stream; charset=utf-8`, `Cache-Control: no-cache, no-transform`, and `X-Accel-Buffering: no`.
- **Authorization:** Denied channels return HTTP `403 Forbidden` before opening a stream.
- **Resume:** Incoming `Last-Event-ID` headers replay buffered events after that ID in order (either from the broker replay buffer or a custom `?on_replay` callback). The in-memory broker keeps history for at most 1,024 channels without subscribers and discards the least recently used ones first. Use the Redis broker or `?on_replay` when clients must be able to resume after a long absence.
- **Liveness and drain:** Periodic `: keepalive\n\n` comments keep proxies open, and `Realtime.Hub.shutdown` (or `Server` `SIGTERM` drain) exits active streams cleanly and unsubscribes every listener. A stream or WebSocket whose client accepts no data for `IDLE_KEEPALIVE_TIMEOUT_SECONDS` is closed.

### RFC 6455 WebSockets

- **CSWSH protection:** Every upgrade validates the `Origin` header case-insensitively against `config.allowed_origins` (or the `Trusted_proxy`-resolved request origin when `allowed_origins` is empty). Missing or mismatched `Origin` headers fail closed with HTTP `403 Forbidden`.
- **Protocol enforcement:** Missing `Upgrade: websocket` / `Connection: Upgrade` returns `426 Upgrade Required`; malformed `Sec-WebSocket-Key` or unsupported `Sec-WebSocket-Version` returns `400 Bad Request`; unmasked client frames fail with close code `1002`; oversized messages exceeding `max_message_bytes` fail with `1009`.
- **Multiplexed JSON protocol:** Clients send `{"type":"subscribe","channel":"..."}` and `{"type":"unsubscribe","channel":"..."}` text frames. Every dynamic `subscribe` re-checks `hub`'s `authorizer` and returns either `{"type":"subscribed","channel":"..."}` or `{"type":"error","code":"forbidden",...}`.
- **Graceful drain:** Calling `Realtime.Hub.shutdown hub` or triggering server `SIGTERM` drain sends a `Close 1001 Going Away` frame to every connected WebSocket client before closing the socket.

## Scaling across multiple instances

By default, `Realtime.Hub.create` uses `Realtime.Broker.in_memory` for zero-dependency single-node deployments. To broadcast seamlessly across multiple application nodes without changing route handlers or channel definitions, pass `Camavel_driver_redis.Redis_broker.to_broker` as `~broker` to `Realtime.Hub.create`. See the [Redis and Valkey driver](/v0.4/guide/redis-and-valkey) guide for setup details.

Browse the full module signatures in the <a :href="withBase('/api/camavel_http/Camavel_http/Realtime/index.html')" target="_self"><code>Camavel_http.Realtime</code> API reference</a>.
