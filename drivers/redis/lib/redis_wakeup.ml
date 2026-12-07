(* MIT License. Redis/Valkey pub/sub worker wakeup hook for Camavel_db.Worker. *)

let queue_channel (cfg : Redis_config.t) queue =
  cfg.key_prefix ^ ":worker:q:" ^ queue

let notify_queue client ~queue =
  let ch = queue_channel (Redis_client.config client) queue in
  match Redis_client.publish client ~channel:ch ~payload:"1" with
  | Ok _ -> Ok ()
  | Error _ as err -> err

let worker_hook ~net ~clock ?tls_upgrader ~(config : Redis_config.t) () :
    Camavel_db.Worker.wakeup_hook =
  let generic_net = (net :> [ `Generic ] Eio.Net.ty Eio.Resource.t) in
  fun ~sw ~queues ~stop ~on_wakeup ~on_ready ->
    match
      Redis_client.Subscriber.start ~sw ~net:generic_net ~clock ?tls_upgrader
        ~config
        ~on_message:(fun ~channel:_ ~payload:_ -> on_wakeup ())
        ()
    with
    | Error _ -> on_ready ()
    | Ok sub ->
        Fun.protect
          ~finally:(fun () ->
            Eio.Cancel.protect (fun () -> Redis_client.Subscriber.close sub))
          (fun () ->
            List.iter
              (fun q ->
                ignore
                  (Redis_client.Subscriber.subscribe sub
                     (queue_channel config q)))
              queues;
            on_ready ();
            Eio.Promise.await stop)
