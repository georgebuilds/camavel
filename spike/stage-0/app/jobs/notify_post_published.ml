type payload = {
  post_id : Shared.Ids.Post_id.t;
  author_id : Shared.Ids.User_id.t;
  version : int32;
}

let count_of_int32 n =
  match Shared.Ids.Int32_count.of_int32 n with
  | Ok c -> c
  | Error msg -> failwith msg

let contract =
  Shared.Contract.object_ ~name:"NotifyPostPublishedPayload"
    (Shared.Contract.Obj.make (fun post_id author_id version_cnt ->
       {
         post_id;
         author_id;
         version = Shared.Ids.Int32_count.to_int32 version_cnt;
       })
    |> Shared.Contract.Obj.field "post_id"
         (Shared.Contract.id (module Shared.Ids.Post_id))
         (fun (p : payload) -> p.post_id)
    |> Shared.Contract.Obj.field "author_id"
         (Shared.Contract.id (module Shared.Ids.User_id))
         (fun (p : payload) -> p.author_id)
    |> Shared.Contract.Obj.field "version" Shared.Contract.int32_count
         (fun (p : payload) -> count_of_int32 p.version))

let check_post_exists_pg_req =
  Framework.Db.Query_registry.register
    ~dialects:`Postgres_only
    ~name:"App.Jobs.Notify_post_published.check_post_exists_pg"
    ~module_path:"app/jobs/notify_post_published.ml"
    Caqti_request.Infix.(
      Caqti_type.string ->? Caqti_type.string
      @@ "SELECT id::text FROM posts WHERE id = ?::uuid")

let check_post_exists_sqlite_req =
  Framework.Db.Query_registry.register
    ~dialects:`Sqlite_only
    ~name:"App.Jobs.Notify_post_published.check_post_exists_sqlite"
    ~module_path:"app/jobs/notify_post_published.ml"
    Caqti_request.Infix.(
      Caqti_type.string ->? Caqti_type.string
      @@ "SELECT id FROM posts WHERE id = ?")

let post_updated_at_pg_req =
  Framework.Db.Query_registry.register
    ~dialects:`Postgres_only
    ~name:"App.Jobs.Notify_post_published.post_updated_at_pg"
    ~module_path:"app/jobs/notify_post_published.ml"
    Caqti_request.Infix.(
      Caqti_type.string ->? Caqti_type.ptime
      @@ "SELECT updated_at FROM posts WHERE id = ?::uuid")

let recorded_keys : string list Atomic.t = Atomic.make []
let recorded_latencies : float list Atomic.t = Atomic.make []

let rec record_idempotent key =
  let cur = Atomic.get recorded_keys in
  if List.mem key cur then
    ()
  else if not (Atomic.compare_and_set recorded_keys cur (key :: cur)) then
    record_idempotent key

let rec record_latency ms =
  let cur = Atomic.get recorded_latencies in
  if not (Atomic.compare_and_set recorded_latencies cur (ms :: cur)) then
    record_latency ms

let deliveries () = List.rev (Atomic.get recorded_keys)
let delivery_latencies_ms () = List.rev (Atomic.get recorded_latencies)

let clear_deliveries_for_test () =
  Atomic.set recorded_keys [];
  Atomic.set recorded_latencies []

let handler pool (payload : payload) =
  let raw_post_id = Shared.Ids.Post_id.to_string payload.post_id in
  let exists_res =
    Framework.Db.transaction pool (fun tx ->
      let found =
        match Framework.Db.Tx.dialect tx with
        | Framework.Db.Postgres ->
            let row =
              Framework.Db.find_opt ~name:"Notify_post_published.check_post_pg"
                tx check_post_exists_pg_req raw_post_id
            in
            (match
               Framework.Db.find_opt ~name:"Notify_post_published.updated_at_pg"
                 tx post_updated_at_pg_req raw_post_id
             with
             | Some ts ->
                 let span = Ptime.diff (Ptime_clock.now ()) ts in
                 let ms = Ptime.Span.to_float_s span *. 1000.0 in
                 if ms >= 0.0 then record_latency ms
             | None -> ());
            row
        | Framework.Db.Sqlite ->
            Framework.Db.find_opt
              ~name:"Notify_post_published.check_post_sqlite" tx
              check_post_exists_sqlite_req raw_post_id
      in
      Ok (Option.is_some found))
  in
  match exists_res with
  | Error () -> Error "Failed to verify post existence"
  | Ok false ->
      (* Deleted entity: complete gracefully without side effects. *)
      Ok ()
  | Ok true ->
      let idempotency_key =
        Printf.sprintf "post_published:%s:%ld" raw_post_id payload.version
      in
      record_idempotent idempotency_key;
      Ok ()

let make_spec ?(lease_s = 30.0) () : payload Framework.Jobs.spec =
  {
    name = "posts.notify_published";
    queue = "default";
    payload_version = 1;
    contract;
    max_attempts = 5;
    lease_s;
    backoff =
      Framework.Jobs.Exponential
        { base_s = 0.5; max_s = 30.0; jitter = false };
    handler;
  }

let spec = make_spec ()
