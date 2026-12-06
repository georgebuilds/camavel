type failed_record = {
  id : int64;
  original_job_id : int64;
  queue : string;
  job_name : string;
  payload_version : int;
  payload_json : string;
  last_error : string;
  failed_at : Ptime.t;
}

type retried_item = {
  failed_job_id : int64;
  original_job_id : int64;
  new_job_id : int64;
  queue : string;
  job_name : string;
  payload_version : int;
}

let parse_sqlite_ts s =
  match Ptime.of_rfc3339 s with
  | Ok (t, _, _) -> t
  | Error _ -> (
      match Ptime.of_rfc3339 (s ^ "Z") with
      | Ok (t, _, _) -> t
      | Error _ -> Ptime.epoch)

let pg_failed_row_type =
  let open Caqti_type in
  t2 (t4 int64 int64 string string) (t4 int32 string string ptime)

let sqlite_failed_row_type =
  let open Caqti_type in
  t2 (t4 int64 int64 string string) (t4 int32 string string string)

let record_of_pg_row
    ( (id, original_job_id, queue, job_name),
      (payload_version, payload_json, last_error, failed_at) ) =
  {
    id;
    original_job_id;
    queue;
    job_name;
    payload_version = Int32.to_int payload_version;
    payload_json;
    last_error;
    failed_at;
  }

let record_of_sqlite_row
    ( (id, original_job_id, queue, job_name),
      (payload_version, payload_json, last_error, failed_at) ) =
  {
    id;
    original_job_id;
    queue;
    job_name;
    payload_version = Int32.to_int payload_version;
    payload_json;
    last_error;
    failed_at = parse_sqlite_ts failed_at;
  }

let list_pg_req =
  Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_db.Failed_jobs.list_pg"
    ~module_path:"packages/camavel_db/failed_jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t3 (option string) (option string) int64)
      ->* pg_failed_row_type
      @@ "SELECT id, original_job_id, queue, job_name, payload_version, \
          payload::text, last_error, failed_at FROM failed_jobs WHERE (?::text \
          IS NULL OR queue = ?::text) ORDER BY failed_at DESC, id DESC LIMIT ?")

let list_sqlite_req =
  Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_db.Failed_jobs.list_sqlite"
    ~module_path:"packages/camavel_db/failed_jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t3 (option string) (option string) int64)
      ->* sqlite_failed_row_type
      @@ "SELECT id, original_job_id, queue, job_name, payload_version, \
          payload, last_error, failed_at FROM failed_jobs WHERE (? IS NULL OR \
          queue = ?) ORDER BY failed_at DESC, id DESC LIMIT ?")

let find_by_id_pg_req =
  Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_db.Failed_jobs.find_by_id_pg"
    ~module_path:"packages/camavel_db/failed_jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.int64 ->? pg_failed_row_type)
      @@ "SELECT id, original_job_id, queue, job_name, payload_version, \
          payload::text, last_error, failed_at FROM failed_jobs WHERE id = ?")

let find_by_id_sqlite_req =
  Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_db.Failed_jobs.find_by_id_sqlite"
    ~module_path:"packages/camavel_db/failed_jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.int64 ->? sqlite_failed_row_type)
      @@ "SELECT id, original_job_id, queue, job_name, payload_version, \
          payload, last_error, failed_at FROM failed_jobs WHERE id = ?")

let delete_for_retry_one_pg_req =
  Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_db.Failed_jobs.delete_for_retry_one_pg"
    ~module_path:"packages/camavel_db/failed_jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.int64 ->? pg_failed_row_type)
      @@ "DELETE FROM failed_jobs WHERE id = ? RETURNING id, original_job_id, \
          queue, job_name, payload_version, payload::text, last_error, \
          failed_at")

let delete_for_retry_one_sqlite_req =
  Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_db.Failed_jobs.delete_for_retry_one_sqlite"
    ~module_path:"packages/camavel_db/failed_jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.int64 ->? sqlite_failed_row_type)
      @@ "DELETE FROM failed_jobs WHERE id = ? RETURNING id, original_job_id, \
          queue, job_name, payload_version, payload, last_error, failed_at")

let delete_for_retry_all_pg_req =
  Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_db.Failed_jobs.delete_for_retry_all_pg"
    ~module_path:"packages/camavel_db/failed_jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 (option string) (option string)) ->* pg_failed_row_type)
      @@ "DELETE FROM failed_jobs WHERE (?::text IS NULL OR queue = ?::text) \
          RETURNING id, original_job_id, queue, job_name, payload_version, \
          payload::text, last_error, failed_at")

let delete_for_retry_all_sqlite_req =
  Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_db.Failed_jobs.delete_for_retry_all_sqlite"
    ~module_path:"packages/camavel_db/failed_jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t2 (option string) (option string))
      ->* sqlite_failed_row_type
      @@ "DELETE FROM failed_jobs WHERE (? IS NULL OR queue = ?) RETURNING id, \
          original_job_id, queue, job_name, payload_version, payload, \
          last_error, failed_at")

let requeue_pg_req =
  Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_db.Failed_jobs.requeue_pg"
    ~module_path:"packages/camavel_db/failed_jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t5 string string int32 string int32) ->! Caqti_type.int64)
      @@ "INSERT INTO jobs (queue, job_name, payload_version, payload, \
          attempts, max_attempts, available_at, leased_until, leased_by) \
          VALUES (?, ?, ?, ?::jsonb, 0, ?, now(), NULL, NULL) RETURNING id")

let requeue_sqlite_req =
  Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_db.Failed_jobs.requeue_sqlite"
    ~module_path:"packages/camavel_db/failed_jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t5 string string int32 string int32) ->! Caqti_type.int64)
      @@ "INSERT INTO jobs (queue, job_name, payload_version, payload, \
          attempts, max_attempts, available_at, leased_until, leased_by) \
          VALUES (?, ?, ?, ?, 0, ?, strftime('%Y-%m-%dT%H:%M:%fZ', 'now'), \
          NULL, NULL) RETURNING id")

let list pool ?queue ?(limit = 50) () =
  let clamped = Int64.of_int (max 1 (min 500 limit)) in
  match Pool.dialect pool with
  | Dialect.Postgres ->
      Query.On_pool.collect_list ~name:"Camavel_db.Failed_jobs.list_pg" pool
        list_pg_req (queue, queue, clamped)
      |> List.map record_of_pg_row
  | Dialect.Sqlite ->
      Query.On_pool.collect_list ~name:"Camavel_db.Failed_jobs.list_sqlite" pool
        list_sqlite_req (queue, queue, clamped)
      |> List.map record_of_sqlite_row

let find_by_id pool id =
  match Pool.dialect pool with
  | Dialect.Postgres ->
      Query.On_pool.find_opt ~name:"Camavel_db.Failed_jobs.find_by_id_pg" pool
        find_by_id_pg_req id
      |> Option.map record_of_pg_row
  | Dialect.Sqlite ->
      Query.On_pool.find_opt ~name:"Camavel_db.Failed_jobs.find_by_id_sqlite"
        pool find_by_id_sqlite_req id
      |> Option.map record_of_sqlite_row

let requeue_record tx ~max_attempts (rec_ : failed_record) =
  let eff_max = Int32.of_int (max 1 max_attempts) in
  let new_job_id =
    match Tx.dialect tx with
    | Dialect.Postgres ->
        Query.find ~name:"Camavel_db.Failed_jobs.requeue_pg" tx requeue_pg_req
          ( rec_.queue,
            rec_.job_name,
            Int32.of_int rec_.payload_version,
            rec_.payload_json,
            eff_max )
    | Dialect.Sqlite ->
        Query.find ~name:"Camavel_db.Failed_jobs.requeue_sqlite" tx
          requeue_sqlite_req
          ( rec_.queue,
            rec_.job_name,
            Int32.of_int rec_.payload_version,
            rec_.payload_json,
            eff_max )
  in
  {
    failed_job_id = rec_.id;
    original_job_id = rec_.original_job_id;
    new_job_id;
    queue = rec_.queue;
    job_name = rec_.job_name;
    payload_version = rec_.payload_version;
  }

let retry_one pool ?(max_attempts = 5) ~failed_job_id () =
  Tx.transaction ~sqlite_mode:`Immediate pool (fun tx ->
      let deleted_opt =
        match Tx.dialect tx with
        | Dialect.Postgres ->
            Query.find_opt
              ~name:"Camavel_db.Failed_jobs.delete_for_retry_one_pg" tx
              delete_for_retry_one_pg_req failed_job_id
            |> Option.map record_of_pg_row
        | Dialect.Sqlite ->
            Query.find_opt
              ~name:"Camavel_db.Failed_jobs.delete_for_retry_one_sqlite" tx
              delete_for_retry_one_sqlite_req failed_job_id
            |> Option.map record_of_sqlite_row
      in
      match deleted_opt with
      | None -> Error (`Not_found failed_job_id)
      | Some rec_ ->
          let item = requeue_record tx ~max_attempts rec_ in
          Query.notify tx ~channel:"camavel_jobs" ~payload:item.queue;
          Ok item)

let retry_all pool ?queue ?(max_attempts = 5) () =
  let res =
    Tx.transaction ~sqlite_mode:`Immediate pool (fun tx ->
        let rows =
          match Tx.dialect tx with
          | Dialect.Postgres ->
              Query.collect_list
                ~name:"Camavel_db.Failed_jobs.delete_for_retry_all_pg" tx
                delete_for_retry_all_pg_req (queue, queue)
              |> List.map record_of_pg_row
          | Dialect.Sqlite ->
              Query.collect_list
                ~name:"Camavel_db.Failed_jobs.delete_for_retry_all_sqlite" tx
                delete_for_retry_all_sqlite_req (queue, queue)
              |> List.map record_of_sqlite_row
        in
        let sorted =
          List.sort
            (fun (a : failed_record) (b : failed_record) ->
              Int64.compare a.id b.id)
            rows
        in
        let items = List.map (requeue_record tx ~max_attempts) sorted in
        let seen_queues = Hashtbl.create 8 in
        List.iter
          (fun (it : retried_item) ->
            if not (Hashtbl.mem seen_queues it.queue) then (
              Hashtbl.add seen_queues it.queue ();
              Query.notify tx ~channel:"camavel_jobs" ~payload:it.queue))
          items;
        Ok items)
  in
  match res with Ok items -> items | Error () -> []

let ensure_registered () =
  ignore
    ( list_pg_req,
      list_sqlite_req,
      find_by_id_pg_req,
      find_by_id_sqlite_req,
      delete_for_retry_one_pg_req,
      delete_for_retry_one_sqlite_req,
      delete_for_retry_all_pg_req,
      delete_for_retry_all_sqlite_req,
      requeue_pg_req,
      requeue_sqlite_req )
