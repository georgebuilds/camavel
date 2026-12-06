type payload = {
  post_id : Starter_shared.Ids.Post_id.t;
  author_id : Starter_shared.Ids.User_id.t;
  version : int32;
}

let count_of_int32 n =
  match Starter_shared.Ids.Int32_count.of_int32 n with
  | Ok c -> c
  | Error msg -> failwith msg

let contract =
  Camavel_shared.Contract.object_ ~name:"NotifyPostPublishedPayload"
    (Camavel_shared.Contract.Obj.make (fun post_id author_id version_cnt ->
         {
           post_id;
           author_id;
           version = Starter_shared.Ids.Int32_count.to_int32 version_cnt;
         })
    |> Camavel_shared.Contract.Obj.field "post_id"
         (Camavel_shared.Contract.id (module Starter_shared.Ids.Post_id))
         (fun (p : payload) -> p.post_id)
    |> Camavel_shared.Contract.Obj.field "author_id"
         (Camavel_shared.Contract.id (module Starter_shared.Ids.User_id))
         (fun (p : payload) -> p.author_id)
    |> Camavel_shared.Contract.Obj.field "version"
         Camavel_shared.Contract.int32_count (fun (p : payload) ->
           count_of_int32 p.version))

let check_post_exists_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Starter_app.Jobs.Notify_post_published.check_post_exists_pg"
    ~module_path:"starter/app/jobs/notify_post_published.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? Caqti_type.string)
      @@ "SELECT id::text FROM posts WHERE id = ?::uuid")

let check_post_exists_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Starter_app.Jobs.Notify_post_published.check_post_exists_sqlite"
    ~module_path:"starter/app/jobs/notify_post_published.ml"
    Caqti_request.Infix.(
      (Caqti_type.string ->? Caqti_type.string)
      @@ "SELECT id FROM posts WHERE id = ?")

let recorded_keys : string list Atomic.t = Atomic.make []

let rec record_idempotent key =
  let cur = Atomic.get recorded_keys in
  if List.mem key cur then ()
  else if not (Atomic.compare_and_set recorded_keys cur (key :: cur)) then
    record_idempotent key

let deliveries () = List.rev (Atomic.get recorded_keys)
let clear_deliveries_for_test () = Atomic.set recorded_keys []

let handler pool (payload : payload) =
  let raw_post_id = Starter_shared.Ids.Post_id.to_string payload.post_id in
  let exists_res =
    Camavel_db.Tx.transaction pool (fun tx ->
        let found =
          match Camavel_db.Tx.dialect tx with
          | Camavel_db.Dialect.Postgres ->
              Camavel_db.Query.find_opt
                ~name:"notify_post_published.check_post_pg" tx
                check_post_exists_pg_req raw_post_id
          | Camavel_db.Dialect.Sqlite ->
              Camavel_db.Query.find_opt
                ~name:"notify_post_published.check_post_sqlite" tx
                check_post_exists_sqlite_req raw_post_id
        in
        Ok (Option.is_some found))
  in
  match exists_res with
  | Error () -> Error "Could not verify post existence"
  | Ok false -> Ok ()
  | Ok true ->
      let key =
        Printf.sprintf "post_published:%s:%ld" raw_post_id payload.version
      in
      record_idempotent key;
      Ok ()

let format_decode_errors (errs : Camavel_http.Contract_yojson.decode_error list)
    =
  errs
  |> List.map (fun (e : Camavel_http.Contract_yojson.decode_error) ->
      let p = String.concat "." e.path in
      if p = "" then e.message else p ^ ": " ^ e.message)
  |> String.concat "; "

let make_spec ?(lease_s = 30.0) () : payload Camavel_db.Jobs.spec =
  {
    name = "posts.notify_published";
    queue = "default";
    payload_version = 1;
    upcasters = [];
    contract;
    encode_json = Camavel_http.Contract_yojson.encode contract;
    decode_json =
      (fun json ->
        Camavel_http.Contract_yojson.decode contract json
        |> Result.map_error format_decode_errors);
    max_attempts = 5;
    lease_s;
    backoff =
      Camavel_db.Jobs.Exponential { base_s = 0.5; max_s = 30.0; jitter = false };
    handler;
  }

let spec = make_spec ()

let ensure_registered () =
  ignore (check_post_exists_pg_req, check_post_exists_sqlite_req)
