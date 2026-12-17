type not_found = { resource : string; id : string }

exception
  Db_error of {
    caqti_error : Caqti_error.t;
    cause : Caqti_error.cause option;
    query_name : string option;
  }

exception Record_not_found of not_found
exception Tx_closed of { tx_id : int64; op : string }

exception
  Tx_concurrent_use of { tx_id : int64; op : string; active_op : string }

exception
  Nested_pool_checkout of { active_tx_id : int64; attempted_op : string }

exception Pool_acquire_timeout of { max_size : int; timeout_s : float }
exception Pool_draining
exception Uncertain_commit of { tx_id : int64; cause : exn }
exception Sqlite_version_too_old of { current : string; minimum : string }

let pp_not_found fmt nf =
  Format.fprintf fmt "%s(%s) not found" nf.resource nf.id

let () =
  Printexc.register_printer (function
    | Db_error { caqti_error; query_name; _ } ->
        Some
          (Printf.sprintf "Camavel_db.Error.Db_error(query=%s, %s)"
             (Option.value query_name ~default:"<unnamed>")
             (Caqti_error.show caqti_error))
    | Record_not_found nf ->
        Some
          (Printf.sprintf "Camavel_db.Error.Record_not_found(%s:%s)" nf.resource
             nf.id)
    | Tx_closed { tx_id; op } ->
        Some
          (Printf.sprintf "Camavel_db.Error.Tx_closed(tx=%Ld, op=%s)" tx_id op)
    | Tx_concurrent_use { tx_id; op; active_op } ->
        Some
          (Printf.sprintf
             "Camavel_db.Error.Tx_concurrent_use(tx=%Ld, op=%s, active=%s)"
             tx_id op active_op)
    | Nested_pool_checkout { active_tx_id; attempted_op } ->
        Some
          (Printf.sprintf
             "Camavel_db.Error.Nested_pool_checkout(active_tx=%Ld, \
              attempted=%s)"
             active_tx_id attempted_op)
    | Pool_acquire_timeout { max_size; timeout_s } ->
        Some
          (Printf.sprintf
             "Camavel_db.Error.Pool_acquire_timeout(max_size=%d, timeout=%.2fs)"
             max_size timeout_s)
    | Pool_draining -> Some "Camavel_db.Error.Pool_draining"
    | Uncertain_commit { tx_id; cause } ->
        Some
          (Printf.sprintf "Camavel_db.Error.Uncertain_commit(tx=%Ld, cause=%s)"
             tx_id (Printexc.to_string cause))
    | Sqlite_version_too_old { current; minimum } ->
        Some
          (Printf.sprintf
             "Camavel_db.Error.Sqlite_version_too_old(linked SQLite %s is too \
              old; Camavel requires SQLite >= %s because queries use \
              RETURNING; upgrade libsqlite3)"
             current minimum)
    | _ -> None)

let extract_cause (err : [< Caqti_error.t ]) : Caqti_error.cause option =
  match (err :> Caqti_error.t) with
  | (`Request_failed _ | `Response_failed _) as q -> Some (Caqti_error.cause q)
  | _ -> None

let raise_caqti ?query_name (err : [< Caqti_error.t ]) =
  let cause = extract_cause err in
  raise (Db_error { caqti_error = (err :> Caqti_error.t); cause; query_name })
