(** Structured database exceptions and error helpers including
    [Record_not_found] and closed-transaction diagnostics. *)

(** {1 Types and operations} *)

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

val pp_not_found : Format.formatter -> not_found -> unit
val extract_cause : [< Caqti_error.t ] -> Caqti_error.cause option
val raise_caqti : ?query_name:string -> [< Caqti_error.t ] -> 'a
