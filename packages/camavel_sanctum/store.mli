(** Dual-dialect storage for personal access tokens and their audit events. *)

(** {1 Enumerations} *)

type origin = Settings | Cli | Password | Device

val origin_to_string : origin -> string
val origin_of_string : string -> origin option

type revocation_reason =
  | Owner
  | Operator
  | Password_reset
  | Origin_revoked
  | Rotated
  | Signed_out_everywhere

val revocation_reason_to_string : revocation_reason -> string
val revocation_reason_of_string : string -> revocation_reason option

type event_kind =
  | Created
  | First_used
  | Revoked
  | Rotated
  | Refused_ability
  | Refused_revoked
  | Refused_expired
  | Refused_wrong_secret

val event_kind_to_string : event_kind -> string
val event_kind_of_string : string -> event_kind option

(** {1 Records} *)

type token = {
  id : string;
  user_id : Camavel_shared.Ids.User_id.t;
  name : string;
  lookup_id : string;
  token_hash : string;
  abilities : string list;
  origin : origin;
  origin_ref : string option;
  created_at : Ptime.t;
  expires_at : Ptime.t;
  last_used_at : Ptime.t option;
  revoked_at : Ptime.t option;
  revoked_reason : revocation_reason option;
  last_used_ip : string option;
  last_used_user_agent : string option;
}

type event = {
  id : int64;
  token_id : string option;
  user_id : Camavel_shared.Ids.User_id.t option;
  lookup_id : string option;
  event : event_kind;
  actor : string;
  detail : Yojson.Safe.t;
  ip : string option;
  occurred_at : Ptime.t;
}

(** {1 Migration} *)

module Migration : sig
  val postgres_sql : string
  val sqlite_sql : string
  val source : directory:string -> Camavel_migrations.Migration_source.t
end

(** {1 Queries} *)

val insert :
  Camavel_db.Tx.t ->
  id:string ->
  user_id:Camavel_shared.Ids.User_id.t ->
  name:string ->
  lookup_id:string ->
  token_hash:string ->
  abilities:string list ->
  origin:origin ->
  ?origin_ref:string ->
  created_at:Ptime.t ->
  expires_at:Ptime.t ->
  ?last_used_ip:string ->
  ?last_used_user_agent:string ->
  unit ->
  token

val find_by_id : Camavel_db.Pool.t -> string -> token option
val find_by_lookup_id : Camavel_db.Pool.t -> string -> token option

val list_for_user :
  Camavel_db.Pool.t -> Camavel_shared.Ids.User_id.t -> token list

val list_all : Camavel_db.Pool.t -> token list
(** Every token row, newest first. *)

val find_user_email_by_id :
  Camavel_db.Pool.t -> Camavel_shared.Ids.User_id.t -> string option
(** Resolves the current owner email for a token. *)

val revoke :
  Camavel_db.Tx.t ->
  now:Ptime.t ->
  id:string ->
  reason:revocation_reason ->
  bool

val revoke_by_origin_ref :
  Camavel_db.Tx.t ->
  now:Ptime.t ->
  user_id:Camavel_shared.Ids.User_id.t ->
  origin_ref:string ->
  int

val revoke_all_for_user :
  Camavel_db.Tx.t ->
  now:Ptime.t ->
  user_id:Camavel_shared.Ids.User_id.t ->
  reason:revocation_reason ->
  actor:string ->
  ?detail:Yojson.Safe.t ->
  unit ->
  (string * string) list
(** Revokes the owner’s unrevoked tokens and inserts one event per changed row
    in the same transaction. Returns the changed [(id, lookup_id)] pairs. *)

val revoke_for_password_reset :
  Camavel_db.Tx.t -> now:Ptime.t -> user_id:Camavel_shared.Ids.User_id.t -> unit
(** Revokes the user's unrevoked tokens with reason [Password_reset] and writes
    one [Revoked] audit event for each changed token in the supplied
    transaction. *)

val touch_last_used :
  Camavel_db.Tx.t ->
  now:Ptime.t ->
  window_s:int ->
  id:string ->
  ?ip:string ->
  ?user_agent:string ->
  unit ->
  bool
(** Conditional update: writes only when [last_used_at] is null or older than
    [now - window_s], returning [true] when a row was updated. *)

val active_count :
  Camavel_db.Pool.t -> now:Ptime.t -> Camavel_shared.Ids.User_id.t -> int

val retention_cutoff : now:Ptime.t -> retention_days:int -> Ptime.t option
(** Subtracts whole days, returning [None] for a negative duration or a cutoff
    outside the supported range. *)

val count_prunable :
  Camavel_db.Pool.t ->
  now:Ptime.t ->
  retention_days:int ->
  event_retention_days:int ->
  int * int
(** Counts eligible [(tokens, events)] in one database snapshot. *)

val prune : Camavel_db.Tx.t -> now:Ptime.t -> retention_days:int -> int
val prune_events : Camavel_db.Tx.t -> now:Ptime.t -> retention_days:int -> int

val insert_event :
  Camavel_db.Tx.t ->
  ?token_id:string ->
  ?user_id:Camavel_shared.Ids.User_id.t ->
  ?lookup_id:string ->
  event:event_kind ->
  actor:string ->
  ?detail:Yojson.Safe.t ->
  ?ip:string ->
  occurred_at:Ptime.t ->
  unit ->
  int64

val list_events_for_token :
  Camavel_db.Pool.t -> token_id:string -> limit:int -> event list

val ensure_registered : unit -> unit
