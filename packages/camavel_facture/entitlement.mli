(** Subscription entitlement requirements and database evaluation helpers. *)

(** {1 Requirements} *)

type requirement =
  | Subscribed of { name : string; allow_grace : bool }
  | Has_price of { name : string; price : Ids.Price_id.t; allow_grace : bool }
  | Any_active of { allow_grace : bool }
  | Custom of
      (Store.customer option -> Subscription.t list -> now:Ptime.t -> bool)

val subscribed : ?name:string -> ?allow_grace:bool -> unit -> requirement
(** Requires a valid subscription in the named slot (defaults to ["default"] and
    [allow_grace = true]). *)

val has_price :
  ?name:string -> ?allow_grace:bool -> Ids.Price_id.t -> requirement
(** Requires a valid subscription in the named slot that includes the given
    price. *)

val any_active : ?allow_grace:bool -> unit -> requirement
(** Requires at least one valid subscription in any slot, or an active customer
    generic trial. *)

(** {1 Evaluation} *)

val satisfies :
  now:Ptime.t ->
  customer:Store.customer option ->
  subscriptions:Subscription.t list ->
  requirement ->
  bool

val check :
  Camavel_db.Pool.t ->
  now:Ptime.t ->
  owner:Billable.owner ->
  requirement ->
  bool

val check_tx :
  Camavel_db.Tx.t -> now:Ptime.t -> owner:Billable.owner -> requirement -> bool
