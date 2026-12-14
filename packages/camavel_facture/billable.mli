(** Dual billable owner identifiers supporting both individual users and
    organizations/workspaces from Phase 1.

    Stored in [billing_customers] as [(owner_kind, owner_id)] paired with a
    nullable [user_id REFERENCES users(id) ON DELETE SET NULL] foreign key for
    clean GDPR erasure. *)

(** {1 Types and constructors} *)

type owner = private
  | User of Camavel_shared.Ids.User_id.t
  | Org of { kind : string; id : string }

val user : Camavel_shared.Ids.User_id.t -> owner

val org : ?kind:string -> string -> (owner, string) result
(** Constructs an organization or workspace billable owner. [kind] defaults to
    ["organization"] and must be 1..64 lowercase ASCII slug characters distinct
    from ["user"]. [id] must be 1..255 printable ASCII characters without
    whitespace or control bytes. *)

val org_exn : ?kind:string -> string -> owner
(** Like {!org}, raising [Invalid_argument] on invalid input. *)

val of_principal : Camavel_http.Session.Principal.t -> owner
(** Convenience projection for single-user applications. *)

val of_verified_principal : Camavel_http.Session.Verified_principal.t -> owner
(** Convenience projection from a verified principal. *)

(** {1 Persistence projections} *)

val owner_kind : owner -> string
val owner_id : owner -> string
val user_id_opt : owner -> Camavel_shared.Ids.User_id.t option
val of_columns : owner_kind:string -> owner_id:string -> (owner, string) result
val equal : owner -> owner -> bool
val compare : owner -> owner -> int
val pp : Format.formatter -> owner -> unit
