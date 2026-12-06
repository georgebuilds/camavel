(** Namespaced filesystem directory descriptors for locating ordered SQL
    migration files and dialect companions. *)

(** {1 Types and operations} *)

type t = { namespace : string; directory : string }

val make : ?namespace:string -> directory:string -> unit -> t
