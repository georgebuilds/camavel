(** HTTP request and response body representations supporting buffered strings
    and streaming Eio flows. *)

(** {1 Types and operations} *)

type t =
  | Empty
  | String of string
  | Stream of {
      length : int64 option;
      write : Eio.Flow.sink_ty Eio.Resource.t -> unit;
    }

val to_string : t -> string
