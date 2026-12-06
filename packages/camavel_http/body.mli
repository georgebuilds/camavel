type t =
  | Empty
  | String of string
  | Stream of {
      length : int64 option;
      write : Eio.Flow.sink_ty Eio.Resource.t -> unit;
    }

val to_string : t -> string
