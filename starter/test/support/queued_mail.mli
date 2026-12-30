val run : Camavel.Env.t -> int
(** Runs every job waiting on the [mail] queue, as a worker would, and returns
    how many ran. Raises [Failure] when a job fails. *)
