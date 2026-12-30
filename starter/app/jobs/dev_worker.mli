val run : Camavel.Env.t -> stop:unit Eio.Promise.t -> unit
(** Runs [default] and [mail] queue jobs inside the development web server until
    [stop] resolves. Production runs [camavel queue:work] as a separate process.
*)
