type t = { namespace : string; directory : string }

val make : ?namespace:string -> directory:string -> unit -> t
