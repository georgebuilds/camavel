type t =
  | Empty
  | String of string
  | Stream of {
      length : int64 option;
      write : Eio.Flow.sink_ty Eio.Resource.t -> unit;
    }

let to_string = function
  | Empty -> ""
  | String s -> s
  | Stream { write; _ } ->
      let buf = Buffer.create 256 in
      let sink = Eio.Flow.buffer_sink buf in
      write (sink :> Eio.Flow.sink_ty Eio.Resource.t);
      Buffer.contents buf
