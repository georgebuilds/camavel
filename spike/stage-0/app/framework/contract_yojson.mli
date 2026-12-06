type decode_error = {
  path : string list;
  message : string;
}

val encode : 'a Shared.Contract.t -> 'a -> Yojson.Safe.t
val decode : 'a Shared.Contract.t -> Yojson.Safe.t -> ('a, decode_error list) result
