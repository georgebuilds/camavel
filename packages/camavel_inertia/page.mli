type t = {
  component : string;
  props : Yojson.Safe.t;
  url : string;
  version : string;
}

val make :
  component:string -> props:Yojson.Safe.t -> url:string -> version:string -> t

val to_yojson : t -> Yojson.Safe.t
