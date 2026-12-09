(** Typed realtime channel names, events, and authorization callback types. *)

(** {1 Types and operations} *)

type auth_decision = [ `Allow | `Deny of string ]

type authorizer =
  principal:Session.Principal.t ->
  channel:string ->
  request:Request.t ->
  auth_decision

type name = private string

val validate_name : string -> (name, string) result
(** Accepts [^[a-z0-9][a-z0-9._:/-]{0,127}$]; rejects empty strings, whitespace,
    wildcards ([*], [?]), NUL, and control characters. *)

val name_to_string : name -> string

val is_valid_event_name : string -> bool
(** Accepts 1..128 bytes without ASCII control characters. *)

type 'a t = {
  name : name;
  event_name : string;
  contract : 'a Camavel_shared.Contract.t;
}

val make :
  name:string ->
  event_name:string ->
  contract:'a Camavel_shared.Contract.t ->
  ('a t, string) result

type event = {
  id : string;
  channel : string;
  event_name : string;
  data_json : Yojson.Safe.t;
  published_at_s : float;
}

val event_to_yojson : event -> Yojson.Safe.t
val event_of_yojson : Yojson.Safe.t -> (event, string) result
