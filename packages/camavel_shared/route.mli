(** Bidirectional access-indexed GADT routes encoding URL parameters, HTTP
    methods, and authentication levels at compile time. *)

(** {1 Modules and types} *)

module Auth : sig
  type public = Public
  type authenticated = Authenticated
  type verified = Verified

  type _ level =
    | Public : public level
    | Authenticated : authenticated level
    | Verified : verified level

  val level_to_string : _ level -> string
end

module Method : sig
  type t = GET | POST | PUT | PATCH | DELETE | HEAD | OPTIONS | QUERY

  val to_string : t -> string
  val of_string : string -> t option
  val is_state_changing : t -> bool
end

module Group : sig
  type t = Web | Api

  val to_string : t -> string
  val of_string : string -> t option
end

module Param : sig
  type 'a t = {
    name : string;
    ts_type : string;
    encode : 'a -> string;
    decode : string -> ('a, string) result;
  }

  val id : name:string -> (module Ids.BRANDED_ID with type t = 'a) -> 'a t
  val string : name:string -> string t
  val int32_count : name:string -> Ids.Int32_count.t t
end

module Path : sig
  type _ t =
    | Empty : unit t
    | Lit_only : unit t * string -> unit t
    | One_param : unit t * 'a Param.t -> 'a t
    | Append_lit : 'p t * string -> 'p t
    | Append_param : 'p t * 'a Param.t -> ('p * 'a) t

  val root : unit t
  val s : string -> unit t
  val ( / ) : 'p t -> string -> 'p t
  val ( /: ) : unit t -> 'a Param.t -> 'a t
  val ( /+: ) : 'p t -> 'a Param.t -> ('p * 'a) t
  val prefix : string -> 'p t -> 'p t
end

type ('params, 'access) t

val make :
  name:string ->
  group:Group.t ->
  meth:Method.t ->
  access:'access Auth.level ->
  'params Path.t ->
  ('params, 'access) t

val with_prefix : string -> ('params, 'access) t -> ('params, 'access) t
val name : (_, _) t -> string
val group : (_, _) t -> Group.t
val meth : (_, _) t -> Method.t
val access : (_, 'access) t -> 'access Auth.level
val url : ('params, _) t -> 'params -> string
val match_path : ('params, _) t -> string -> 'params option

module Meta : sig
  type param_meta = { name : string; ts_type : string }

  type t = {
    name : string;
    group : Group.t;
    meth : Method.t;
    access : string;
    pattern : string;
    params : param_meta list;
  }

  val camel_case_name : string -> string
  val validate_unique : t list -> (unit, string list) result
end

val meta : (_, _) t -> Meta.t
