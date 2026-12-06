module Method : sig
  type t = GET | POST | PUT | PATCH | DELETE | HEAD | OPTIONS

  val to_string : t -> string
  val of_string : string -> (t, string) result
end

module Group : sig
  type t = Web | Api

  val to_string : t -> string
end

module Auth : sig
  type public = Public_access
  type authenticated = Authenticated_access
  type verified = Verified_access
end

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
end
