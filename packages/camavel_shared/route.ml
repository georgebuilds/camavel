module Method = struct
  type t = GET | POST | PUT | PATCH | DELETE | HEAD | OPTIONS

  let to_string = function
    | GET -> "GET"
    | POST -> "POST"
    | PUT -> "PUT"
    | PATCH -> "PATCH"
    | DELETE -> "DELETE"
    | HEAD -> "HEAD"
    | OPTIONS -> "OPTIONS"

  let of_string raw =
    match String.uppercase_ascii (String.trim raw) with
    | "GET" -> Ok GET
    | "POST" -> Ok POST
    | "PUT" -> Ok PUT
    | "PATCH" -> Ok PATCH
    | "DELETE" -> Ok DELETE
    | "HEAD" -> Ok HEAD
    | "OPTIONS" -> Ok OPTIONS
    | other -> Error ("Unsupported HTTP method: " ^ other)
end

module Group = struct
  type t = Web | Api

  let to_string = function Web -> "web" | Api -> "api"
end

module Auth = struct
  type public = Public_access
  type authenticated = Authenticated_access
  type verified = Verified_access
end

module Meta = struct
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
