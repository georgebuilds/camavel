module Auth = struct
  type public = Public
  type authenticated = Authenticated
  type verified = Verified

  type _ level =
    | Public : public level
    | Authenticated : authenticated level
    | Verified : verified level

  let level_to_string : type a. a level -> string = function
    | Public -> "public"
    | Authenticated -> "authenticated"
    | Verified -> "verified"
end

module Method = struct
  type t = GET | POST | PUT | PATCH | DELETE | QUERY

  let to_string = function
    | GET -> "GET"
    | POST -> "POST"
    | PUT -> "PUT"
    | PATCH -> "PATCH"
    | DELETE -> "DELETE"
    | QUERY -> "QUERY"

  let of_string s =
    match String.uppercase_ascii (String.trim s) with
    | "GET" -> Some GET
    | "POST" -> Some POST
    | "PUT" -> Some PUT
    | "PATCH" -> Some PATCH
    | "DELETE" -> Some DELETE
    | "QUERY" -> Some QUERY
    | _ -> None
end

module Group = struct
  type t = Web | Api

  let to_string = function
    | Web -> "web"
    | Api -> "api"
end

module Param = struct
  type 'a t = {
    name : string;
    ts_type : string;
    encode : 'a -> string;
    decode : string -> ('a, string) result;
  }

  let id (type a) ~name (module M : Ids.BRANDED_ID with type t = a) =
    { name; ts_type = M.brand; encode = M.to_string; decode = M.of_string }

  let string ~name =
    {
      name;
      ts_type = "string";
      encode = (fun s -> s);
      decode =
        (fun s ->
          if String.length s > 0 then Ok s
          else Error ("Empty path parameter: " ^ name));
    }
end

module Path = struct
  type _ t =
    | Empty : unit t
    | Lit_only : unit t * string -> unit t
    | One_param : unit t * 'a Param.t -> 'a t
    | Append_lit : 'p t * string -> 'p t
    | Append_param : 'p t * 'a Param.t -> ('p * 'a) t

  let root = Empty
  let s seg = Lit_only (Empty, seg)
  let ( / ) p seg = Append_lit (p, seg)
  let ( /: ) p param = One_param (p, param)
  let ( /+: ) p param = Append_param (p, param)
end

module Meta = struct
  type param_meta = {
    name : string;
    ts_type : string;
  }

  type t = {
    name : string;
    group : Group.t;
    meth : Method.t;
    access : string;
    pattern : string;
    params : param_meta list;
  }
end

type ('params, 'access) t = {
  name : string;
  group : Group.t;
  meth : Method.t;
  access : 'access Auth.level;
  path : 'params Path.t;
}

let make ~name ~group ~meth ~access path = { name; group; meth; access; path }
let name r = r.name
let group r = r.group
let meth r = r.meth
let access r = r.access

let percent_encode seg =
  let buf = Buffer.create (String.length seg + 4) in
  let hex = "0123456789ABCDEF" in
  String.iter
    (fun ch ->
      match ch with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | '~' ->
          Buffer.add_char buf ch
      | c ->
          let code = Char.code c in
          Buffer.add_char buf '%';
          Buffer.add_char buf hex.[code lsr 4];
          Buffer.add_char buf hex.[code land 0x0f])
    seg;
  Buffer.contents buf

let percent_decode seg =
  let len = String.length seg in
  let buf = Buffer.create len in
  let hex_val = function
    | '0' .. '9' as c -> Some (Char.code c - Char.code '0')
    | 'a' .. 'f' as c -> Some (Char.code c - Char.code 'a' + 10)
    | 'A' .. 'F' as c -> Some (Char.code c - Char.code 'A' + 10)
    | _ -> None
  in
  let rec loop i =
    if i >= len then
      Ok (Buffer.contents buf)
    else if seg.[i] = '%' then
      if i + 2 >= len then
        Error "Malformed percent-encoding in URL segment"
      else
        match hex_val seg.[i + 1], hex_val seg.[i + 2] with
        | Some hi, Some lo ->
            Buffer.add_char buf (Char.chr ((hi lsl 4) lor lo));
            loop (i + 3)
        | _ -> Error "Invalid hex digit in URL segment"
    else (
      Buffer.add_char buf seg.[i];
      loop (i + 1))
  in
  loop 0

let rec encode_segments : type p. p Path.t -> p -> string list =
 fun path params ->
  match path with
  | Path.Empty -> []
  | Path.Lit_only (prefix, seg) -> encode_segments prefix params @ [ seg ]
  | Path.One_param (prefix, param) ->
      encode_segments prefix () @ [ percent_encode (param.encode params) ]
  | Path.Append_lit (prefix, seg) -> encode_segments prefix params @ [ seg ]
  | Path.Append_param (prefix, param) ->
      let rest_params, last = params in
      encode_segments prefix rest_params @ [ percent_encode (param.encode last) ]

let url route params =
  match encode_segments route.path params with
  | [] -> "/"
  | segs -> "/" ^ String.concat "/" segs

let split_request_path raw =
  let without_query =
    match String.index_opt raw '?' with
    | None -> raw
    | Some idx -> String.sub raw 0 idx
  in
  let parts = String.split_on_char '/' without_query in
  List.filter (fun s -> s <> "") parts

let rec match_rev : type p. p Path.t -> string list -> p option =
 fun path rev_segs ->
  match path, rev_segs with
  | Path.Empty, [] -> Some ()
  | Path.Lit_only (prefix, lit), hd :: tl when String.equal hd lit ->
      match_rev prefix tl
  | Path.One_param (prefix, param), hd :: tl -> (
      match match_rev prefix tl, percent_decode hd with
      | Some (), Ok raw -> (
          match param.decode raw with
          | Ok v -> Some v
          | Error _ -> None)
      | _ -> None)
  | Path.Append_lit (prefix, lit), hd :: tl when String.equal hd lit ->
      match_rev prefix tl
  | Path.Append_param (prefix, param), hd :: tl -> (
      match match_rev prefix tl, percent_decode hd with
      | Some prev, Ok raw -> (
          match param.decode raw with
          | Ok v -> Some (prev, v)
          | Error _ -> None)
      | _ -> None)
  | _ -> None

let match_path route raw_path =
  let rev_segs = List.rev (split_request_path raw_path) in
  match_rev route.path rev_segs

let rec path_meta : type p. p Path.t -> string list * Meta.param_meta list = function
  | Path.Empty -> [], []
  | Path.Lit_only (prefix, seg) ->
      let segs, params = path_meta prefix in
      segs @ [ seg ], params
  | Path.One_param (prefix, param) ->
      let segs, params = path_meta prefix in
      segs @ [ ":" ^ param.name ], params @ [ { Meta.name = param.name; ts_type = param.ts_type } ]
  | Path.Append_lit (prefix, seg) ->
      let segs, params = path_meta prefix in
      segs @ [ seg ], params
  | Path.Append_param (prefix, param) ->
      let segs, params = path_meta prefix in
      segs @ [ ":" ^ param.name ], params @ [ { Meta.name = param.name; ts_type = param.ts_type } ]

let meta route =
  let segs, params = path_meta route.path in
  let pattern =
    match segs with
    | [] -> "/"
    | xs -> "/" ^ String.concat "/" xs
  in
  {
    Meta.name = route.name;
    group = route.group;
    meth = route.meth;
    access = Auth.level_to_string route.access;
    pattern;
    params;
  }
