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
  type t = GET | POST | PUT | PATCH | DELETE | HEAD | OPTIONS | QUERY

  let to_string = function
    | GET -> "GET"
    | POST -> "POST"
    | PUT -> "PUT"
    | PATCH -> "PATCH"
    | DELETE -> "DELETE"
    | HEAD -> "HEAD"
    | OPTIONS -> "OPTIONS"
    | QUERY -> "QUERY"

  let of_string raw =
    match String.uppercase_ascii (String.trim raw) with
    | "GET" -> Some GET
    | "POST" -> Some POST
    | "PUT" -> Some PUT
    | "PATCH" -> Some PATCH
    | "DELETE" -> Some DELETE
    | "HEAD" -> Some HEAD
    | "OPTIONS" -> Some OPTIONS
    | "QUERY" -> Some QUERY
    | _ -> None

  let is_state_changing = function
    | GET | HEAD | OPTIONS -> false
    | POST | PUT | PATCH | DELETE | QUERY -> true
end

module Group = struct
  type t = Web | Api

  let to_string = function Web -> "web" | Api -> "api"

  let of_string raw =
    match String.lowercase_ascii (String.trim raw) with
    | "web" -> Some Web
    | "api" -> Some Api
    | _ -> None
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

  let int32_count ~name =
    {
      name;
      ts_type = "Int32Count";
      encode = (fun n -> Int32.to_string (Ids.Int32_count.to_int32 n));
      decode =
        (fun raw ->
          match Int32.of_string_opt raw with
          | Some n -> Ids.Int32_count.of_int32 n
          | None -> Error ("Invalid 32-bit integer path parameter: " ^ name));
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

  let rec prepend_segment : type p. string -> p t -> p t =
   fun seg -> function
    | Empty -> Lit_only (Empty, seg)
    | Lit_only (prefix, s) -> Lit_only (prepend_segment seg prefix, s)
    | One_param (prefix, param) -> One_param (prepend_segment seg prefix, param)
    | Append_lit (prefix, s) -> Append_lit (prepend_segment seg prefix, s)
    | Append_param (prefix, param) ->
        Append_param (prepend_segment seg prefix, param)

  let prefix raw path =
    let segs =
      String.split_on_char '/' raw
      |> List.filter (fun seg -> String.length seg > 0)
    in
    List.fold_right prepend_segment segs path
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

  let camel_case_name raw =
    let parts =
      String.split_on_char '.' raw
      |> List.concat_map (String.split_on_char '_')
      |> List.concat_map (String.split_on_char '-')
      |> List.filter (fun s -> String.length s > 0)
    in
    match parts with
    | [] -> "route"
    | hd :: tl ->
        String.lowercase_ascii hd
        ^ String.concat ""
            (List.map
               (fun s -> String.capitalize_ascii (String.lowercase_ascii s))
               tl)

  let normalize_pattern pattern =
    let segs =
      String.split_on_char '/' pattern
      |> List.filter (fun seg -> String.length seg > 0)
      |> List.map (fun seg ->
          if String.length seg > 0 && seg.[0] = ':' then ":" else seg)
    in
    "/" ^ String.concat "/" segs

  let validate_unique routes =
    let seen_names = Hashtbl.create 32 in
    let seen_ts_ids = Hashtbl.create 32 in
    let seen_patterns = Hashtbl.create 32 in
    let errs = ref [] in
    List.iter
      (fun (r : t) ->
        (match Hashtbl.find_opt seen_names r.name with
        | Some () ->
            errs := Printf.sprintf "Duplicate route name: %s" r.name :: !errs
        | None -> Hashtbl.add seen_names r.name ());
        let ts_id = camel_case_name r.name in
        (match Hashtbl.find_opt seen_ts_ids ts_id with
        | Some prev when not (String.equal prev r.name) ->
            errs :=
              Printf.sprintf
                "Duplicate TypeScript route identifier '%s' for routes '%s' \
                 and '%s'"
                ts_id prev r.name
              :: !errs
        | Some _ -> ()
        | None -> Hashtbl.add seen_ts_ids ts_id r.name);
        let pat_key =
          ( Group.to_string r.group,
            Method.to_string r.meth,
            normalize_pattern r.pattern )
        in
        match Hashtbl.find_opt seen_patterns pat_key with
        | Some prev ->
            errs :=
              Printf.sprintf
                "Duplicate route pattern (%s %s %s) shared by '%s' and '%s'"
                (Group.to_string r.group) (Method.to_string r.meth) r.pattern
                prev r.name
              :: !errs
        | None -> Hashtbl.add seen_patterns pat_key r.name)
      routes;
    match List.rev !errs with [] -> Ok () | failures -> Error failures
end

type ('params, 'access) t = {
  name : string;
  group : Group.t;
  meth : Method.t;
  access : 'access Auth.level;
  path : 'params Path.t;
}

let make ~name ~group ~meth ~access path = { name; group; meth; access; path }
let with_prefix pref r = { r with path = Path.prefix pref r.path }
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
    if i >= len then Ok (Buffer.contents buf)
    else if seg.[i] = '%' then
      if i + 2 >= len then Error "Malformed percent-encoding in URL segment"
      else
        match (hex_val seg.[i + 1], hex_val seg.[i + 2]) with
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
      encode_segments prefix rest_params
      @ [ percent_encode (param.encode last) ]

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
  String.split_on_char '/' without_query |> List.filter (fun s -> s <> "")

let rec match_rev : type p. p Path.t -> string list -> p option =
 fun path rev_segs ->
  match (path, rev_segs) with
  | Path.Empty, [] -> Some ()
  | Path.Lit_only (prefix, lit), hd :: tl when String.equal hd lit ->
      match_rev prefix tl
  | Path.One_param (prefix, param), hd :: tl -> (
      match (match_rev prefix tl, percent_decode hd) with
      | Some (), Ok raw -> (
          match param.decode raw with Ok v -> Some v | Error _ -> None)
      | _ -> None)
  | Path.Append_lit (prefix, lit), hd :: tl when String.equal hd lit ->
      match_rev prefix tl
  | Path.Append_param (prefix, param), hd :: tl -> (
      match (match_rev prefix tl, percent_decode hd) with
      | Some prev, Ok raw -> (
          match param.decode raw with Ok v -> Some (prev, v) | Error _ -> None)
      | _ -> None)
  | _ -> None

let match_path route raw_path =
  let rev_segs = List.rev (split_request_path raw_path) in
  match_rev route.path rev_segs

let rec path_meta : type p. p Path.t -> string list * Meta.param_meta list =
  function
  | Path.Empty -> ([], [])
  | Path.Lit_only (prefix, seg) ->
      let segs, params = path_meta prefix in
      (segs @ [ seg ], params)
  | Path.One_param (prefix, param) ->
      let segs, params = path_meta prefix in
      ( segs @ [ ":" ^ param.name ],
        params @ [ { Meta.name = param.name; ts_type = param.ts_type } ] )
  | Path.Append_lit (prefix, seg) ->
      let segs, params = path_meta prefix in
      (segs @ [ seg ], params)
  | Path.Append_param (prefix, param) ->
      let segs, params = path_meta prefix in
      ( segs @ [ ":" ^ param.name ],
        params @ [ { Meta.name = param.name; ts_type = param.ts_type } ] )

let meta route =
  let segs, params = path_meta route.path in
  let pattern =
    match segs with [] -> "/" | xs -> "/" ^ String.concat "/" xs
  in
  {
    Meta.name = route.name;
    group = route.group;
    meth = route.meth;
    access = Auth.level_to_string route.access;
    pattern;
    params;
  }
