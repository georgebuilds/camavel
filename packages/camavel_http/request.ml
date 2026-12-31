exception Payload_too_large of { max_bytes : int; observed_bytes : int }

module Attr = struct
  type 'a key = { name : string; id : 'a Type.Id.t }
  type binding = B : 'a key * 'a -> binding

  let create_key ~name () = { name; id = Type.Id.make () }
  let name k = k.name
end

type t = {
  meth : Method.t;
  raw_target : string;
  path : string;
  mount_prefix : string;
  query : (string * string list) list;
  headers : Headers.t;
  content_length : int64 option;
  client_addr : string;
  is_secure : bool;
  sw : Eio.Switch.t option;
  body_cache : (string, [ `Payload_too_large of int ]) result option ref;
  body_source : unit -> Eio.Flow.source_ty Eio.Resource.t;
  attrs : Attr.binding list;
  max_body_bytes : int option;
}

let normalize_path raw_path = if String.equal raw_path "" then "/" else raw_path

let parse_target raw_target =
  let uri = Uri.of_string raw_target in
  (normalize_path (Uri.path uri), Uri.query uri)

let make_stream ~meth ~raw_target ~headers ~content_length ~client_addr ~sw
    ~body_source =
  let path, query = parse_target raw_target in
  {
    meth;
    raw_target;
    path;
    mount_prefix = "";
    query;
    headers;
    content_length;
    client_addr;
    is_secure = false;
    sw = Some sw;
    body_cache = ref None;
    body_source;
    attrs = [];
    max_body_bytes = None;
  }

let make ?(headers = []) ?(body = "") ?(client_addr = "127.0.0.1")
    ?(is_secure = false) ~meth ~target () =
  let headers = Headers.of_list headers in
  let path, query = parse_target target in
  let content_length =
    match Headers.get headers "Content-Length" with
    | Some s -> Int64.of_string_opt (String.trim s)
    | None ->
        if String.length body = 0 then None
        else Some (Int64.of_int (String.length body))
  in
  {
    meth;
    raw_target = target;
    path;
    mount_prefix = "";
    query;
    headers;
    content_length;
    client_addr;
    is_secure;
    sw = None;
    body_cache = ref (Some (Ok body));
    body_source =
      (fun () ->
        (Eio.Flow.string_source body :> Eio.Flow.source_ty Eio.Resource.t));
    attrs = [];
    max_body_bytes = None;
  }

let make_test ?sw ?(client_addr = "127.0.0.1") ?(is_secure = false)
    ?(headers = []) ?(body = "") meth target =
  let req = make ~headers ~body ~client_addr ~is_secure ~meth ~target () in
  { req with sw }

let meth t = t.meth
let with_method meth t = { t with meth }
let target t = t.raw_target
let raw_target t = t.raw_target
let path t = t.path
let mount_prefix t = t.mount_prefix

let with_mounted_path ~prefix ~path t =
  { t with mount_prefix = prefix; path = normalize_path path }

let query t = t.query

let query_param t name =
  match List.assoc_opt name t.query with
  | Some (_ :: _ as parts) -> Some (String.concat "," parts)
  | _ -> None

let headers t = t.headers
let header t name = Headers.get t.headers name

let contains_ci ~sub s =
  let sub_l = String.lowercase_ascii sub in
  let s_l = String.lowercase_ascii s in
  let sub_len = String.length sub_l in
  let s_len = String.length s_l in
  if sub_len = 0 then true
  else if sub_len > s_len then false
  else
    let rec loop i =
      if i + sub_len > s_len then false
      else if String.sub s_l i sub_len = sub_l then true
      else loop (i + 1)
    in
    loop 0

let prefers_json t =
  let is_api =
    String.equal t.path "/api" || String.starts_with ~prefix:"/api/" t.path
  in
  let is_inertia =
    match header t "X-Inertia" with
    | Some v -> String.equal (String.lowercase_ascii (String.trim v)) "true"
    | None -> false
  in
  let accepts_json =
    match header t "Accept" with
    | Some v -> contains_ci ~sub:"application/json" v
    | None -> false
  in
  let content_type_json =
    match header t "Content-Type" with
    | Some v -> contains_ci ~sub:"application/json" v
    | None -> false
  in
  is_api || is_inertia || accepts_json || content_type_json

let cookie t name =
  let cookie_headers = Headers.get_all t.headers "Cookie" in
  let parse_pairs raw =
    String.split_on_char ';' raw
    |> List.filter_map (fun part ->
        let trimmed = String.trim part in
        match String.index_opt trimmed '=' with
        | None -> None
        | Some eq ->
            let k = String.trim (String.sub trimmed 0 eq) in
            let v =
              String.trim
                (String.sub trimmed (eq + 1) (String.length trimmed - eq - 1))
            in
            Some (k, v))
  in
  List.concat_map parse_pairs cookie_headers |> List.assoc_opt name

let content_length t = t.content_length
let client_addr t = t.client_addr
let with_client_addr addr t = { t with client_addr = addr }
let is_secure t = t.is_secure
let with_is_secure is_secure t = { t with is_secure }

let sw t =
  match t.sw with
  | Some sw -> sw
  | None ->
      invalid_arg
        "Camavel_http.Request.sw: request was created without an Eio.Switch.t"

let attr (type a) (key : a Attr.key) t : a option =
  let rec loop : Attr.binding list -> a option = function
    | [] -> None
    | Attr.B (k, v) :: rest -> (
        match Type.Id.provably_equal key.id k.id with
        | Some Type.Equal -> Some v
        | None -> loop rest)
  in
  loop t.attrs

let with_attr (type a) (key : a Attr.key) (value : a) t =
  let filtered =
    List.filter
      (fun (Attr.B (k, _)) ->
        Option.is_none (Type.Id.provably_equal key.id k.id))
      t.attrs
  in
  { t with attrs = Attr.B (key, value) :: filtered }

let max_body_bytes t = t.max_body_bytes

let with_max_body_bytes cap t =
  let effective =
    match t.max_body_bytes with Some prev -> min prev cap | None -> cap
  in
  { t with max_body_bytes = Some effective }

let override_max_body_bytes cap t = { t with max_body_bytes = Some cap }

module Bounded_src = struct
  type t = {
    inner : Eio.Flow.source_ty Eio.Resource.t;
    max_bytes : int;
    mutable seen : int;
  }

  let read_methods = []

  let single_read t buf =
    let n = Eio.Flow.single_read t.inner buf in
    t.seen <- t.seen + n;
    if t.seen > t.max_bytes then
      raise
        (Payload_too_large { max_bytes = t.max_bytes; observed_bytes = t.seen });
    n
end

let bounded_source_ops = Eio.Flow.Pi.source (module Bounded_src)

let bounded_source ~max_bytes (src : Eio.Flow.source_ty Eio.Resource.t) :
    Eio.Flow.source_ty Eio.Resource.t =
  Eio.Resource.T
    ({ Bounded_src.inner = src; max_bytes; seen = 0 }, bounded_source_ops)

let effective_body_cap ~max_bytes t =
  match t.max_body_bytes with
  | Some cap -> min cap max_bytes
  | None -> max_bytes

let body_stream ~max_bytes t =
  let effective_cap = effective_body_cap ~max_bytes t in
  (match t.content_length with
  | Some cl when cl > Int64.of_int effective_cap ->
      raise
        (Payload_too_large
           {
             max_bytes = effective_cap;
             observed_bytes = Int64.to_int (min cl (Int64.of_int max_int));
           })
  | _ -> ());
  match !(t.body_cache) with
  | Some (Ok cached) ->
      let len = String.length cached in
      if len > effective_cap then
        raise
          (Payload_too_large { max_bytes = effective_cap; observed_bytes = len })
      else
        bounded_source ~max_bytes:effective_cap
          (Eio.Flow.string_source cached :> Eio.Flow.source_ty Eio.Resource.t)
  | Some (Error (`Payload_too_large observed_bytes)) ->
      raise (Payload_too_large { max_bytes = effective_cap; observed_bytes })
  | None -> bounded_source ~max_bytes:effective_cap (t.body_source ())

let read_body ~max_bytes t =
  let effective_cap = effective_body_cap ~max_bytes t in
  match t.content_length with
  | Some cl when cl > Int64.of_int effective_cap ->
      Error (`Payload_too_large (Int64.to_int (min cl (Int64.of_int max_int))))
  | _ -> (
      match !(t.body_cache) with
      | Some (Ok cached) ->
          let len = String.length cached in
          if len > effective_cap then Error (`Payload_too_large len)
          else Ok cached
      | Some (Error (`Payload_too_large obs)) -> Error (`Payload_too_large obs)
      | None -> (
          try
            let src =
              bounded_source ~max_bytes:effective_cap (t.body_source ())
            in
            let buf = Buffer.create 1024 in
            let chunk = Cstruct.create 4096 in
            let rec loop () =
              match Eio.Flow.single_read src chunk with
              | n ->
                  Buffer.add_string buf
                    (Cstruct.to_string (Cstruct.sub chunk 0 n));
                  loop ()
              | exception End_of_file ->
                  let contents = Buffer.contents buf in
                  t.body_cache := Some (Ok contents);
                  Ok contents
            in
            loop ()
          with Payload_too_large { observed_bytes; _ } ->
            t.body_cache := Some (Error (`Payload_too_large observed_bytes));
            Error (`Payload_too_large observed_bytes)))

let body t =
  let cap = Option.value ~default:1_048_576 t.max_body_bytes in
  match read_body ~max_bytes:cap t with
  | Ok s -> s
  | Error (`Payload_too_large observed_bytes) ->
      raise (Payload_too_large { max_bytes = cap; observed_bytes })
