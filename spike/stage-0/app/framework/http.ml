module Method = Shared.Route.Method

module Status = struct
  type t = int

  let ok = 200
  let created = 201
  let no_content = 204
  let found = 302
  let see_other = 303
  let bad_request = 400
  let unauthorized = 401
  let forbidden = 403
  let not_found = 404
  let method_not_allowed = 405
  let request_timeout = 408
  let conflict = 409
  let payload_too_large = 413
  let csrf_mismatch = 419
  let unprocessable = 422
  let internal_server_error = 500
end

module Headers = struct
  type t = (string * string) list

  let empty = []
  let of_list xs = xs
  let to_list xs = xs

  let eq_ci a b = String.equal (String.lowercase_ascii a) (String.lowercase_ascii b)

  let get hs name =
    List.find_map (fun (k, v) -> if eq_ci k name then Some v else None) hs

  let get_all hs name =
    List.filter_map (fun (k, v) -> if eq_ci k name then Some v else None) hs

  let set hs name value =
    let rest = List.filter (fun (k, _) -> not (eq_ci k name)) hs in
    rest @ [ (name, value) ]

  let add hs name value = hs @ [ (name, value) ]

  let add_vary hs token =
    match get hs "Vary" with
    | None -> set hs "Vary" token
    | Some cur ->
        let parts =
          String.split_on_char ',' cur |> List.map String.trim
        in
        if List.exists (eq_ci token) parts then
          hs
        else
          set hs "Vary" (cur ^ ", " ^ token)
end

module Body = struct
  type t =
    | Empty
    | String of string
    | Stream of {
        length : int64 option;
        write : Eio.Flow.sink_ty Eio.Resource.t -> unit;
      }
end

exception Payload_too_large of { max_bytes : int; observed_bytes : int }

module Request = struct
  type t = {
    meth : Method.t;
    raw_target : string;
    path : string;
    query : (string * string list) list;
    headers : Headers.t;
    content_length : int64 option;
    client_addr : string;
    sw : Eio.Switch.t;
    body_source : unit -> Eio.Flow.source_ty Eio.Resource.t;
  }

  let meth r = r.meth
  let raw_target r = r.raw_target
  let path r = r.path
  let query r = r.query
  let headers r = r.headers
  let header r name = Headers.get r.headers name
  let content_length r = r.content_length
  let client_addr r = r.client_addr
  let sw r = r.sw

  let cookie r cookie_name =
    match header r "Cookie" with
    | None -> None
    | Some raw ->
        let pairs = String.split_on_char ';' raw in
        List.find_map
          (fun part ->
            let trimmed = String.trim part in
            match String.index_opt trimmed '=' with
            | None -> None
            | Some idx ->
                let k = String.sub trimmed 0 idx in
                let v =
                  String.sub trimmed (idx + 1) (String.length trimmed - idx - 1)
                in
                if String.equal k cookie_name then Some v else None)
          pairs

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
        raise (Payload_too_large { max_bytes = t.max_bytes; observed_bytes = t.seen });
      n
  end

  let bounded_source_ops = Eio.Flow.Pi.source (module Bounded_src)

  let bounded_source ~max_bytes (src : Eio.Flow.source_ty Eio.Resource.t) :
      Eio.Flow.source_ty Eio.Resource.t =
    Eio.Resource.T ({ Bounded_src.inner = src; max_bytes; seen = 0 }, bounded_source_ops)

  let body_stream ~max_bytes r =
    (match r.content_length with
     | Some cl when cl > Int64.of_int max_bytes ->
         raise
           (Payload_too_large
              { max_bytes; observed_bytes = Int64.to_int (min cl (Int64.of_int max_int)) })
     | _ -> ());
    bounded_source ~max_bytes (r.body_source ())

  let read_body ~max_bytes r =
    try
      let src = body_stream ~max_bytes r in
      let buf = Buffer.create 1024 in
      let chunk = Cstruct.create 4096 in
      let rec loop () =
        match Eio.Flow.single_read src chunk with
        | n ->
            Buffer.add_string buf (Cstruct.to_string (Cstruct.sub chunk 0 n));
            loop ()
        | exception End_of_file -> Ok (Buffer.contents buf)
      in
      loop ()
    with Payload_too_large { observed_bytes; _ } ->
      Error (`Payload_too_large observed_bytes)

  let make ~meth ~raw_target ~headers ~content_length ~client_addr ~sw ~body_source =
    let uri = Uri.of_string raw_target in
    let path =
      let p = Uri.path uri in
      if String.equal p "" then "/" else p
    in
    let query = Uri.query uri in
    {
      meth;
      raw_target;
      path;
      query;
      headers;
      content_length;
      client_addr;
      sw;
      body_source;
    }

  let make_test ~sw ?(headers = []) ?(body = "") meth raw_target =
    let uri = Uri.of_string raw_target in
    let path =
      let p = Uri.path uri in
      if String.equal p "" then "/" else p
    in
    let query = Uri.query uri in
    let content_length =
      if String.length body = 0 then None else Some (Int64.of_int (String.length body))
    in
    {
      meth;
      raw_target;
      path;
      query;
      headers = Headers.of_list headers;
      content_length;
      client_addr = "127.0.0.1";
      sw;
      body_source = (fun () -> (Eio.Flow.string_source body :> Eio.Flow.source_ty Eio.Resource.t));
    }
end

module Response = struct
  type t = {
    status : Status.t;
    headers : Headers.t;
    body : Body.t;
  }

  let make ?(headers = Headers.empty) status body = { status; headers; body }
  let empty ?headers status = make ?headers status Body.Empty

  let text ?(headers = Headers.empty) status s =
    let hs = Headers.set headers "Content-Type" "text/plain; charset=utf-8" in
    make ~headers:hs status (Body.String s)

  let html ?(headers = Headers.empty) status s =
    let hs = Headers.set headers "Content-Type" "text/html; charset=utf-8" in
    make ~headers:hs status (Body.String s)

  let json ?(headers = Headers.empty) status j =
    let hs = Headers.set headers "Content-Type" "application/json; charset=utf-8" in
    make ~headers:hs status (Body.String (Yojson.Safe.to_string j))

  let redirect ?(status = Status.found) location =
    let hs = Headers.of_list [ ("Location", location) ] in
    make ~headers:hs status Body.Empty

  let with_header name value resp =
    { resp with headers = Headers.set resp.headers name value }

  let add_header name value resp =
    { resp with headers = Headers.add resp.headers name value }

  let add_vary token resp =
    { resp with headers = Headers.add_vary resp.headers token }
end

module Server_config = struct
  type t = {
    header_read_timeout_s : float;
    idle_keepalive_timeout_s : float;
    request_deadline_s : float;
    default_max_body_bytes : int;
    max_connections : int;
    shutdown_drain_s : float;
  }

  let default =
    {
      header_read_timeout_s = 5.0;
      idle_keepalive_timeout_s = 30.0;
      request_deadline_s = 30.0;
      default_max_body_bytes = 1_048_576;
      max_connections = 256;
      shutdown_drain_s = 5.0;
    }
end

type bind =
  [ `Tcp of string * int
  | `Unix_domain of string
  | `Inherited_fd of Unix.file_descr
  ]

let bind_from_env ?(fd_env = "LARAVEL_ML_LISTEN_FD")
    ?(unix_env = "LARAVEL_ML_UNIX_SOCKET") ~default_host ~default_port () =
  match Fd_import.listening_socket_from_env fd_env with
  | Ok (Some fd) -> `Inherited_fd fd
  | Error err ->
      invalid_arg (Format.asprintf "Http.bind_from_env: %a" Fd_import.pp_error err)
  | Ok None -> (
      match Sys.getenv_opt unix_env with
      | Some sock_path when String.length (String.trim sock_path) > 0 ->
          `Unix_domain (String.trim sock_path)
      | _ -> `Tcp (default_host, default_port))

type handler = Request.t -> Response.t

module type ENGINE = sig
  val name : string

  val serve_socket :
    sw:Eio.Switch.t ->
    clock:float Eio.Time.clock_ty Eio.Resource.t ->
    config:Server_config.t ->
    socket:[ `Generic | `Unix ] Eio.Net.listening_socket_ty Eio.Resource.t ->
    stop:unit Eio.Promise.t ->
    ?on_ready:(unit -> unit) ->
    handler ->
    unit
end

module Cohttp_engine : ENGINE = struct
  let name = Http_cohttp.name

  let body_to_raw : Body.t -> Http_cohttp.body = function
    | Body.Empty -> Http_cohttp.Empty
    | Body.String s -> Http_cohttp.String s
    | Body.Stream { length; write } -> Http_cohttp.Stream { length; write }

  let serve_socket ~sw ~clock ~(config : Server_config.t) ~socket ~stop ?on_ready handler =
    let raw_handler (raw : Http_cohttp.raw_request) : Http_cohttp.raw_response =
      let req =
        Request.make ~meth:raw.meth ~raw_target:raw.raw_target
          ~headers:(Headers.of_list raw.headers)
          ~content_length:raw.content_length ~client_addr:raw.client_addr
          ~sw:raw.sw ~body_source:raw.body_source
      in
      let resp =
        try handler req
        with Payload_too_large _ -> Response.empty Status.payload_too_large
      in
      {
        Http_cohttp.status = resp.status;
        headers = Headers.to_list resp.headers;
        body = body_to_raw resp.body;
      }
    in
    Http_cohttp.serve_socket ~sw ~clock
      ~header_read_timeout_s:config.header_read_timeout_s
      ~idle_keepalive_timeout_s:config.idle_keepalive_timeout_s
      ~request_deadline_s:config.request_deadline_s
      ~max_connections:config.max_connections
      ~shutdown_drain_s:config.shutdown_drain_s
      ~socket ~stop ?on_ready raw_handler
end

module Httpun_engine : ENGINE = struct
  let name = Http_httpun.name

  let body_to_raw : Body.t -> Http_httpun.body = function
    | Body.Empty -> Http_httpun.Empty
    | Body.String s -> Http_httpun.String s
    | Body.Stream { length; write } -> Http_httpun.Stream { length; write }

  let serve_socket ~sw ~clock ~(config : Server_config.t) ~socket ~stop ?on_ready handler =
    let raw_handler (raw : Http_httpun.raw_request) : Http_httpun.raw_response =
      let req =
        Request.make ~meth:raw.meth ~raw_target:raw.raw_target
          ~headers:(Headers.of_list raw.headers)
          ~content_length:raw.content_length ~client_addr:raw.client_addr
          ~sw:raw.sw ~body_source:raw.body_source
      in
      let resp =
        try handler req
        with Payload_too_large _ -> Response.empty Status.payload_too_large
      in
      {
        Http_httpun.status = resp.status;
        headers = Headers.to_list resp.headers;
        body = body_to_raw resp.body;
      }
    in
    Http_httpun.serve_socket ~sw ~clock
      ~header_read_timeout_s:config.header_read_timeout_s
      ~idle_keepalive_timeout_s:config.idle_keepalive_timeout_s
      ~request_deadline_s:config.request_deadline_s
      ~max_connections:config.max_connections
      ~shutdown_drain_s:config.shutdown_drain_s
      ~socket ~stop ?on_ready raw_handler
end

let cohttp_engine : (module ENGINE) = (module Cohttp_engine)
let httpun_engine : (module ENGINE) = (module Httpun_engine)

let default_engine () : (module ENGINE) =
  match Sys.getenv_opt "LARAVEL_ML_HTTP_ENGINE" with
  | Some s -> (
      match String.lowercase_ascii (String.trim s) with
      | "httpun" | "httpun-eio" -> httpun_engine
      | "cohttp" | "cohttp-eio" -> cohttp_engine
      | _ -> cohttp_engine)
  | None -> cohttp_engine

let serve ?engine ~sw ~env ~config ~bind ~stop ?on_ready handler =
  let net = (env#net : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t) in
  let clock = (env#clock : float Eio.Time.clock_ty Eio.Resource.t) in
  let listen_sock : [ `Generic | `Unix ] Eio.Net.listening_socket_ty Eio.Resource.t =
    match bind with
    | `Inherited_fd fd ->
        (Eio_unix.Net.import_socket_listening ~sw ~close_unix:false fd
          :> [ `Generic | `Unix ] Eio.Net.listening_socket_ty Eio.Resource.t)
    | `Unix_domain path ->
        (try Unix.unlink path with Unix.Unix_error _ -> ());
        Eio.Net.listen net ~sw ~backlog:128 ~reuse_addr:true (`Unix path)
    | `Tcp (host, port) ->
        let ip =
          if String.equal host "127.0.0.1" || String.equal host "localhost" then
            Eio.Net.Ipaddr.V4.loopback
          else
            Eio.Net.Ipaddr.V4.any
        in
        Eio.Net.listen net ~sw ~backlog:128 ~reuse_addr:true (`Tcp (ip, port))
  in
  let (module E : ENGINE) =
    match engine with
    | Some e -> e
    | None -> default_engine ()
  in
  E.serve_socket ~sw ~clock ~config ~socket:listen_sock ~stop ?on_ready handler

module Router = struct
  type 'env binding =
    | Binding : {
        route : ('params, 'access) Shared.Route.t;
        max_body_bytes : int option;
        invoke :
          'env ->
          load_principal:(Request.t -> Session.Principal.t option) ->
          on_unauthenticated:(Shared.Route.Group.t -> Request.t -> Response.t) ->
          on_unverified:(Shared.Route.Group.t -> Request.t -> Response.t) ->
          'params ->
          Request.t ->
          Response.t;
      } -> 'env binding

  let public ?max_body_bytes route fn =
    Binding
      {
        route;
        max_body_bytes;
        invoke =
          (fun env ~load_principal:_ ~on_unauthenticated:_ ~on_unverified:_ params req ->
            fn env params req);
      }

  let authenticated ?max_body_bytes route fn =
    Binding
      {
        route;
        max_body_bytes;
        invoke =
          (fun env ~load_principal ~on_unauthenticated ~on_unverified:_ params req ->
            match load_principal req with
            | Some p -> fn env p params req
            | None -> on_unauthenticated (Shared.Route.group route) req);
      }

  let verified ?max_body_bytes route fn =
    Binding
      {
        route;
        max_body_bytes;
        invoke =
          (fun env ~load_principal ~on_unauthenticated ~on_unverified params req ->
            match load_principal req with
            | None -> on_unauthenticated (Shared.Route.group route) req
            | Some p -> (
                match Session.Verified_principal.of_principal p with
                | Some vp -> fn env vp params req
                | None -> on_unverified (Shared.Route.group route) req));
      }

  let dispatch ~env ~load_principal ~on_unauthenticated ~on_unverified bindings req =
    let req_path = Request.path req in
    let req_meth = Request.meth req in
    let path_matched = ref false in
    let rec find = function
      | [] ->
          if !path_matched then
            Response.empty Status.method_not_allowed
          else
            Response.empty Status.not_found
      | Binding b :: rest -> (
          match Shared.Route.match_path b.route req_path with
          | None -> find rest
          | Some params ->
              path_matched := true;
              if Shared.Route.meth b.route = req_meth then (
                (match b.max_body_bytes, Request.content_length req with
                 | Some cap, Some cl when cl > Int64.of_int cap ->
                     raise
                       (Payload_too_large
                          {
                            max_bytes = cap;
                            observed_bytes = Int64.to_int (min cl (Int64.of_int max_int));
                          })
                 | _ -> ());
                try
                  b.invoke env ~load_principal ~on_unauthenticated ~on_unverified
                    params req
                with Payload_too_large _ ->
                  Response.empty Status.payload_too_large)
              else
                find rest)
    in
    find bindings
end
