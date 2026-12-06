module Method = Shared.Route.Method

module Status : sig
  type t = int

  val ok : t
  val created : t
  val no_content : t
  val found : t
  val see_other : t
  val bad_request : t
  val unauthorized : t
  val forbidden : t
  val not_found : t
  val method_not_allowed : t
  val request_timeout : t
  val conflict : t
  val payload_too_large : t
  val csrf_mismatch : t
  val unprocessable : t
  val internal_server_error : t
end

module Headers : sig
  type t

  val empty : t
  val of_list : (string * string) list -> t
  val to_list : t -> (string * string) list
  val get : t -> string -> string option
  val get_all : t -> string -> string list
  val set : t -> string -> string -> t
  val add : t -> string -> string -> t
  val add_vary : t -> string -> t
end

module Body : sig
  type t =
    | Empty
    | String of string
    | Stream of {
        length : int64 option;
        write : Eio.Flow.sink_ty Eio.Resource.t -> unit;
      }
end

exception Payload_too_large of { max_bytes : int; observed_bytes : int }

module Request : sig
  type t

  val meth : t -> Method.t
  val raw_target : t -> string
  val path : t -> string
  val query : t -> (string * string list) list
  val headers : t -> Headers.t
  val header : t -> string -> string option
  val cookie : t -> string -> string option
  val content_length : t -> int64 option
  val client_addr : t -> string
  val sw : t -> Eio.Switch.t

  val body_stream : max_bytes:int -> t -> Eio.Flow.source_ty Eio.Resource.t

  val read_body :
    max_bytes:int ->
    t ->
    (string, [ `Payload_too_large of int ]) result

  val make :
    meth:Method.t ->
    raw_target:string ->
    headers:Headers.t ->
    content_length:int64 option ->
    client_addr:string ->
    sw:Eio.Switch.t ->
    body_source:(unit -> Eio.Flow.source_ty Eio.Resource.t) ->
    t

  val make_test :
    sw:Eio.Switch.t ->
    ?headers:(string * string) list ->
    ?body:string ->
    Method.t ->
    string ->
    t
end

module Response : sig
  type t = {
    status : Status.t;
    headers : Headers.t;
    body : Body.t;
  }

  val make : ?headers:Headers.t -> Status.t -> Body.t -> t
  val empty : ?headers:Headers.t -> Status.t -> t
  val text : ?headers:Headers.t -> Status.t -> string -> t
  val html : ?headers:Headers.t -> Status.t -> string -> t
  val json : ?headers:Headers.t -> Status.t -> Yojson.Safe.t -> t
  val redirect : ?status:Status.t -> string -> t
  val with_header : string -> string -> t -> t
  val add_header : string -> string -> t -> t
  val add_vary : string -> t -> t
end

module Server_config : sig
  type t = {
    header_read_timeout_s : float;
    idle_keepalive_timeout_s : float;
    request_deadline_s : float;
    default_max_body_bytes : int;
    max_connections : int;
    shutdown_drain_s : float;
  }

  val default : t
end

type bind =
  [ `Tcp of string * int
  | `Unix_domain of string
  | `Inherited_fd of Unix.file_descr
  ]

val bind_from_env :
  ?fd_env:string ->
  ?unix_env:string ->
  default_host:string ->
  default_port:int ->
  unit ->
  bind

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

val cohttp_engine : (module ENGINE)
val httpun_engine : (module ENGINE)
val default_engine : unit -> (module ENGINE)

val serve :
  ?engine:(module ENGINE) ->
  sw:Eio.Switch.t ->
  env:<
    net : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t;
    clock : float Eio.Time.clock_ty Eio.Resource.t;
    ..
  > ->
  config:Server_config.t ->
  bind:bind ->
  stop:unit Eio.Promise.t ->
  ?on_ready:(unit -> unit) ->
  handler ->
  unit

module Router : sig
  type 'env binding

  val public :
    ?max_body_bytes:int ->
    ('params, Shared.Route.Auth.public) Shared.Route.t ->
    ('env -> 'params -> Request.t -> Response.t) ->
    'env binding

  val authenticated :
    ?max_body_bytes:int ->
    ('params, Shared.Route.Auth.authenticated) Shared.Route.t ->
    ('env -> Session.Principal.t -> 'params -> Request.t -> Response.t) ->
    'env binding

  val verified :
    ?max_body_bytes:int ->
    ('params, Shared.Route.Auth.verified) Shared.Route.t ->
    ('env -> Session.Verified_principal.t -> 'params -> Request.t -> Response.t) ->
    'env binding

  val dispatch :
    env:'env ->
    load_principal:(Request.t -> Session.Principal.t option) ->
    on_unauthenticated:(Shared.Route.Group.t -> Request.t -> Response.t) ->
    on_unverified:(Shared.Route.Group.t -> Request.t -> Response.t) ->
    'env binding list ->
    handler
end
