type body =
  | Empty
  | String of string
  | Stream of {
      length : int64 option;
      write : Eio.Flow.sink_ty Eio.Resource.t -> unit;
    }

type raw_request = {
  meth : Shared.Route.Method.t;
  raw_target : string;
  headers : (string * string) list;
  content_length : int64 option;
  client_addr : string;
  sw : Eio.Switch.t;
  body_source : unit -> Eio.Flow.source_ty Eio.Resource.t;
}

type raw_response = {
  status : int;
  headers : (string * string) list;
  body : body;
}

val name : string

val serve_socket :
  sw:Eio.Switch.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  header_read_timeout_s:float ->
  idle_keepalive_timeout_s:float ->
  request_deadline_s:float ->
  max_connections:int ->
  shutdown_drain_s:float ->
  socket:[ `Generic | `Unix ] Eio.Net.listening_socket_ty Eio.Resource.t ->
  stop:unit Eio.Promise.t ->
  ?on_ready:(unit -> unit) ->
  (raw_request -> raw_response) ->
  unit
