(** Per-request Eio timeout enforcement producing [408 Request Timeout]
    responses and cancelling stalled handlers cleanly. *)

(** {1 API} *)

val default_timeout_response : timeout_s:float -> Request.t -> Response.t
(** Returns HTTP [408 Request Timeout] with header ["Connection: close"],
    emitting JSON [{"error": "request_timeout", "deadlineSeconds": ...}] for
    JSON or Inertia requests and plain text otherwise. *)

val with_deadline :
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  timeout_s:float ->
  ?on_timeout:(timeout_s:float -> Request.t -> Response.t) ->
  (Request.t -> Response.t) ->
  Request.t ->
  Response.t
(** Executes the inner handler inside [Eio.Time.with_timeout clock timeout_s].
    Re-raises [Eio.Cancel.Cancelled] when the parent connection switch itself
    was cancelled rather than converting client disconnects into [408]. *)
