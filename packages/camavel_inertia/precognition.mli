(** Inertia v3 Precognition live-validation header negotiation and scoped
    response helpers. *)

(** {1 Request inspection and error filtering} *)

val is_precognition_request : Camavel_http.Request.t -> bool
(** [true] when request header [Precognition] trims case-insensitively to
    ["true"]. *)

val validate_only_fields : Camavel_http.Request.t -> string list option
(** Returns [Some fields] (trimmed, non-empty tokens) when
    [Precognition-Validate-Only] is present; [None] when absent. *)

val filter_field_errors :
  only:string list option ->
  Camavel_http.Field_errors.t ->
  Camavel_http.Field_errors.t
(** When [only = None], returns all errors unchanged. When [only = Some names],
    retains entries whose key equals a requested name [p], starts with
    [p ^ "."], or equals ["_body"] (malformed request payload). *)

(** {1 Response constructors} *)

val success_response : unit -> Camavel_http.Response.t
(** Emits HTTP [204 No Content] with empty body, [Precognition: true],
    [Precognition-Success: true], and [Vary: Precognition]. *)

val validation_error_response :
  ?message:string -> Camavel_http.Field_errors.t -> Camavel_http.Response.t
(** Emits HTTP [422 Unprocessable Entity] JSON
    [{"message": "...", "errors": { "field": ["msg", ...] }}] with headers
    [Precognition: true] and [Vary: Precognition]. *)

val mark_response : Camavel_http.Response.t -> Camavel_http.Response.t
(** Adds [Precognition: true] and [Vary: Precognition] to non-validation error
    responses (such as [403 Forbidden] or [413 Payload Too Large]) produced
    during a precognitive probe so [laravel-precognition] classifies them
    cleanly without raising a missing-middleware exception. *)

val respond :
  req:Camavel_http.Request.t ->
  ('a, Camavel_http.Field_errors.t) result ->
  Camavel_http.Response.t
(** Applies [filter_field_errors ~only:(validate_only_fields req)] to [Error e];
    emits [success_response ()] when [Ok _] or when the filtered error map is
    empty, and [validation_error_response] otherwise. *)
