(** Named HTTP status code constants and classification helpers. *)

(** {1 Types and operations} *)

type t = int

val switching_protocols : t
(** [101] *)

val ok : t
val created : t
val no_content : t

val partial_content : t
(** [206] *)

val found : t
val see_other : t
val not_modified : t
val bad_request : t
val unauthorized : t
val forbidden : t
val not_found : t
val method_not_allowed : t
val request_timeout : t
val conflict : t
val content_too_large : t
val payload_too_large : t
val unsupported_media_type : t

val range_not_satisfiable : t
(** [416] *)

val csrf_mismatch : t
val unprocessable : t

val upgrade_required : t
(** [426] *)

val too_many_requests : t
val internal_server_error : t
val service_unavailable : t
