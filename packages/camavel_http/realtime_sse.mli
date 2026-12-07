(** RFC-compliant Server-Sent Events ([text/event-stream]) frame encoder with
    injection-safe multi-line [data:] splitting. *)

(** {1 Types and operations} *)

type frame = {
  id : string option;
  event : string option;
  data : string;
  retry_ms : int option;
}

val encode_frame : frame -> string
(** Rejects CR, LF, or NUL in [id] and [event] via [Invalid_argument], splits
    [data] on ["\r\n"], ["\n"], and ["\r"] so every line emits its own
    ["data: <line>\n"], and terminates with ["\n"]. *)

val heartbeat_comment : string
(** Equal to [": keep-alive\n\n"]. *)
