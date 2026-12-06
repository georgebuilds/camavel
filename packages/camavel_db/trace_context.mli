(** Fiber-local W3C [traceparent] and request correlation metadata propagated
    into SQL comments and structured logs. *)

(** {1 Types and operations} *)

type w3c_traceparent = { trace_id : string; parent_id : string; sampled : bool }

type request_id_error =
  [ `Empty | `Too_long of int | `Invalid_char of char | `All_zero ]

type t = {
  correlation_id : string;
  trace_id : string;
  span_id : string;
  parent_span_id : string option;
  sampled : bool;
}

val key : t Eio.Fiber.key

val current : unit -> t option
(** Reads [Eio.Fiber.get key], catching [Stdlib.Effect.Unhandled _] outside an
    active Eio scheduler and returning [None] when unbound. *)

val current_correlation_id : unit -> string option

val with_context : t -> (unit -> 'a) -> 'a
(** Runs [fn] inside [Eio.Fiber.with_binding key t]. *)

val validate_request_id : string -> (string, request_id_error) result
(** Trims ASCII horizontal whitespace, enforces byte length in [1..128],
    verifies every byte matches [[A-Za-z0-9._:-]], and rejects strings composed
    exclusively of ['0'] and ['-']. *)

val trace_id_of_request_id_opt : string -> string option
(** When a validated [request_id] is already a 32-char hex string or a canonical
    36-char UUID whose 32 hex digits are not all zero, returns its normalized
    32-char lowercase hex [trace_id]; otherwise returns [None]. *)

val parse_traceparent : string -> w3c_traceparent option
(** Parses W3C Trace Context v00 (["00-<32-hex>-<16-hex>-<2-hex>"]), validating
    strictly lowercase ASCII hex per W3C v00 rules, rejecting version ["ff"],
    lengths != 55 after OWS trim, all-zero [trace_id], or all-zero [parent_id].
*)

val format_traceparent : t -> string
(** Formats ["00-<trace_id>-<span_id>-<01|00>"]. *)

val meta_field_name : string
(** Equal to ["_camavel_meta"]. *)

val embed_in_job_payload : t option -> Yojson.Safe.t -> Yojson.Safe.t
(** When [ctx_opt = None], returns the JSON payload unchanged. When [Some ctx]:
    - If payload is [`Assoc kvs] and lacks ["_camavel_meta"] and
      ["_camavel_envelope"], prepends [("_camavel_meta", meta_json)].
    - Otherwise wraps as
      [{"_camavel_envelope": 1, "_camavel_meta": meta_json, "data": payload}].
*)

val unwrap_job_payload : Yojson.Safe.t -> t option * Yojson.Safe.t
(** Extracts optional originating trace metadata (where stored [parentSpanId] or
    [spanId] becomes the restored context's [parent_span_id]) and returns the
    clean user JSON value with ["_camavel_meta"] / ["_camavel_envelope"]
    removed. Malformed metadata is ignored gracefully without failing payload
    decoding. *)

val extract_from_payload_string : string -> t option
(** Parses raw [job_record.payload_json] and returns extracted [t option] (or
    [None] on invalid JSON or absent metadata). *)
