(** Content-negotiated JSON and form-encoded request decoding and applicative
    validation helpers. *)

(** {1 Modules and types} *)

module Raw_input : sig
  type format = Json_object | Form_urlencoded
  type t

  val of_json_assoc : (string * Yojson.Safe.t) list -> t
  val of_form_fields : (string * string list) list -> t
  val format : t -> format
  val has_key : t -> string -> bool

  val field_opt : t -> string -> string option Validation.t
  (** Returns [Ok None] when the field is absent, [Ok (Some s)] when present as
      a string, and [Error] when a JSON property is present with a non-scalar or
      incompatible JSON type (for example, an array where a string is expected).
  *)

  val bool_field : t -> ?default:bool -> string -> bool Validation.t

  val int32_count_field :
    t -> string -> Camavel_shared.Id.Int32_count.t Validation.t

  val patch_string_field :
    t -> string -> string Camavel_shared.Patch.t Validation.t
  (** On [Json_object]: omitted key -> [Ok Keep], [null] -> [Ok Clear], string
      [s] -> [Ok (Set s)], other JSON type -> [Error]. On [Form_urlencoded]:
      reads [<name>_mode] (["keep" | "clear" | "set"]) and [<name>] via
      [Camavel_html.Forms.parse_patch_mode]; when [<name>_mode] is absent,
      treats present [<name>] as [Set] and absent [<name>] as [Keep]. *)
end

type parse_failure =
  | Payload_too_large of int
  | Unsupported_media_type of string option
  | Malformed_body of Camavel_http.Field_errors.t

val decode_raw :
  ?max_bytes:int ->
  Camavel_http.Request.t ->
  (Raw_input.t, parse_failure) result

val validate_raw :
  ?max_bytes:int ->
  Camavel_http.Request.t ->
  (Raw_input.t -> 'a Validation.t) ->
  ( 'a,
    [ `Payload_too_large of int
    | `Unsupported_media_type of string option
    | `Invalid of Validation.Field_errors.t ] )
  result

val validate_contract :
  ?max_bytes:int ->
  'raw Camavel_shared.Contract.t ->
  ('raw -> 'domain Validation.t) ->
  Camavel_http.Request.t ->
  ( 'domain,
    [ `Payload_too_large of int
    | `Unsupported_media_type of string option
    | `Invalid of Validation.Field_errors.t ] )
  result

val field_errors_of_contract_errors :
  Camavel_http.Contract_yojson.decode_error list -> Validation.Field_errors.t

val expects_json_api : Camavel_http.Request.t -> bool
(** True when request path starts with ["/api/"] or [Accept] contains
    ["application/json"] while both [X-Inertia] and [HX-Request] are absent. *)

val validation_json_envelope : Validation.Field_errors.t -> Yojson.Safe.t

val invalid_response :
  ?session:Camavel_http.Session.t ->
  ?fallback_url:string ->
  ?htmx_render:(Validation.Field_errors.t -> Camavel_html.node) ->
  Camavel_http.Request.t ->
  Validation.Field_errors.t ->
  Camavel_http.Response.t
(** Emits: 1. [422 Unprocessable Entity] JSON envelope when
    [expects_json_api req] is true; 2. [422 Unprocessable Entity] HTML fragment
    with [HX-Reswap: outerHTML] when [Camavel_html.is_htmx_fragment req] is
    true; 3. [Camavel_inertia.redirect_with_errors] ([303 See Other] on
    [PUT]/[PATCH]/[DELETE]/[QUERY], [302 Found] on [POST]/[GET]) storing
    [Field_errors.t] under [X-Inertia-Error-Bag] in [session] otherwise. *)

type version_conflict = {
  resource : string;
  id : string;
  expected_version : Camavel_shared.Id.Int32_count.t;
  actual_version : Camavel_shared.Id.Int32_count.t;
  latest_json : Yojson.Safe.t;
  message : string;
}

val conflict_json_envelope : version_conflict -> Yojson.Safe.t

val conflict_response :
  ?session:Camavel_http.Session.t ->
  ?fallback_url:string ->
  ?htmx_render:(version_conflict -> Camavel_html.node) ->
  Camavel_http.Request.t ->
  version_conflict ->
  Camavel_http.Response.t
(** Emits: 1. [409 Conflict] JSON envelope including [expectedVersion],
    [actualVersion], and [latest] DTO when [expects_json_api req] is true; 2.
    [409 Conflict] HTML fragment with [HX-Reswap: outerHTML] when
    [Camavel_html.is_htmx_fragment req] is true; 3. [303 See Other] redirect via
    [Camavel_inertia.redirect_with_errors] populating field ["version"] in
    [X-Inertia-Error-Bag] and setting single-hop session flash key ["conflict"]
    with [{resource, id, expectedVersion, actualVersion}] for Inertia / browser
    edit pages. *)

val precognition_or_run_raw :
  ?max_bytes:int ->
  ?session:Camavel_http.Session.t ->
  ?fallback_url:string ->
  ?htmx_render:(Validation.Field_errors.t -> Camavel_html.node) ->
  ?check_readonly:('a -> unit Validation.t) ->
  req:Camavel_http.Request.t ->
  validate:(Raw_input.t -> 'a Validation.t) ->
  on_submit:('a -> Camavel_http.Response.t) ->
  unit ->
  Camavel_http.Response.t
(** Unified validation and Precognition entrypoint for [Raw_input.t] handlers:
    1. Decodes and validates [req] via [validate_raw ?max_bytes req validate].
    2. When [Ok domain] and [check_readonly] is provided, runs [check_readonly]
    (intended for pure or read-only checks such as uniqueness queries or
    [Gate.authorize] checks). 3. If
    [Camavel_inertia.Precognition.is_precognition_request req] is [true]:
    returns [Precognition.respond] ([204] or scoped [422]), or marks [413] /
    [415] with [Precognition.mark_response], and does not invoke [on_submit]. 4.
    Otherwise: on [Ok domain] invokes [on_submit domain], and on error delegates
    to [invalid_response] / [413] / [415]. *)

val precognition_or_run_contract :
  ?max_bytes:int ->
  ?session:Camavel_http.Session.t ->
  ?fallback_url:string ->
  ?htmx_render:(Validation.Field_errors.t -> Camavel_html.node) ->
  ?check_readonly:('domain -> unit Validation.t) ->
  req:Camavel_http.Request.t ->
  contract:'raw Camavel_shared.Contract.t ->
  validate:('raw -> 'domain Validation.t) ->
  on_submit:('domain -> Camavel_http.Response.t) ->
  unit ->
  Camavel_http.Response.t
(** Contract-typed counterpart using [validate_contract]. Preserves full 3-state
    [Patch.t] and [Int64_bigint] decoding during Precognition dry runs. *)
