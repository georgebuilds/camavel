(** Deterministic Alcotest assertions and stub helpers over
    [Camavel_http.Client.Fake] outbound HTTP requests. *)

(** {1 Fake re-export} *)

module Fake = Camavel_http.Client.Fake

(** {1 Assertions} *)

val assert_nothing_sent : Camavel_http.Client.Fake.handle -> unit
val assert_sent_count : int -> Camavel_http.Client.Fake.handle -> unit

val assert_sent :
  ?meth:Camavel_http.Method.t ->
  ?url_prefix:string ->
  ?url_exact:string ->
  ?header:string * string ->
  ?body_contains:string ->
  Camavel_http.Client.Fake.handle ->
  Camavel_http.Client.recorded_request
(** Asserts at least one recorded request matches the supplied filters and
    returns the latest matching [recorded_request]. Fails with a diagnostic
    summary of recorded requests when no match is found. *)

val assert_not_sent :
  ?meth:Camavel_http.Method.t ->
  ?url_prefix:string ->
  ?url_exact:string ->
  Camavel_http.Client.Fake.handle ->
  unit

val assert_header :
  string -> string -> Camavel_http.Client.recorded_request -> unit

val assert_bearer_token :
  Camavel_http.Secret.t -> Camavel_http.Client.recorded_request -> unit
(** Verifies that [Authorization: Bearer <token>] matches the supplied
    [Secret.t] without echoing the raw secret on failure. *)

val assert_json_body : Camavel_http.Client.recorded_request -> Yojson.Safe.t
(** Parses [req.body] as JSON or fails the Alcotest assertion. *)

val assert_form_field :
  name:string -> expected:string -> Camavel_http.Client.recorded_request -> unit
(** Decodes an [application/x-www-form-urlencoded] request body and verifies
    that [name] has value [expected]. *)
