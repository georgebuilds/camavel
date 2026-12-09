(** Strict [Authorization: Bearer] header parsing. *)

(** {1 Limits} *)

val max_token_bytes : int
(** Equal to [256]. A longer bearer value is rejected before token parsing. *)

(** {1 Errors} *)

type error =
  [ `Repeated_header
  | `Empty_value
  | `Invalid_scheme
  | `Malformed
  | `Token_too_long ]

val pp_error : Format.formatter -> error -> unit
val error_to_string : error -> string

(** {1 Parsing} *)

val parse_header_value : string -> (string, error) result
(** Parses one [Authorization] field value. The scheme is matched
    case-insensitively, exactly one or more spaces must follow it, and the
    remaining token must be non-empty, free of whitespace and control
    characters, and at most {!val:max_token_bytes} bytes. Returns
    [Error `Invalid_scheme] for schemes other than [Bearer]. *)

val of_headers : (string * string) list -> (string option, error) result
(** [Ok None] when no [Authorization] header or another scheme is present,
    [Ok (Some token)] for one well-formed bearer header, and
    [Error `Repeated_header] when more than one [Authorization] header is
    present, regardless of scheme. Header names are case-insensitive. *)

val of_request : Camavel_http.Request.t -> (string option, error) result
(** Applies {!val:of_headers} to the request headers. *)
