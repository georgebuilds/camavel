(** CRLF-proof email header and subject validation preventing header injection.
*)

(** {1 API} *)

val contains_forbidden_ctl : ?allow_htab:bool -> string -> bool
(** Returns [true] if the string contains ['\r'] (0x0D), ['\n'] (0x0A), ['\x00']
    (0x00), any byte in [0x01..0x1F] (except ['\t'] when [allow_htab = true]),
    or DEL ([0x7F]). *)

val validate_subject :
  string -> (string, [ `Invalid_header of string * string ]) result
(** Trims outer horizontal ASCII spaces, rejects empty strings, strings
    exceeding 998 bytes, or strings where
    [contains_forbidden_ctl ~allow_htab:false] is [true]. *)

val validate_custom :
  name:string ->
  value:string ->
  (string * string, [ `Invalid_header of string * string ]) result
(** Enforces RFC 5322 [ftext] field names (length 1..126), rejects reserved
    envelope/MIME header names case-insensitively ([from], [to], [cc], [bcc],
    [reply-to], [subject], [date], [message-id], [mime-version], [content-type],
    [content-transfer-encoding], [return-path], [sender]), and rejects ['\r'],
    ['\n'], ['\x00'], C0/DEL bytes, or values exceeding 998 bytes. *)
