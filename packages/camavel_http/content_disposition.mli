(** Filename sanitization, RFC 6266/5987 [Content-Disposition] formatting, and
    hardened attachment download headers. *)

(** {1 API} *)

val sanitize_filename : string -> string
(** Strips directory components (both ['/'] and ['\\']), NUL bytes, ASCII
    control characters ([0x00..0x1F], [0x7F]), and Unicode bidirectional
    override/isolate codepoints (U+200E, U+200F, U+202A..U+202E,
    U+2066..U+2069), replaces invalid UTF-8 byte sequences with ['_'], trims
    leading/trailing dots and spaces, truncates cleanly on a UTF-8 codepoint
    boundary to at most [200] bytes, and returns ["attachment"] when the
    resulting string would be empty. *)

val attachment_header_value : filename:string -> string
(** Formats
    [attachment; filename="<ascii_fallback>"; filename*=UTF-8''<rfc5987>] after
    passing the input through [sanitize_filename].
    - [<ascii_fallback>] replaces every non-ASCII codepoint and every ['"'],
      ['\\'], [';'], and ['%'] character with ['_'].
    - [<rfc5987>] emits RFC 5987 [attr-char] bytes literally
      ([A-Za-z0-9!#$&+-.^_`|~]) and encodes all other UTF-8 octets as uppercase
      [%HH]. *)

val download_headers :
  filename:string ->
  mime_type:string ->
  byte_size:int64 ->
  sha256_hex:string ->
  Headers.t
(** Builds the complete hardened header set for an authorized attachment stream:
    - [Content-Type]: [<mime_type>] (with ["; charset=utf-8"] appended for
      ["text/plain"])
    - [Content-Length]: decimal [Int64.to_string byte_size]
    - [Content-Disposition]: [attachment_header_value ~filename]
    - [X-Content-Type-Options]: ["nosniff"]
    - [Cache-Control]: ["private, no-store"]
    - [Content-Security-Policy]: ["sandbox"]
    - [Cross-Origin-Resource-Policy]: ["same-origin"]
    - [ETag]: ["\"sha256:" ^ sha256_hex ^ "\""] *)
