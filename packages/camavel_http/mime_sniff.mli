(** Pure 512-byte magic-signature MIME classifier and decoder-free image header
    dimension parser for verifying streamed uploads independently of
    client-supplied extensions. *)

(** {1 Overview} *)

(** Canonical verified MIME types admitted by Camavel's default starter policy.
*)
type verified_mime =
  | Pdf  (** "application/pdf" *)
  | Png  (** "image/png" *)
  | Jpeg  (** "image/jpeg" *)
  | Webp  (** "image/webp" *)
  | Text_plain  (** "text/plain" *)

type dimensions = { width : int; height : int }

type rejection =
  | Empty_payload
  | Blocked_active_content of { detected : string }
      (** Disguised HTML, XHTML, XML, SVG, or script-bearing PDF/text polyglot
          (e.g. ["text/html"], ["image/svg+xml"], ["application/xhtml+xml"]). *)
  | Blocked_executable of { detected : string }
      (** ELF, PE/MZ, Mach-O, WebAssembly, or ["#!..."] interpreter script (e.g.
          ["application/x-elf"], ["application/x-dosexec"],
          ["application/x-mach-binary"], ["application/wasm"],
          ["text/x-shellscript"]). *)
  | Binary_or_invalid_utf8
      (** Contains NUL bytes, non-whitespace control bytes, or invalid UTF-8
          while not matching any of the binary magic-byte signatures. *)
  | Disallowed_mime of { detected : string; allowed : string list }
      (** Matched a valid signature that is not enabled in the caller's
          [allowlist]. *)
  | Invalid_image_header of { detected : string; reason : string }
      (** The image signature matched, but its dimension-bearing header was
          truncated, malformed, or unsupported. *)
  | Image_dimensions_exceeded of {
      detected : string;
      width : int64;
      height : int64;
      max_width : int;
      max_height : int;
    }  (** The declared dimensions exceed the configured decode-safety cap. *)

val max_sniff_bytes : int
(** Equal to [512]. *)

val max_image_header_bytes : int
(** Equal to [65_536]. Multipart retains at most this many initial image bytes
    while looking for dimensions, preserving bounded memory. *)

val default_max_image_width : int
(** Equal to [8_192] pixels. *)

val default_max_image_height : int
(** Equal to [8_192] pixels. *)

val default_allowlist : verified_mime list
(** [[Pdf; Png; Jpeg; Webp; Text_plain]]. *)

val to_mime_string : verified_mime -> string
val of_mime_string : string -> verified_mime option
val equal : verified_mime -> verified_mime -> bool
val pp : Format.formatter -> verified_mime -> unit
val pp_rejection : Format.formatter -> rejection -> unit
val rejection_to_user_message : rejection -> string

val image_dimensions :
  ?max_width:int -> ?max_height:int -> string -> (dimensions, rejection) result
(** Reads dimensions directly from PNG [IHDR], JPEG [SOF0], [SOF1], or [SOF2],
    and WebP [VP8 ], [VP8L], or [VP8X] headers without decoding pixels or using
    C bindings. JPEG APP/COM segments and non-image WebP RIFF chunks are skipped
    with bounds checks. Width and height must be positive and are checked
    against [max_width] and [max_height] (both default to [8192]) before being
    returned. The input must include the complete dimension-bearing header;
    [Multipart] supplies at most [max_image_header_bytes]. *)

val sniff :
  ?allowlist:verified_mime list ->
  is_complete:bool ->
  string ->
  (verified_mime, rejection) result
(** Inspects up to the first [512] bytes of [prefix] (passing
    [~is_complete:true] when the entire upload is [<= 512] bytes so trailing
    UTF-8 multibyte splits are distinguished from truncated invalid UTF-8):
    - [Pdf]: bytes [0..6] match ["%PDF-1."] or ["%PDF-2."] at offset 0 AND the
      header prefix prior to any ["stream"] keyword does not contain case-folded
      ["<html"], ["<script"], ["<svg"], ["<!doctype"], or ["<iframe"] tags.
    - [Png]: at least 24 bytes starting with ["\x89PNG\r\n\x1a\n"] at offset 0
      and ["IHDR"] at bytes [12..15].
    - [Jpeg]: at least 4 bytes starting with ["\xff\xd8\xff"] at offset 0.
    - [Webp]: at least 12 bytes with ["RIFF"] at [0..3] and ["WEBP"] at [8..11].
    - Rejects ELF ["\x7fELF"], PE ["MZ"], Mach-O
      ["\xfe\xed\xfa\xce" | "\xce\xfa\xed\xfe" | "\xfe\xed\xfa\xcf" |
       "\xcf\xfa\xed\xfe" | "\xca\xfe\xba\xbe"], WebAssembly ["\x00asm"], and
      shebang ["#!"] (after optional UTF-8 BOM ["\xef\xbb\xbf"]) as
      [Blocked_executable].
    - Rejects leading or embedded ["<!doctype"], ["<html"], ["<head"],
      ["<body"], ["<script"], ["<svg"], ["<?xml"], ["<iframe"], ["<object"], or
      ["<embed"] in the 512-byte prefix as [Blocked_active_content].
    - [Text_plain]: non-empty valid UTF-8 (allowing 1..3 trailing
      lead/continuation bytes only when [is_complete = false] and
      [String.length prefix = 512]), without NUL bytes and without control bytes
      outside ['\t'], ['\n'], and ['\r']. *)
