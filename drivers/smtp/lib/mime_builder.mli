(** RFC 5322 and RFC 2045/2046/2047 MIME builder with RFC 5321 dot-stuffing and
    CRLF normalization. *)

(** {1 Types and operations} *)

type rendered_mime = {
  message_id : string;
      (** Generated ["<32hex_csprng>@<sender_domain>"] (without angle brackets).
      *)
  envelope_from : string;
      (** Validated reverse-path addr-spec for [MAIL FROM:<...>]. *)
  envelope_recipients : string list;
      (** Deduplicated union of [to_], [cc], and [bcc] addr-specs for
          [RCPT TO:<...>]. *)
  crlf_message : string;
      (** Complete RFC 5322 + RFC 2046 message with canonical ["\r\n"] line
          endings, every line [<= 998] octets (wrapped at [<= 76] octets via
          quoted-printable and RFC 2047 encoded-words), and zero [Bcc:] header
          lines. *)
  dot_stuffed_data_payload : string;
      (** [dot_stuff crlf_message ^ ".\r\n"], ready to write after SMTP [354].
      *)
}

val canonicalize_crlf : string -> string
(** Normalizes ["\r\n"], bare ["\n"], and bare ["\r"] to ["\r\n"]. *)

val encode_quoted_printable : string -> string
(** Canonicalizes line breaks to ["\r\n"] and encodes input per RFC 2045 Section
    6.7 with soft line breaks (["=\r\n"]) at [<= 76] octets, encoding ['='],
    trailing spaces/tabs, control bytes, and bytes [>= 0x7F] as uppercase [=XX].
*)

val encode_rfc2047_phrase_or_subject : string -> string
(** Returns pure printable ASCII unchanged (when [<= 72] bytes) and encodes
    non-ASCII UTF-8 or overlong phrases as folded ["=?UTF-8?B?<base64>?="] words
    separated by ["\r\n "]. *)

val dot_stuff : string -> string
(** Implements RFC 5321 Section 4.5.2 transparency: normalizes line endings to
    ["\r\n"], ensures trailing ["\r\n"], and prepends an extra ['.'] to every
    line whose first byte is ['.']. *)

val dot_unstuff : string -> string
(** Inverse of [dot_stuff] used by [Smtp_mock_server] and round-trip QCheck2
    properties: strips one leading ['.'] from every CRLF line starting with
    ['.']. *)

val build :
  now:Ptime.t ->
  ?boundary:string ->
  ?message_id:string ->
  Camavel.Mail.message ->
  (rendered_mime, Camavel.Mail.error) result
(** Runs [Camavel.Mail.validate_message], rejects angle brackets or whitespace
    in envelope addr-specs, formats [Date], [Message-ID], [From], [To], optional
    [Cc], optional [Reply-To], [Subject], [MIME-Version: 1.0], and validated
    custom headers, omits [Bcc] from all headers, and emits either a single
    [text/plain; charset=utf-8] quoted-printable body (when [html_body = None])
    or a [multipart/alternative] body with [text/plain] first and [text/html]
    second. *)
