(* MIT License. Bounded S3 XML error envelope decoder without external XML dependencies. *)

type error_envelope = {
  code : string;
  message : string;
  resource : string option;
  request_id : string option;
}

val parse_error_xml : max_bytes:int -> string -> error_envelope option
(** Bounded scanner (truncating input beyond [max_bytes], default [16_384]) that
    extracts [<Code>], [<Message>], [<Resource>], and [<RequestId>] with XML
    entity unescaping ([&lt;], [&gt;], [&amp;], [&quot;], [&apos;]). Returns
    [None] when the body does not contain an [<Error>...<Code>] element. *)
