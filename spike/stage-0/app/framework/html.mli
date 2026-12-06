(* License: MIT. Zero PPX dependencies; Stdlib + Shared only. *)

type node
type attr

(** {1 Streaming serialization} *)

val write : Buffer.t -> node -> unit
(** Stream [node] directly into [buf] without intermediate string allocations. *)

val to_string : ?buf_size:int -> node -> string
(** Render [node] to a UTF-8 HTML fragment string. Default [buf_size] is 4096. *)

val document : ?buf_size:int -> node -> string
(** Render [node] prefixed with [<!DOCTYPE html>]. *)

(** {1 Context-aware escaping and JSON script embedding} *)

val escape_text : Buffer.t -> string -> unit
(** Escape [&], [<], [>], double quote, and single quote directly into [buf] using clean slice copies. *)

val escape_json_for_script : string -> string
(** Rewrite [</] to [<\/], [<!--] to [\u003c!--], U+2028 to [\u2028], and U+2029 to [\u2029]
    so JSON payloads remain valid RFC 8259 JSON while remaining inert inside HTML [<script>]
    elements. *)

val is_safe_script_json : string -> bool
(** Fast O(n) guard verifying that a pre-escaped JSON payload does not contain raw
    [</], [<!--], U+2028, or U+2029 sequences. *)

val json_script : ?id:string -> ?attrs:attr list -> raw_json:string -> unit -> node
(** Emit [<script type="application/json">...</script>], applying [escape_json_for_script]. *)

val preescaped_json_script : ?id:string -> ?attrs:attr list -> escaped_json:string -> unit -> node
(** Emit [<script type="application/json">] from JSON already escaped via [escape_json_for_script].
    Raises [Invalid_argument] if [is_safe_script_json escaped_json] is [false], preventing both
    double-escaping and unescaped [</script>] injection. *)

(** {1 Nodes and composition} *)

val empty : node
val text : string -> node
val int : int -> node
val int32 : int32 -> node
val fragment : node list -> node
val when_ : bool -> (unit -> node) -> node
val of_option : ('a -> node) -> 'a option -> node
val el : string -> attr list -> node list -> node
val void_el : string -> attr list -> node

val unsafe_raw_html : string -> node
(** Explicit escape hatch for trusted pre-sanitized HTML. Flagged in security audits. *)

(** {1 Attributes} *)

val attr : string -> string -> attr
val bool_attr : string -> bool -> attr
val opt_attr : string -> string option -> attr
val attr_if : bool -> attr -> attr
val no_attr : attr
val classes : string list -> attr
val class_if : bool -> string -> attr

(** Standard typed attributes *)
val id : string -> attr
val class_ : string -> attr
val style : string -> attr
val title_attr : string -> attr
val role : string -> attr
val lang : string -> attr
val charset : string -> attr
val content : string -> attr
val name : string -> attr
val value : string -> attr
val type_ : string -> attr
val for_ : string -> attr
val placeholder : string -> attr
val rows : int -> attr
val method_ : [ `Get | `Post ] -> attr
val rel : string -> attr
val src : string -> attr
val alt : string -> attr
val width : string -> attr
val height : string -> attr
val cellspacing : string -> attr
val cellpadding : string -> attr
val aria : string -> string -> attr
val data : string -> string -> attr
val disabled : bool -> attr
val required : bool -> attr
val checked : bool -> attr
val readonly : bool -> attr
val novalidate : bool -> attr
val autofocus : bool -> attr
val defer : bool -> attr

(** {1 Typed route links, forms, and CSRF} *)

val href : ('params, _) Shared.Route.t -> 'params -> attr
(** Generate a type-checked [href="..."] attribute via [Shared.Route.url]. *)

val form_action : ('params, _) Shared.Route.t -> 'params -> attr
(** Generate a type-checked [action="..."] attribute via [Shared.Route.url]. *)

val absolute_href : base_url:string -> ('params, _) Shared.Route.t -> 'params -> attr
(** Generate an absolute [href="https://..."] attribute for emails without raw path strings. *)

val unsafe_external_href : string -> attr
(** Explicit escape hatch for external URLs. Rejects [javascript:], [data:], and [vbscript:] schemes. *)

val csrf_input : ?field_name:string -> string -> node
(** Render [<input type="hidden" name="_csrf" value="...">] with escaped token value. *)

(** {1 Typed HTMX attributes} *)

module Hx : sig
  type swap =
    [ `Inner_html
    | `Outer_html
    | `Before_begin
    | `After_begin
    | `Before_end
    | `After_end
    | `Delete
    | `None
    | `Custom of string ]

  val get : ('params, _) Shared.Route.t -> 'params -> attr
  val post : ('params, _) Shared.Route.t -> 'params -> attr
  val put : ('params, _) Shared.Route.t -> 'params -> attr
  val patch : ('params, _) Shared.Route.t -> 'params -> attr
  val delete : ('params, _) Shared.Route.t -> 'params -> attr
  val target : string -> attr
  val swap : swap -> attr
  val select : string -> attr
  val trigger : string -> attr
  val vals : string -> attr
  val headers : (string * string) list -> attr
  val csrf_header : ?header_name:string -> string -> attr
  val indicator : string -> attr
  val push_url : bool -> attr
  val disabled_elt : string -> attr
end

(** {1 Standard HTML5 element constructors} *)

val html : attr list -> node list -> node
val head : attr list -> node list -> node
val title : attr list -> node list -> node
val meta : attr list -> node
val link : attr list -> node
val script : attr list -> node list -> node
val body : attr list -> node list -> node
val main : attr list -> node list -> node
val header : attr list -> node list -> node
val footer : attr list -> node list -> node
val nav : attr list -> node list -> node
val section : attr list -> node list -> node
val article : attr list -> node list -> node
val div : attr list -> node list -> node
val span : attr list -> node list -> node
val p : attr list -> node list -> node
val h1 : attr list -> node list -> node
val h2 : attr list -> node list -> node
val h3 : attr list -> node list -> node
val a : attr list -> node list -> node
val ul : attr list -> node list -> node
val ol : attr list -> node list -> node
val li : attr list -> node list -> node
val form : attr list -> node list -> node
val fieldset : attr list -> node list -> node
val legend : attr list -> node list -> node
val label : attr list -> node list -> node
val input : attr list -> node
val textarea : attr list -> node list -> node
val select : attr list -> node list -> node
val option_ : attr list -> node list -> node
val button : attr list -> node list -> node
val table : attr list -> node list -> node
val thead : attr list -> node list -> node
val tbody : attr list -> node list -> node
val tr : attr list -> node list -> node
val th : attr list -> node list -> node
val td : attr list -> node list -> node
val strong : attr list -> node list -> node
val em : attr list -> node list -> node
val code : attr list -> node list -> node
val pre : attr list -> node list -> node
val small : attr list -> node list -> node
val br : attr list -> node
val hr : attr list -> node
val img : attr list -> node
