(** Zero-PPX escaped HTML5, route-linked anchor, CSRF input, and HTMX view
    combinators. *)

type node
type attr

(** {1 Streaming serialization} *)

val write : Buffer.t -> node -> unit
(** Stream [node] directly into [buf] without intermediate per-node string
    allocations. *)

val to_string : ?buf_size:int -> node -> string
(** Serialize [node] to a UTF-8 HTML fragment string (without DOCTYPE). Default
    [buf_size] is 4096. *)

val document : ?buf_size:int -> node -> string
(** Serialize [node] prefixed with [<!DOCTYPE html>]. *)

(** {1 Context-aware escaping and script-safe JSON embedding} *)

val escape_html_buf : Buffer.t -> string -> unit
(** Escape ampersand, angle brackets, double quote, and single quote into [buf]
    using contiguous substring flushes. *)

val escape_html : string -> string
(** Pure string wrapper around [escape_html_buf] for text content. *)

val escape_attr_buf : Buffer.t -> string -> unit
(** Escape attribute value characters (ampersand, angle brackets, double quote,
    and single quote) for double-quoted attributes. *)

val escape_attr : string -> string
(** Pure string wrapper around [escape_attr_buf] for attribute values. *)

val escape_json_for_script : string -> string
(** Rewrite [</] to [<\/], [<!--] to [\u003c!--], U+2028 to [\u2028], and U+2029
    to [\u2029]. Output remains valid RFC 8259 JSON for [JSON.parse] and
    [Yojson.Safe.from_string] while preventing [</script>] tag breakouts and
    HTML comment states. *)

val is_safe_script_json : string -> bool
(** Linear-time check returning [false] if [s] contains raw [</], [<!--],
    U+2028, or U+2029. *)

val json_script :
  ?id:string -> ?attrs:attr list -> raw_json:string -> unit -> node
(** Render [<script type="application/json">...</script>], applying
    [escape_json_for_script] to [raw_json]. *)

val preescaped_json_script :
  ?id:string -> ?attrs:attr list -> escaped_json:string -> unit -> node
(** Render [<script type="application/json">] from JSON already escaped by
    [escape_json_for_script]. Raises [Invalid_argument] when
    [is_safe_script_json escaped_json] is [false]. *)

(** {1 Node constructors and control flow} *)

val empty : node
val txt : string -> node

val text : string -> node
(** Alias for [txt]; escapes HTML text content automatically. *)

val int : int -> node
val int32 : int32 -> node
val int64 : int64 -> node
val fragment : node list -> node
val when_ : bool -> (unit -> node) -> node
val of_option : ('a -> node) -> 'a option -> node
val map_list : ('a -> node) -> 'a list -> node
val el : string -> attr list -> node list -> node
val void_el : string -> attr list -> node

val raw_trusted : string -> node
(** Explicit escape hatch for pre-sanitized HTML strings. Audited in security
    reviews; do not pass untrusted user input to [raw_trusted]. *)

(** {1 Attribute constructors} *)

val attr : string -> string -> attr
(** Validates that the attribute name matches [[A-Za-z0-9_:-]+] and escapes the
    value via [escape_attr_buf]. *)

val bool_attr : string -> bool -> attr
val opt_attr : string -> string option -> attr
val attr_if : bool -> attr -> attr
val no_attr : attr
val classes : string list -> attr
val class_if : bool -> string -> attr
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
val cols : int -> attr
val maxlength : int -> attr
val minlength : int -> attr
val method_ : [ `Get | `Post ] -> attr
val rel : string -> attr
val src : string -> attr
val alt : string -> attr
val aria : string -> string -> attr
val data : string -> string -> attr
val disabled : bool -> attr
val required : bool -> attr
val checked : bool -> attr
val readonly : bool -> attr
val novalidate : bool -> attr
val autofocus : bool -> attr
val defer : bool -> attr

(** {1 Typed routes, forms, and CSRF helpers} *)

val href_route : ('params, _) Camavel_shared.Route.t -> 'params -> attr
val action_route : ('params, _) Camavel_shared.Route.t -> 'params -> attr

val absolute_href_route :
  base_url:string -> ('params, _) Camavel_shared.Route.t -> 'params -> attr

val unsafe_external_href : string -> attr
(** Allows [https:], [http:], [mailto:], and relative paths; raises
    [Invalid_argument] on [javascript:], [data:], and [vbscript:] schemes after
    stripping ASCII control/whitespace bytes. *)

val a_route :
  ?attrs:attr list ->
  ('params, _) Camavel_shared.Route.t ->
  'params ->
  node list ->
  node
(** Render [<a href="...">] with [href] derived statically from
    [Camavel_shared.Route.url]. *)

val csrf_input : Camavel_http.Csrf.token -> node
(** Render [<input type="hidden" name="_csrf" value="...">] using
    [Camavel_http.Csrf.form_field_name] and [Camavel_http.Csrf.token_to_string].
*)

val form_route :
  ?csrf:Camavel_http.Csrf.token ->
  ?attrs:attr list ->
  ('params, _) Camavel_shared.Route.t ->
  'params ->
  node list ->
  node
(** Render [<form>] targeting [Camavel_shared.Route.url]. Uses [method="get"]
    when the route method is [GET], and [method="post"] otherwise. Automatically
    prepends [csrf_input token] when [?csrf] is supplied on non-[GET] routes,
    and prepends [<input type="hidden" name="_method" value="PATCH">] (or
    [PUT]/[DELETE]) when the route method is [PUT], [PATCH], or [DELETE]. *)

(** {1 HTMX 2 attributes, request detectors, and response headers} *)

module Hx : sig
  type swap =
    [ `Inner_html
    | `Outer_html
    | `Text_content
    | `Before_begin
    | `After_begin
    | `Before_end
    | `After_end
    | `Delete
    | `None
    | `Custom of string ]

  val swap_to_string : swap -> string
  val get : ('p, _) Camavel_shared.Route.t -> 'p -> attr
  val post : ('p, _) Camavel_shared.Route.t -> 'p -> attr
  val put : ('p, _) Camavel_shared.Route.t -> 'p -> attr
  val patch : ('p, _) Camavel_shared.Route.t -> 'p -> attr
  val delete : ('p, _) Camavel_shared.Route.t -> 'p -> attr
  val target : string -> attr
  val swap : swap -> attr
  val select : string -> attr
  val push_url : [ `Bool of bool | `Path of string ] -> attr
  val trigger : string -> attr
  val vals_json : string -> attr
  val indicator : string -> attr
  val disabled_elt : string -> attr
  val confirm : string -> attr
  val boost : bool -> attr
  val headers : (string * string) list -> attr
  val csrf_header : Camavel_http.Csrf.token -> attr
  val is_htmx : Camavel_http.Request.t -> bool
  val is_boosted : Camavel_http.Request.t -> bool
  val is_fragment_request : Camavel_http.Request.t -> bool
  val target_id : Camavel_http.Request.t -> string option
  val trigger_name : Camavel_http.Request.t -> string option

  val with_redirect :
    string -> Camavel_http.Response.t -> Camavel_http.Response.t

  val with_retarget :
    string -> Camavel_http.Response.t -> Camavel_http.Response.t

  val with_reswap : swap -> Camavel_http.Response.t -> Camavel_http.Response.t
end

val hx_get : ('params, _) Camavel_shared.Route.t -> 'params -> attr
val hx_post : ('params, _) Camavel_shared.Route.t -> 'params -> attr
val hx_put : ('params, _) Camavel_shared.Route.t -> 'params -> attr
val hx_patch : ('params, _) Camavel_shared.Route.t -> 'params -> attr
val hx_delete : ('params, _) Camavel_shared.Route.t -> 'params -> attr
val hx_target : string -> attr
val hx_swap : Hx.swap -> attr
val hx_select : string -> attr
val hx_push_url : [ `Bool of bool | `Path of string ] -> attr
val is_htmx : Camavel_http.Request.t -> bool
val is_htmx_boosted : Camavel_http.Request.t -> bool
val is_htmx_fragment : Camavel_http.Request.t -> bool

(** {1 Layout shells and validation form partials} *)

module Layout : sig
  type nav_link = { label : string; href_attr : attr; active : bool }

  type shell_props = {
    lang : string;
    title : string;
    stylesheets : string list;
    scripts_defer : string list;
    brand_title : string;
    brand_href : attr;
    badge : string option;
    principal_email : string option;
    nav_links : nav_link list;
    flash_success : string option;
    flash_error : string option;
  }

  val document_shell : shell_props -> node list -> string
end

module Forms : sig
  type patch_text_state = Keep of string option | Clear | Set of string

  val parse_patch_mode :
    mode_raw:string option ->
    value_raw:string option ->
    string Camavel_shared.Patch.t

  val field_error : field_id:string -> string list -> node
  val error_summary : ?heading:string -> (string * string list) list -> node

  val text_input :
    id:string ->
    name:string ->
    label:string ->
    value:string ->
    ?placeholder:string ->
    ?required:bool ->
    messages:string list ->
    unit ->
    node

  val textarea_input :
    id:string ->
    name:string ->
    label:string ->
    value:string ->
    ?rows:int ->
    ?required:bool ->
    messages:string list ->
    unit ->
    node

  val patch_text_fieldset :
    field_id:string ->
    name:string ->
    legend:string ->
    state:patch_text_state ->
    ?placeholder:string ->
    messages:string list ->
    unit ->
    node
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
val aside : attr list -> node list -> node
val div : attr list -> node list -> node
val span : attr list -> node list -> node
val p : attr list -> node list -> node
val h1 : attr list -> node list -> node
val h2 : attr list -> node list -> node
val h3 : attr list -> node list -> node
val h4 : attr list -> node list -> node
val a : attr list -> node list -> node
val ul : attr list -> node list -> node
val ol : attr list -> node list -> node
val li : attr list -> node list -> node
val dl : attr list -> node list -> node
val dt : attr list -> node list -> node
val dd : attr list -> node list -> node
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
