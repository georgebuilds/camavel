(** Core zero-PPX HTML5 DOM nodes, automatic HTML/attribute escaping,
    route-typed URL attributes, and CSRF hidden inputs. *)

(** {1 Types and operations} *)

type node
type attr

val write : Buffer.t -> node -> unit
val to_string : ?buf_size:int -> node -> string
val document : ?buf_size:int -> node -> string
val escape_html_buf : Buffer.t -> string -> unit
val escape_html : string -> string
val escape_attr_buf : Buffer.t -> string -> unit
val escape_attr : string -> string
val escape_json_for_script : string -> string
val is_safe_script_json : string -> bool

val json_script :
  ?id:string -> ?attrs:attr list -> raw_json:string -> unit -> node

val preescaped_json_script :
  ?id:string -> ?attrs:attr list -> escaped_json:string -> unit -> node

val empty : node
val txt : string -> node
val text : string -> node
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
val attr : string -> string -> attr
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
val href_route : ('params, _) Camavel_shared.Route.t -> 'params -> attr
val action_route : ('params, _) Camavel_shared.Route.t -> 'params -> attr

val absolute_href_route :
  base_url:string -> ('params, _) Camavel_shared.Route.t -> 'params -> attr

val unsafe_external_href : string -> attr

val a_route :
  ?attrs:attr list ->
  ('params, _) Camavel_shared.Route.t ->
  'params ->
  node list ->
  node

val csrf_input : Camavel_http.Csrf.token -> node

val form_route :
  ?csrf:Camavel_http.Csrf.token ->
  ?attrs:attr list ->
  ('params, _) Camavel_shared.Route.t ->
  'params ->
  node list ->
  node

val encode_json_string : Buffer.t -> string -> unit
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
