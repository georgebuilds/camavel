(** Typed HTMX 2 attribute builders, request detectors, and response trigger
    headers. *)

(** {1 Types and operations} *)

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
val get : ('p, _) Camavel_shared.Route.t -> 'p -> Html.attr
val post : ('p, _) Camavel_shared.Route.t -> 'p -> Html.attr
val put : ('p, _) Camavel_shared.Route.t -> 'p -> Html.attr
val patch : ('p, _) Camavel_shared.Route.t -> 'p -> Html.attr
val delete : ('p, _) Camavel_shared.Route.t -> 'p -> Html.attr
val target : string -> Html.attr
val swap : swap -> Html.attr
val select : string -> Html.attr
val push_url : [ `Bool of bool | `Path of string ] -> Html.attr
val trigger : string -> Html.attr
val vals_json : string -> Html.attr
val indicator : string -> Html.attr
val disabled_elt : string -> Html.attr
val confirm : string -> Html.attr
val boost : bool -> Html.attr
val headers : (string * string) list -> Html.attr
val csrf_header : Camavel_http.Csrf.token -> Html.attr
val is_htmx : Camavel_http.Request.t -> bool
val is_boosted : Camavel_http.Request.t -> bool
val is_fragment_request : Camavel_http.Request.t -> bool
val target_id : Camavel_http.Request.t -> string option
val trigger_name : Camavel_http.Request.t -> string option
val with_redirect : string -> Camavel_http.Response.t -> Camavel_http.Response.t
val with_retarget : string -> Camavel_http.Response.t -> Camavel_http.Response.t
val with_reswap : swap -> Camavel_http.Response.t -> Camavel_http.Response.t
