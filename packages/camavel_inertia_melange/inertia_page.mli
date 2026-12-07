(** Typed Inertia v3 page object accessors and [usePage] bindings. *)

(** {1 Types and operations} *)

type raw
(** Raw Inertia v3 page object returned by [@inertiajs/react]'s [usePage()]. *)

type 'props t = {
  props : 'props;
  component : string;
  url : string;
  version : string option;
  raw : raw;
}

val component_raw : raw -> string
val url_raw : raw -> string
val version_raw : raw -> string option
val props_raw : raw -> Js.Json.t
val flash_raw : raw -> Js.Json.t option
val deferred_props_raw : raw -> (string * string list) list
val merge_props_raw : raw -> string list
val deep_merge_props_raw : raw -> string list
val scroll_props_raw : raw -> Js.Json.t option
val encrypt_history_raw : raw -> bool
val clear_history_raw : raw -> bool

val flash_string : _ t -> string -> string option
(** Reads top-level Inertia v3 [page.flash[key]] (excluded from browser history
    state on Back/Forward navigation). *)

val errors_of_js_object : Js.Json.t -> Camavel_shared.Field_errors.t
(** Extracts flat string or string-array validation messages from a JS object.
*)

val errors_from_raw : ?bag:string -> raw -> Camavel_shared.Field_errors.t

val errors : ?bag:string -> _ t -> Camavel_shared.Field_errors.t
(** Extracts [page.props.errors] when [bag] is omitted or ["default"], or
    [page.props.errors[bag]] when a named error bag (such as ["postCreate"],
    ["postEdit"], ["authRegister"], or ["postAttachment"]) is requested. *)

val field_error : ?bag:string -> _ t -> string -> string option
(** Returns the first validation message for [field] inside [?bag], if any. *)

val decode_shared :
  _ t ->
  key:string ->
  'a Camavel_shared.Contract.t ->
  ('a option, string) result
(** Decodes an optional shared prop key (for example, ["auth"]) from
    [page.props] using [Contract_melange.decode]. *)

val use_page_raw : unit -> raw
val use_page : 'props Camavel_shared.Contract.t -> ('props t, string) result
val use_page_exn : 'props Camavel_shared.Contract.t -> 'props t
