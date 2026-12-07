(** Public umbrella interface for Melange Inertia v3 [@inertiajs/react] bindings
    and direct [Js.Json.t] contract codecs. *)

(** {1 Modules and types} *)

module Contract_melange = Contract_melange

module Dom_attrs : sig
  val with_data : (string * string) list -> React.element -> React.element
  val with_testid : string -> React.element -> React.element
end

module Page : sig
  type raw = Inertia_page.raw

  type 'props t = 'props Inertia_page.t = {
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
  val errors : ?bag:string -> _ t -> Camavel_shared.Field_errors.t
  val field_error : ?bag:string -> _ t -> string -> string option

  val decode_shared :
    _ t ->
    key:string ->
    'a Camavel_shared.Contract.t ->
    ('a option, string) result
end

val use_page_raw : unit -> Page.raw

val use_page :
  'props Camavel_shared.Contract.t -> ('props Page.t, string) result

val use_page_exn : 'props Camavel_shared.Contract.t -> 'props Page.t

module Form_data : sig
  type t = Inertia_router.Form_data.t
  type file = Inertia_router.Form_data.file

  val create : unit -> t
  val append_string : t -> string -> string -> unit
  val append_file : t -> string -> file -> unit
  val files_from_change_event : React.Event.Form.t -> file array
  val file_name : file -> string
  val file_size : file -> float
end

module Router : sig
  type visit_options = Inertia_router.Router.visit_options = {
    method_ : Camavel_shared.Route.Method.t;
    data : Js.Json.t option;
    replace : bool;
    preserve_scroll : bool;
    preserve_state : bool;
    only : string list;
    except : string list;
    reset : string list;
    headers : (string * string) list;
    error_bag : string option;
    force_form_data : bool;
    on_start : (unit -> unit) option;
    on_success : (Page.raw -> unit) option;
    on_error : (Camavel_shared.Field_errors.t -> unit) option;
    on_finish : (unit -> unit) option;
  }

  val default_options :
    ?method_:Camavel_shared.Route.Method.t -> unit -> visit_options

  val visit : ?options:visit_options -> string -> unit

  val reload :
    ?only:string list ->
    ?except:string list ->
    ?reset:string list ->
    ?preserve_scroll:bool ->
    ?headers:(string * string) list ->
    ?on_success:(Page.raw -> unit) ->
    ?on_finish:(unit -> unit) ->
    unit ->
    unit

  val get :
    ?preserve_scroll:bool ->
    ?preserve_state:bool ->
    ?only:string list ->
    ?headers:(string * string) list ->
    string ->
    unit

  val post :
    ?error_bag:string ->
    ?preserve_scroll:bool ->
    ?preserve_state:bool ->
    ?on_success:(Page.raw -> unit) ->
    ?on_error:(Camavel_shared.Field_errors.t -> unit) ->
    ?on_finish:(unit -> unit) ->
    ?data:Js.Json.t ->
    string ->
    unit

  val patch :
    ?error_bag:string ->
    ?preserve_scroll:bool ->
    ?preserve_state:bool ->
    ?on_success:(Page.raw -> unit) ->
    ?on_error:(Camavel_shared.Field_errors.t -> unit) ->
    ?on_finish:(unit -> unit) ->
    ?data:Js.Json.t ->
    string ->
    unit

  val delete :
    ?error_bag:string ->
    ?preserve_scroll:bool ->
    ?preserve_state:bool ->
    ?on_success:(Page.raw -> unit) ->
    ?on_error:(Camavel_shared.Field_errors.t -> unit) ->
    ?on_finish:(unit -> unit) ->
    string ->
    unit

  val post_contract :
    ?error_bag:string ->
    ?preserve_scroll:bool ->
    ?preserve_state:bool ->
    ?on_success:(Page.raw -> unit) ->
    ?on_error:(Camavel_shared.Field_errors.t -> unit) ->
    ?on_finish:(unit -> unit) ->
    'input Camavel_shared.Contract.t ->
    'input ->
    string ->
    unit

  val patch_contract :
    ?error_bag:string ->
    ?preserve_scroll:bool ->
    ?preserve_state:bool ->
    ?on_success:(Page.raw -> unit) ->
    ?on_error:(Camavel_shared.Field_errors.t -> unit) ->
    ?on_finish:(unit -> unit) ->
    'input Camavel_shared.Contract.t ->
    'input ->
    string ->
    unit

  val post_multipart :
    ?error_bag:string ->
    ?preserve_scroll:bool ->
    ?preserve_state:bool ->
    ?on_success:(Page.raw -> unit) ->
    ?on_error:(Camavel_shared.Field_errors.t -> unit) ->
    ?on_finish:(unit -> unit) ->
    Form_data.t ->
    string ->
    unit
end

module Form : sig
  type 'input t = 'input Inertia_form.Form.t = {
    data : 'input;
    set_data : ('input -> 'input) -> unit;
    processing : bool;
    is_dirty : bool;
    recently_successful : bool;
    errors : Camavel_shared.Field_errors.t;
    field_error : string -> string option;
    has_errors : bool;
    clear_errors : ?fields:string list -> unit -> unit;
    reset : unit -> unit;
    submit :
      method_:Camavel_shared.Route.Method.t ->
      ?preserve_scroll:bool ->
      ?preserve_state:bool ->
      ?on_success:(unit -> unit) ->
      ?on_error:(Camavel_shared.Field_errors.t -> unit) ->
      ?on_finish:(unit -> unit) ->
      string ->
      unit;
    post :
      ?preserve_scroll:bool ->
      ?preserve_state:bool ->
      ?on_success:(unit -> unit) ->
      string ->
      unit;
    patch :
      ?preserve_scroll:bool ->
      ?preserve_state:bool ->
      ?on_success:(unit -> unit) ->
      string ->
      unit;
    delete :
      ?preserve_scroll:bool ->
      ?preserve_state:bool ->
      ?on_success:(unit -> unit) ->
      string ->
      unit;
  }

  val draft_string : current:string -> string Camavel_shared.Patch.t -> string

  val draft_optional_string :
    current:string option -> string Camavel_shared.Patch.t -> string
end

val use_form :
  ?error_bag:string ->
  contract:'input Camavel_shared.Contract.t ->
  initial:'input ->
  unit ->
  'input Form.t

module Precognition_form : sig
  type 'input t = 'input Inertia_form.Precognition_form.t = {
    form : 'input Form.t;
    validating : bool;
    touched : string -> bool;
    valid : string -> bool;
    invalid : string -> bool;
    touch : string -> unit;
    validate : ?fields:string list -> unit -> unit;
  }
end

val use_precognition_form :
  ?error_bag:string ->
  method_:Camavel_shared.Route.Method.t ->
  url:string ->
  contract:'input Camavel_shared.Contract.t ->
  initial:'input ->
  unit ->
  'input Precognition_form.t

module Head : sig
  val make : ?title:string -> ?children:React.element -> unit -> React.element
  [@@react.component]
end

module Link : sig
  val make :
    href:string ->
    ?method_:Camavel_shared.Route.Method.t ->
    ?as_:string ->
    ?replace:bool ->
    ?preserve_scroll:bool ->
    ?preserve_state:bool ->
    ?only:string list ->
    ?headers:(string * string) list ->
    ?class_name:string ->
    ?testid:string ->
    children:React.element ->
    unit ->
    React.element
  [@@react.component]

  val route_href : ('params, _) Camavel_shared.Route.t -> 'params -> string
end

module Deferred : sig
  val make :
    data:string list ->
    fallback:React.element ->
    children:React.element ->
    unit ->
    React.element
  [@@react.component]
end

module App : sig
  type page_entry = Inertia_app.page_entry

  val page :
    name:string ->
    contract:'props Camavel_shared.Contract.t ->
    (props:'props -> page:'props Page.t -> React.element) ->
    page_entry

  val component_of_entry : page_entry -> Js.Json.t React.component
  val mount : ?id:string -> page_entry list -> unit
end
