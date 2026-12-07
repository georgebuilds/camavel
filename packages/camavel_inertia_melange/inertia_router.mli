(** Typed Inertia v3 [Router] visit helpers and multipart [FormData] upload
    bindings. *)

(** {1 Modules and types} *)

module Form_data : sig
  type t
  type file

  val create : unit -> t
  val append_string : t -> string -> string -> unit
  val append_file : t -> string -> file -> unit
  val files_from_change_event : React.Event.Form.t -> file array
  val file_name : file -> string
  val file_size : file -> float
end

module Router : sig
  type visit_options = {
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
    on_success : (Inertia_page.raw -> unit) option;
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
    ?on_success:(Inertia_page.raw -> unit) ->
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
    ?on_success:(Inertia_page.raw -> unit) ->
    ?on_error:(Camavel_shared.Field_errors.t -> unit) ->
    ?on_finish:(unit -> unit) ->
    ?data:Js.Json.t ->
    string ->
    unit

  val patch :
    ?error_bag:string ->
    ?preserve_scroll:bool ->
    ?preserve_state:bool ->
    ?on_success:(Inertia_page.raw -> unit) ->
    ?on_error:(Camavel_shared.Field_errors.t -> unit) ->
    ?on_finish:(unit -> unit) ->
    ?data:Js.Json.t ->
    string ->
    unit

  val delete :
    ?error_bag:string ->
    ?preserve_scroll:bool ->
    ?preserve_state:bool ->
    ?on_success:(Inertia_page.raw -> unit) ->
    ?on_error:(Camavel_shared.Field_errors.t -> unit) ->
    ?on_finish:(unit -> unit) ->
    string ->
    unit

  val post_contract :
    ?error_bag:string ->
    ?preserve_scroll:bool ->
    ?preserve_state:bool ->
    ?on_success:(Inertia_page.raw -> unit) ->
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
    ?on_success:(Inertia_page.raw -> unit) ->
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
    ?on_success:(Inertia_page.raw -> unit) ->
    ?on_error:(Camavel_shared.Field_errors.t -> unit) ->
    ?on_finish:(unit -> unit) ->
    Form_data.t ->
    string ->
    unit
end
