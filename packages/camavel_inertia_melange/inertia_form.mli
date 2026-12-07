(** Contract-backed typed React form hook over Inertia v3 with three-state
    [Patch] draft helpers. *)

(** {1 Modules and types} *)

module Form : sig
  type 'input t = {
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
  type 'input t = {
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
(** Wraps [use_form] with live Precognition validation: sends
    [Precognition: true], [Precognition-Validate-Only], and [X-XSRF-TOKEN] via
    [fetch] with [AbortController] superseding cancellation, clears field errors
    on [204] with [Precognition-Success: true], and merges scoped field errors
    on [422]. *)
