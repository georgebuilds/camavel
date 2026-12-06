(** Accessible HTML form controls, validation error summaries, and three-state
    [Patch] field helpers. *)

(** {1 Types and operations} *)

type patch_text_state = Keep of string option | Clear | Set of string

val parse_patch_mode :
  mode_raw:string option ->
  value_raw:string option ->
  string Camavel_shared.Patch.t

val field_error : field_id:string -> string list -> Html.node
val error_summary : ?heading:string -> (string * string list) list -> Html.node

val text_input :
  id:string ->
  name:string ->
  label:string ->
  value:string ->
  ?placeholder:string ->
  ?required:bool ->
  messages:string list ->
  unit ->
  Html.node

val textarea_input :
  id:string ->
  name:string ->
  label:string ->
  value:string ->
  ?rows:int ->
  ?required:bool ->
  messages:string list ->
  unit ->
  Html.node

val patch_text_fieldset :
  field_id:string ->
  name:string ->
  legend:string ->
  state:patch_text_state ->
  ?placeholder:string ->
  messages:string list ->
  unit ->
  Html.node
