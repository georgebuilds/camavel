type subtitle_input =
  | Keep of string option
  | Clear
  | Set of string

type vm = {
  post : Shared.Posts_contract.Post_dto.t;
  principal : Framework.Session.Principal.t;
  csrf_token : string;
  title_value : string;
  body_value : string;
  subtitle_input : subtitle_input;
  errors : Domain.Validation.Field_errors.t;
  flash_message : string option;
}

val render_canary : post_id:Shared.Ids.Post_id.t -> title:string -> string
val render_page : vm -> string
val render_form_partial : vm -> string
