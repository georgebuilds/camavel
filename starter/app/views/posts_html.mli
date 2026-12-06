(* MIT License. Pure zero-PPX Camavel_html views for /html/posts HTMX companion. *)

type index_vm = {
  posts : Starter_shared.Posts_contract.post_dto list;
  principal : Camavel_http.Session.Principal.t;
  csrf_token : Camavel_http.Csrf.token;
  title_value : string;
  slug_value : string;
  subtitle_value : string;
  body_value : string;
  publish_now : bool;
  errors : Camavel_http.Field_errors.t;
  flash_success : string option;
  flash_error : string option;
}

type attachments_vm = {
  post_id : Starter_shared.Ids.Post_id.t;
  attachments : Starter_shared.Posts_contract.attachment_dto list;
  csrf_token : Camavel_http.Csrf.token;
  errors : Camavel_http.Field_errors.t;
  flash_success : string option;
}

type edit_vm = {
  post : Starter_shared.Posts_contract.post_dto;
  attachments : Starter_shared.Posts_contract.attachment_dto list;
  principal : Camavel_http.Session.Principal.t;
  csrf_token : Camavel_http.Csrf.token;
  title_value : string;
  slug_value : string;
  body_value : string;
  subtitle_state : Camavel_html.Forms.patch_text_state;
  errors : Camavel_http.Field_errors.t;
  flash_success : string option;
  conflict_message : string option;
}

val index_workspace_node : index_vm -> Camavel_html.node
val edit_panel_node : edit_vm -> Camavel_html.node
val attachments_panel_node : attachments_vm -> Camavel_html.node
val render_index_partial : index_vm -> string
val render_index_page : index_vm -> string
val render_edit_partial : edit_vm -> string

val render_edit_page :
  ?attachment_errors:Camavel_http.Field_errors.t -> edit_vm -> string

val render_attachments_partial : attachments_vm -> string
