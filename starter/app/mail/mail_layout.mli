(* MIT License. Shared zero-PPX HTML5 email layout shell and safe URL joiner. *)

val render_card :
  app_name:string ->
  eyebrow:string ->
  heading:string ->
  paragraphs:Camavel_html.node list ->
  cta_label:string ->
  cta_href:string ->
  footer_note:string ->
  Camavel_html.node
(** Renders a 600px table-based HTML5 email document shell through
    [Camavel_html], validating [cta_href] via
    [Camavel_html.unsafe_external_href] so [javascript:] and [data:] URLs are
    rejected at render time. *)

val join_base_url : base_url:string -> path_and_query:string -> string
(** Joins configured [Config.app_url] with a leading-slash relative path,
    ignoring any untrusted request [Host] or [X-Forwarded-Host] header. *)
