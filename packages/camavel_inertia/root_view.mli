(* MIT License. Inertia v3 HTML5 root shell view rendered via Camavel_html. *)

type props = {
  app_id : string;
  escaped_page_json : string;
  title : string;
  entry_js : string;
  entry_css : string list;
  dev_vite_origin : string option;
  react_refresh : bool;
  lang : string;
  body_class : string;
}

val render : props -> string
(** Renders the HTML5 document via [Camavel_html.document], emitting
    [<div id="<app_id>"></div>] (without any legacy [data-page] attribute on the
    mount div) followed immediately by
    [<script type="application/json" data-page="<app_id>">...</script>] via
    [Camavel_html.preescaped_json_script]. *)
