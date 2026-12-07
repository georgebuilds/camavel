(** Inertia v3 HTML5 root shell view rendered via [Camavel_html] with escaped
    page JSON, server-side [<head>] nodes, optional SSR markup injection, and
    Vite asset tags. *)

(** {1 Types and operations} *)

type ssr_payload = { head : string list; body_html : string }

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
  head : Camavel_html.node list;
  ssr : ssr_payload option;
}
(** Root document inputs passed to {!render}.
    - [head] nodes are rendered inside [<head>] right after [<title>] (before
      optional SSR head tags and Vite asset tags) so initial HTML responses can
      emit Open Graph, Twitter Card, canonical, font, and JSON-LD tags without a
      Node.js SSR sidecar.
    - When [ssr = None], [render] emits the exact client-only HTML5 shell
      ([<div id="<app_id>"></div>] + [preescaped_json_script]). When
      [ssr = Some { head; body_html }], [render] injects [head] elements inside
      [<head>] (omitting the fallback [<title>] tag if [head] already includes a
      [<title>] tag), emits [body_html] (validated by [Ssr] to be a single root
      [<div data-server-rendered="true" id="<app_id>">...</div>] free of
      embedded [data-page] scripts), and always emits Camavel's own
      [Camavel_html.preescaped_json_script] immediately afterward. *)

val render : props -> string
(** Renders the HTML5 document via [Camavel_html.document], emitting a single
    mount container followed immediately by
    [<script type="application/json" data-page="<app_id>">...</script>] via
    [Camavel_html.preescaped_json_script]. *)
