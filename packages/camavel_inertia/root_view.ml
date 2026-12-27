(* MIT License. Inertia v3 HTML5 root shell view rendered via Camavel_html. *)

module H = Camavel_html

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

let react_refresh_script origin =
  let safe_url =
    Yojson.Safe.to_string (`String (origin ^ "/@react-refresh"))
    |> H.escape_json_for_script
  in
  let body =
    Printf.sprintf
      "\n\
       import * as RefreshRuntime from %s;\n\
       (RefreshRuntime.default ?? RefreshRuntime).injectIntoGlobalHook(window);\n\
       window.$RefreshReg$ = () => {};\n\
       window.$RefreshSig$ = () => (type) => type;\n\
       window.__vite_plugin_react_preamble_installed__ = true;\n"
      safe_url
  in
  H.script [ H.type_ "module" ] [ H.raw_trusted body ]

let head_has_title head_tags =
  List.exists
    (fun tag ->
      let lower = String.lowercase_ascii tag in
      let len = String.length lower in
      let rec scan i =
        if i + 6 > len then false
        else if String.sub lower i 6 = "<title" then
          if i + 6 = len then true
          else
            match lower.[i + 6] with
            | '>' | ' ' | '\t' | '\n' | '\r' | '/' -> true
            | _ -> scan (i + 1)
        else scan (i + 1)
      in
      scan 0)
    head_tags

let render (props : props) : string =
  let asset_tags =
    match props.dev_vite_origin with
    | Some origin ->
        let preamble =
          if props.react_refresh then [ react_refresh_script origin ] else []
        in
        preamble
        @ [
            H.script [ H.type_ "module"; H.src (origin ^ "/@vite/client") ] [];
            H.script
              [ H.type_ "module"; H.src (origin ^ "/" ^ props.entry_js) ]
              [];
          ]
    | None ->
        let css_links =
          List.map
            (fun href_path ->
              H.link [ H.rel "stylesheet"; H.attr "href" href_path ])
            props.entry_css
        in
        css_links
        @ [
            H.script [ H.type_ "module"; H.defer true; H.src props.entry_js ] [];
          ]
  in
  let title_nodes, ssr_head_nodes, mount_node =
    match props.ssr with
    | None ->
        ( [ H.title [] [ H.txt props.title ] ],
          [],
          H.div [ H.id props.app_id ] [] )
    | Some { head; body_html } ->
        let title_nodes =
          if head_has_title head then []
          else [ H.title [] [ H.txt props.title ] ]
        in
        let ssr_head_nodes = List.map H.raw_trusted head in
        (title_nodes, ssr_head_nodes, H.raw_trusted body_html)
  in
  H.document
    (H.html
       [ H.lang props.lang ]
       [
         H.head []
           ([
              H.meta [ H.charset "utf-8" ];
              H.meta
                [
                  H.name "viewport";
                  H.content "width=device-width, initial-scale=1";
                ];
            ]
           @ title_nodes @ props.head @ ssr_head_nodes @ asset_tags);
         H.body
           [ H.class_ props.body_class ]
           [
             mount_node;
             H.preescaped_json_script
               ~attrs:[ H.data "page" props.app_id ]
               ~escaped_json:props.escaped_page_json ();
           ];
       ])
