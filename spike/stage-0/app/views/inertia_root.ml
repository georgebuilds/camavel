module H = Framework.Html

let render (props : Framework.Inertia.Root_props.t) : string =
  let asset_tags =
    match props.dev_vite_origin with
    | Some origin ->
        [
          H.script [ H.type_ "module"; H.src (origin ^ "/@vite/client") ] [];
          H.script [ H.type_ "module"; H.src (origin ^ "/" ^ props.entry_js) ] [];
        ]
    | None ->
        let css_links =
          List.map
            (fun href_path -> H.link [ H.rel "stylesheet"; H.attr "href" href_path ])
            props.entry_css
        in
        css_links
        @ [ H.script [ H.type_ "module"; H.defer true; H.src props.entry_js ] [] ]
  in
  H.document
    (H.html [ H.lang "en" ]
       [
         H.head []
           ([
              H.meta [ H.charset "utf-8" ];
              H.meta [ H.name "viewport"; H.content "width=device-width, initial-scale=1" ];
              H.title [] [ H.text props.title ];
            ]
           @ asset_tags);
         H.body [ H.class_ "min-h-screen bg-stone-50 text-stone-900 antialiased" ]
           [
             H.div [ H.id props.app_id ] [];
             H.preescaped_json_script
               ~id:"page"
               ~attrs:[ H.data "page" props.app_id ]
               ~escaped_json:props.escaped_page_json
               ();
           ];
       ])
