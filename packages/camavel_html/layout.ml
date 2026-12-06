(* MIT License. Reusable HTML5 document shell layouts for Camavel_html. *)

type nav_link = { label : string; href_attr : Html.attr; active : bool }

type shell_props = {
  lang : string;
  title : string;
  stylesheets : string list;
  scripts_defer : string list;
  brand_title : string;
  brand_href : Html.attr;
  badge : string option;
  principal_email : string option;
  nav_links : nav_link list;
  flash_success : string option;
  flash_error : string option;
}

let document_shell (props : shell_props) (children : Html.node list) : string =
  let css_nodes =
    List.map
      (fun href_val ->
        Html.link [ Html.rel "stylesheet"; Html.attr "href" href_val ])
      props.stylesheets
  in
  let script_nodes =
    List.map
      (fun src_val -> Html.script [ Html.src src_val; Html.defer true ] [])
      props.scripts_defer
  in
  let nav_nodes =
    List.map
      (fun (item : nav_link) ->
        Html.a
          [
            item.href_attr;
            Html.classes
              [ "cm-nav-link"; (if item.active then "is-active" else "") ];
            Html.attr_if item.active (Html.aria "current" "page");
          ]
          [ Html.txt item.label ])
      props.nav_links
  in
  Html.document
    (Html.html
       [ Html.lang props.lang ]
       [
         Html.head []
           ([
              Html.meta [ Html.charset "utf-8" ];
              Html.meta
                [
                  Html.name "viewport";
                  Html.content "width=device-width, initial-scale=1";
                ];
              Html.title [] [ Html.txt props.title ];
            ]
           @ css_nodes @ script_nodes);
         Html.body
           [ Html.class_ "cm-body" ]
           [
             Html.header
               [ Html.class_ "cm-topbar" ]
               [
                 Html.div
                   [ Html.class_ "cm-topbar-inner" ]
                   [
                     Html.div
                       [ Html.class_ "cm-brand-group" ]
                       [
                         Html.a
                           [ props.brand_href; Html.class_ "cm-brand" ]
                           [ Html.txt props.brand_title ];
                         Html.of_option
                           (fun b ->
                             Html.span [ Html.class_ "cm-badge" ] [ Html.txt b ])
                           props.badge;
                       ];
                     Html.when_ (nav_nodes <> []) (fun () ->
                         Html.nav
                           [ Html.class_ "cm-nav"; Html.aria "label" "Primary" ]
                           nav_nodes);
                     Html.of_option
                       (fun email ->
                         Html.span
                           [
                             Html.class_ "cm-principal";
                             Html.data "testid" "principal-email";
                           ]
                           [ Html.txt email ])
                       props.principal_email;
                   ];
               ];
             Html.main
               [ Html.class_ "cm-shell" ]
               ([
                  Html.of_option
                    (fun msg ->
                      Html.div
                        [
                          Html.role "status";
                          Html.class_ "cm-flash cm-flash-success";
                          Html.data "testid" "flash-success";
                        ]
                        [ Html.txt msg ])
                    props.flash_success;
                  Html.of_option
                    (fun msg ->
                      Html.div
                        [
                          Html.role "alert";
                          Html.class_ "cm-flash cm-flash-error";
                          Html.data "testid" "flash-error";
                        ]
                        [ Html.txt msg ])
                    props.flash_error;
                ]
               @ children);
           ];
       ])
