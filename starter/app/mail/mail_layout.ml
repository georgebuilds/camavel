(* MIT License. Shared zero-PPX HTML5 email layout shell and safe URL joiner. *)

module Html = Camavel_html

let strip_trailing_slashes s =
  let len = String.length s in
  let i = ref len in
  while !i > 0 && s.[!i - 1] = '/' do
    decr i
  done;
  String.sub s 0 !i

let join_base_url ~base_url ~path_and_query =
  let clean_base = strip_trailing_slashes (String.trim base_url) in
  let clean_path =
    let p = String.trim path_and_query in
    if p = "" then "/" else if p.[0] = '/' then p else "/" ^ p
  in
  clean_base ^ clean_path

let render_card ~app_name ~eyebrow ~heading ~paragraphs ~cta_label ~cta_href
    ~footer_note =
  let safe_href_attr = Html.unsafe_external_href cta_href in
  Html.html
    [ Html.lang "en" ]
    [
      Html.head []
        [
          Html.meta [ Html.charset "utf-8" ];
          Html.meta
            [
              Html.name "viewport";
              Html.content "width=device-width, initial-scale=1";
            ];
          Html.title [] [ Html.text (heading ^ " - " ^ app_name) ];
        ];
      Html.body
        [
          Html.style
            "margin:0;padding:24px \
             12px;background-color:#f4f4f5;color:#18181b;font-family:-apple-system,BlinkMacSystemFont,'Segoe \
             UI',sans-serif";
        ]
        [
          Html.table
            [
              Html.role "presentation";
              Html.attr "width" "100%";
              Html.attr "cellpadding" "0";
              Html.attr "cellspacing" "0";
              Html.style "max-width:600px;margin:0 auto";
            ]
            [
              Html.tbody []
                [
                  Html.tr []
                    [
                      Html.td
                        [
                          Html.style
                            "background-color:#ffffff;border:1px solid \
                             #e4e4e7;border-radius:10px;padding:32px";
                        ]
                        ([
                           Html.p
                             [
                               Html.style
                                 "margin:0 0 \
                                  8px;font-size:12px;font-weight:700;letter-spacing:0.06em;text-transform:uppercase;color:#b34700";
                             ]
                             [ Html.text eyebrow ];
                           Html.h1
                             [
                               Html.style
                                 "margin:0 0 \
                                  16px;font-size:22px;line-height:1.3;color:#18181b";
                             ]
                             [ Html.text heading ];
                         ]
                        @ paragraphs
                        @ [
                            Html.p
                              [ Html.style "margin:24px 0" ]
                              [
                                Html.a
                                  [
                                    safe_href_attr;
                                    Html.style
                                      "display:inline-block;padding:12px \
                                       20px;background-color:#f53003;color:#ffffff;text-decoration:none;border-radius:6px;font-weight:600";
                                  ]
                                  [ Html.text cta_label ];
                              ];
                            Html.hr
                              [
                                Html.style
                                  "border:none;border-top:1px solid \
                                   #e4e4e7;margin:24px 0 16px";
                              ];
                            Html.p
                              [
                                Html.style
                                  "margin:0;font-size:13px;line-height:1.5;color:#52525b";
                              ]
                              [ Html.text footer_note ];
                            Html.p
                              [
                                Html.style
                                  "margin:8px 0 0;font-size:12px;color:#71717a";
                              ]
                              [ Html.text ("Sent by " ^ app_name) ];
                          ]);
                    ];
                ];
            ];
        ];
    ]
