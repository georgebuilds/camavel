module H = Framework.Html
module Hx = Framework.Html.Hx
module Field_errors = Domain.Validation.Field_errors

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
  errors : Field_errors.t;
  flash_message : string option;
}

let layout ~page_title ~principal_email children =
  H.html [ H.lang "en" ]
    [
      H.head []
        [
          H.meta [ H.charset "utf-8" ];
          H.meta [ H.name "viewport"; H.content "width=device-width, initial-scale=1" ];
          H.title [] [ H.text page_title ];
          H.link [ H.rel "stylesheet"; H.attr "href" "/assets/app.css" ];
          H.script [ H.src "/assets/htmx.min.js"; H.defer true ] [];
        ];
      H.body [ H.class_ "min-h-screen bg-stone-50 text-stone-900" ]
        [
          H.header
            [ H.class_ "border-b border-stone-200 bg-white px-6 py-4 flex justify-between" ]
            [
              H.a
                [
                  H.href Shared.Web_paths.posts_index ();
                  H.class_ "font-semibold text-stone-900";
                ]
                [ H.text "Publishing Workspace" ];
              H.span [ H.class_ "text-sm text-stone-600" ] [ H.text principal_email ];
            ];
          H.main [ H.class_ "mx-auto max-w-2xl px-6 py-8" ] children;
        ];
    ]

let field_error ~field_id messages =
  match messages with
  | [] -> H.empty
  | msgs ->
      H.ul
        [
          H.id (field_id ^ "-errors");
          H.role "alert";
          H.class_ "mt-1.5 space-y-1 text-sm text-red-700";
        ]
        (List.map (fun msg -> H.li [] [ H.text msg ]) msgs)

let text_input ~id ~name ~label ~value ~messages ?(required = false) () =
  let has_err = messages <> [] in
  H.div [ H.class_ "space-y-1.5" ]
    [
      H.label [ H.for_ id; H.class_ "block text-sm font-medium text-stone-800" ]
        [ H.text label ];
      H.input
        [
          H.id id;
          H.name name;
          H.type_ "text";
          H.value value;
          H.required required;
          H.aria "invalid" (if has_err then "true" else "false");
          H.attr_if has_err (H.aria "describedby" (id ^ "-errors"));
          H.classes
            [
              "w-full rounded-md border px-3 py-2 text-sm";
              (if has_err then "border-red-500" else "border-stone-300");
            ];
        ];
      field_error ~field_id:id messages;
    ]

let subtitle_patch ~subtitle_input ~messages =
  let mode, current =
    match subtitle_input with
    | Keep opt -> ("keep", Option.value opt ~default:"")
    | Clear -> ("clear", "")
    | Set v -> ("set", v)
  in
  let radio_opt value_str label_str =
    H.label [ H.class_ "inline-flex items-center gap-1.5" ]
      [
        H.input
          [
            H.type_ "radio";
            H.name "subtitle_mode";
            H.value value_str;
            H.checked (mode = value_str);
          ];
        H.span [] [ H.text label_str ];
      ]
  in
  H.fieldset [ H.class_ "rounded-lg border border-stone-200 p-4 space-y-3" ]
    [
      H.legend [ H.class_ "px-1 text-sm font-medium text-stone-800" ]
        [ H.text "Subtitle (3-state Patch)" ];
      H.div [ H.class_ "flex gap-4 text-sm" ]
        [
          radio_opt "keep" "Keep existing";
          radio_opt "set" "Replace value";
          radio_opt "clear" "Clear to null";
        ];
      H.input
        [
          H.id "subtitle";
          H.name "subtitle";
          H.type_ "text";
          H.value current;
          H.placeholder "Optional subtitle when Replace is active";
          H.class_ "w-full rounded-md border border-stone-300 px-3 py-2 text-sm";
        ];
      field_error ~field_id:"subtitle" messages;
    ]

let form_panel (vm : vm) =
  let all_errors = Field_errors.all vm.errors in
  let panel_state = if all_errors = [] then "clean" else "invalid" in
  let version_str =
    Int32.to_string (Shared.Ids.Int32_count.to_int32 vm.post.version)
  in
  H.section
    [
      H.id "post-edit-panel";
      H.data "state" panel_state;
      H.class_ "rounded-xl border border-stone-200 bg-white p-6 shadow-sm";
    ]
    [
      H.of_option
        (fun msg ->
          H.div
            [
              H.role "status";
              H.class_ "mb-4 rounded-md bg-emerald-50 p-3 text-sm text-emerald-800";
            ]
            [ H.text msg ])
        vm.flash_message;
      H.when_ (all_errors <> []) (fun () ->
          H.div
            [
              H.role "alert";
              H.class_ "mb-4 rounded-md bg-red-50 p-3 text-sm text-red-800";
            ]
            [
              H.p [ H.class_ "font-semibold" ]
                [ H.text "Please fix the highlighted fields:" ];
              H.ul [ H.class_ "mt-1 list-disc pl-5" ]
                (List.concat_map
                   (fun (field, msgs) ->
                     List.map (fun m -> H.li [] [ H.text (field ^ ": " ^ m) ]) msgs)
                   all_errors);
            ]);
      H.form
        [
          H.method_ `Post;
          H.form_action Shared.Web_paths.posts_update vm.post.id;
          Hx.patch Shared.Web_paths.posts_update vm.post.id;
          Hx.target "#post-edit-panel";
          Hx.swap `Outer_html;
          Hx.csrf_header ~header_name:Framework.Csrf.header_name vm.csrf_token;
          H.class_ "space-y-5";
          H.novalidate true;
        ]
        [
          H.csrf_input ~field_name:Framework.Csrf.form_field_name vm.csrf_token;
          H.input [ H.type_ "hidden"; H.name "version"; H.value version_str ];
          text_input ~id:"title" ~name:"title" ~label:"Post title"
            ~value:vm.title_value ~required:true
            ~messages:(Field_errors.for_field "title" vm.errors)
            ();
          subtitle_patch ~subtitle_input:vm.subtitle_input
            ~messages:(Field_errors.for_field "subtitle" vm.errors);
          H.div [ H.class_ "space-y-1.5" ]
            [
              H.label [ H.for_ "body"; H.class_ "block text-sm font-medium text-stone-800" ]
                [ H.text "Body" ];
              H.textarea
                [
                  H.id "body";
                  H.name "body";
                  H.rows 6;
                  H.class_ "w-full rounded-md border border-stone-300 px-3 py-2 text-sm";
                ]
                [ H.text vm.body_value ];
              field_error ~field_id:"body" (Field_errors.for_field "body" vm.errors);
            ];
          H.div [ H.class_ "flex items-center justify-between pt-2" ]
            [
              H.a
                [
                  H.href Shared.Web_paths.posts_index ();
                  H.class_ "text-sm text-stone-600 hover:underline";
                ]
                [ H.text "Cancel" ];
              H.button
                [
                  H.type_ "submit";
                  H.class_
                    "rounded-md bg-orange-700 px-4 py-2 text-sm font-semibold text-white";
                ]
                [ H.text "Save changes" ];
            ];
        ];
    ]

let render_form_partial (vm : vm) : string = H.to_string (form_panel vm)

let render_page (vm : vm) : string =
  H.document
    (layout ~page_title:("Edit: " ^ vm.post.title)
       ~principal_email:vm.principal.email
       [
         H.h1 [ H.class_ "mb-6 text-2xl font-semibold" ] [ H.text "Edit Post" ];
         form_panel vm;
       ])
