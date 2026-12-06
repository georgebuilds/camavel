(* MIT License. Pure zero-PPX Camavel_html views for /html/posts HTMX companion. *)

module H = Camavel_html
module Hx = Camavel_html.Hx
module Fe = Camavel_http.Field_errors
module Web_paths = Starter_shared.Web_paths

type index_vm = {
  posts : Starter_shared.Posts_contract.post_dto list;
  principal : Camavel_http.Session.Principal.t;
  csrf_token : Camavel_http.Csrf.token;
  title_value : string;
  slug_value : string;
  subtitle_value : string;
  body_value : string;
  publish_now : bool;
  errors : Fe.t;
  flash_success : string option;
  flash_error : string option;
}

type attachments_vm = {
  post_id : Starter_shared.Ids.Post_id.t;
  attachments : Starter_shared.Posts_contract.attachment_dto list;
  csrf_token : Camavel_http.Csrf.token;
  errors : Fe.t;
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
  subtitle_state : H.Forms.patch_text_state;
  errors : Fe.t;
  flash_success : string option;
  conflict_message : string option;
}

let htmx_swap_helper_script =
  H.script []
    [
      H.raw_trusted
        "document.addEventListener('htmx:beforeSwap',function(e){var \
         s=e.detail.xhr.status;if(s===422||s===409){e.detail.shouldSwap=true;e.detail.isError=false;}});";
    ]

let shell ~title ~principal_email ~active_nav ~flash_success ~flash_error body =
  H.Layout.document_shell
    {
      lang = "en";
      title;
      stylesheets = [ "/assets/app.css" ];
      scripts_defer = [ "/assets/htmx.min.js" ];
      brand_title = "Camavel Publishing";
      brand_href = H.href_route Web_paths.posts_index ();
      badge = Some "HTMX Companion";
      principal_email;
      nav_links =
        [
          {
            label = "Inertia SPA";
            href_attr = H.href_route Web_paths.posts_index ();
            active = active_nav = `Inertia;
          };
          {
            label = "HTML + HTMX";
            href_attr = H.href_route Web_paths.html_posts_index ();
            active = active_nav = `Html;
          };
        ];
      flash_success;
      flash_error;
    }
    (body @ [ htmx_swap_helper_script ])

let index_workspace_node (vm : index_vm) =
  let errs_assoc = Fe.to_assoc vm.errors in
  let panel_state = if errs_assoc = [] then "clean" else "invalid" in
  H.section
    [ H.id "posts-workspace"; H.data "state" panel_state ]
    [
      H.of_option
        (fun msg ->
          H.div
            [
              H.role "status";
              H.class_ "cm-flash cm-flash-success";
              H.data "testid" "htmx-flash-success";
            ]
            [ H.txt msg ])
        vm.flash_success;
      H.div
        [ H.class_ "cm-card"; H.id "post-create-panel" ]
        [
          H.h2 [] [ H.txt "New Post (Server HTML + HTMX)" ];
          H.Forms.error_summary errs_assoc;
          H.form_route ~csrf:vm.csrf_token
            ~attrs:
              [
                Hx.post Web_paths.html_posts_store ();
                Hx.target "#posts-workspace";
                Hx.swap `Outer_html;
                Hx.csrf_header vm.csrf_token;
                H.novalidate true;
                H.data "testid" "htmx-create-form";
              ]
            Web_paths.html_posts_store ()
            [
              H.Forms.text_input ~id:"create-title" ~name:"title" ~label:"Title"
                ~value:vm.title_value ~required:true
                ~messages:(Fe.for_field "title" vm.errors)
                ();
              H.Forms.text_input ~id:"create-slug" ~name:"slug" ~label:"Slug"
                ~value:vm.slug_value ~placeholder:"hello-htmx" ~required:true
                ~messages:(Fe.for_field "slug" vm.errors)
                ();
              H.Forms.text_input ~id:"create-subtitle" ~name:"subtitle"
                ~label:"Subtitle (optional)" ~value:vm.subtitle_value
                ~messages:(Fe.for_field "subtitle" vm.errors)
                ();
              H.Forms.textarea_input ~id:"create-body" ~name:"body"
                ~label:"Body" ~value:vm.body_value ~rows:4 ~required:true
                ~messages:(Fe.for_field "body" vm.errors)
                ();
              H.label
                [ H.class_ "cm-checkbox-row" ]
                [
                  H.input
                    [
                      H.type_ "checkbox";
                      H.name "publish_now";
                      H.value "true";
                      H.checked vm.publish_now;
                    ];
                  H.span [] [ H.txt "Publish immediately" ];
                ];
              H.button
                [
                  H.type_ "submit";
                  H.class_ "cm-btn cm-btn-primary";
                  H.data "testid" "htmx-create-submit";
                ]
                [ H.txt "Create post" ];
            ];
        ];
      H.div
        [ H.class_ "cm-card" ]
        [
          H.h2 [] [ H.txt "Posts" ];
          (match vm.posts with
          | [] ->
              H.p
                [ H.data "testid" "htmx-empty-posts" ]
                [ H.txt "No posts yet." ]
          | posts ->
              H.ul
                [ H.class_ "cm-post-list"; H.data "testid" "htmx-posts-list" ]
                (List.map
                   (fun (p : Starter_shared.Posts_contract.post_dto) ->
                     H.li
                       [
                         H.class_ "cm-post-item";
                         H.data "post-id"
                           (Starter_shared.Ids.Post_id.to_string p.id);
                       ]
                       [
                         H.div []
                           [
                             H.div []
                               [
                                 H.strong [] [ H.txt p.title ];
                                 H.of_option
                                   (fun sub ->
                                     H.span [] [ H.txt (" (" ^ sub ^ ")") ])
                                   p.subtitle;
                               ];
                             H.div
                               [ H.class_ "cm-post-meta" ]
                               [
                                 H.txt p.slug;
                                 H.txt " | v";
                                 H.int32
                                   (Starter_shared.Ids.Int32_count.to_int32
                                      p.version);
                               ];
                           ];
                         H.a_route
                           ~attrs:
                             [
                               H.class_ "cm-btn cm-btn-secondary";
                               H.data "testid" "htmx-edit-link";
                             ]
                           Web_paths.html_posts_edit p.id
                           [ H.txt "Edit" ];
                       ])
                   posts));
        ];
    ]

let render_index_partial (vm : index_vm) = H.to_string (index_workspace_node vm)

let render_index_page (vm : index_vm) =
  shell ~title:"Posts (HTML + HTMX)" ~principal_email:(Some vm.principal.email)
    ~active_nav:`Html ~flash_success:None ~flash_error:vm.flash_error
    [
      H.div
        [ H.class_ "cm-header-row" ]
        [ H.h1 [] [ H.txt "Posts (HTML + HTMX)" ] ];
      index_workspace_node vm;
    ]

let edit_panel_node (vm : edit_vm) =
  let errs_assoc = Fe.to_assoc vm.errors in
  let panel_state =
    if Option.is_some vm.conflict_message then "conflict"
    else if errs_assoc <> [] then "invalid"
    else "clean"
  in
  let version_str =
    Int32.to_string (Starter_shared.Ids.Int32_count.to_int32 vm.post.version)
  in
  H.section
    [
      H.id "post-edit-panel";
      H.class_ "cm-card";
      H.data "state" panel_state;
      H.data "version" version_str;
    ]
    [
      H.of_option
        (fun msg ->
          H.div
            [
              H.role "status";
              H.class_ "cm-flash cm-flash-success";
              H.data "testid" "htmx-flash-success";
            ]
            [ H.txt msg ])
        vm.flash_success;
      H.of_option
        (fun msg ->
          H.div
            [
              H.role "alert";
              H.class_ "cm-error-summary";
              H.data "testid" "htmx-conflict-alert";
            ]
            [
              H.p [ H.class_ "cm-error-heading" ] [ H.txt msg ];
              H.a_route
                ~attrs:
                  [
                    H.class_ "cm-btn cm-btn-secondary";
                    H.data "testid" "htmx-reload-link";
                  ]
                Web_paths.html_posts_edit vm.post.id
                [ H.txt "Reload latest version" ];
            ])
        vm.conflict_message;
      H.Forms.error_summary errs_assoc;
      H.p
        [ H.class_ "cm-post-meta"; H.data "testid" "htmx-post-version" ]
        [ H.txt ("Version: " ^ version_str) ];
      H.p
        [ H.class_ "cm-post-meta"; H.data "testid" "htmx-current-subtitle" ]
        [
          H.txt
            ("Current subtitle: "
            ^ Option.value ~default:"<null>" vm.post.subtitle);
        ];
      H.form_route ~csrf:vm.csrf_token
        ~attrs:
          [
            Hx.patch Web_paths.html_posts_update vm.post.id;
            Hx.target "#post-edit-panel";
            Hx.swap `Outer_html;
            Hx.csrf_header vm.csrf_token;
            H.novalidate true;
            H.data "testid" "htmx-edit-form";
          ]
        Web_paths.html_posts_update vm.post.id
        [
          H.input [ H.type_ "hidden"; H.name "version"; H.value version_str ];
          H.Forms.text_input ~id:"title" ~name:"title" ~label:"Post title"
            ~value:vm.title_value ~required:true
            ~messages:(Fe.for_field "title" vm.errors)
            ();
          H.Forms.text_input ~id:"slug" ~name:"slug" ~label:"Slug"
            ~value:vm.slug_value ~required:true
            ~messages:(Fe.for_field "slug" vm.errors)
            ();
          H.Forms.patch_text_fieldset ~field_id:"subtitle" ~name:"subtitle"
            ~legend:"Subtitle (3-state Patch)" ~state:vm.subtitle_state
            ~placeholder:"Optional subtitle when Replace value is selected"
            ~messages:(Fe.for_field "subtitle" vm.errors)
            ();
          H.Forms.textarea_input ~id:"body" ~name:"body" ~label:"Body"
            ~value:vm.body_value ~rows:6 ~required:true
            ~messages:(Fe.for_field "body" vm.errors)
            ();
          H.div
            [ H.class_ "cm-actions" ]
            [
              H.button
                [
                  H.type_ "submit";
                  H.class_ "cm-btn cm-btn-primary";
                  H.data "testid" "htmx-save-submit";
                ]
                [ H.txt "Save changes" ];
              H.a_route
                ~attrs:[ H.class_ "cm-btn cm-btn-secondary" ]
                Web_paths.html_posts_index ()
                [ H.txt "Back to HTML posts" ];
            ];
        ];
    ]

let visibility_label = function
  | Starter_shared.Posts_contract.Private -> "private"
  | Starter_shared.Posts_contract.Team -> "team"

let attachments_panel_node (vm : attachments_vm) =
  let errs_assoc = Fe.to_assoc vm.errors in
  let panel_state = if errs_assoc = [] then "clean" else "invalid" in
  H.section
    [
      H.id "post-attachments-panel";
      H.class_ "cm-card";
      H.data "state" panel_state;
      H.data "testid" "htmx-attachments-panel";
    ]
    [
      H.h2 [] [ H.txt "Attachments" ];
      H.of_option
        (fun msg ->
          H.div
            [
              H.role "status";
              H.class_ "cm-flash cm-flash-success";
              H.data "testid" "htmx-attachments-flash";
            ]
            [ H.txt msg ])
        vm.flash_success;
      H.Forms.error_summary errs_assoc;
      H.form_route ~csrf:vm.csrf_token
        ~attrs:
          [
            H.attr "enctype" "multipart/form-data";
            H.attr "hx-encoding" "multipart/form-data";
            Hx.post Web_paths.html_post_attachments_store vm.post_id;
            Hx.target "#post-attachments-panel";
            Hx.swap `Outer_html;
            Hx.csrf_header vm.csrf_token;
            H.novalidate true;
            H.data "testid" "htmx-attachment-upload-form";
          ]
        Web_paths.html_post_attachments_store vm.post_id
        [
          H.div
            [ H.class_ "cm-field" ]
            [
              H.label
                [ H.for_ "attachment-file"; H.class_ "cm-label" ]
                [ H.txt "File (PDF, PNG, JPEG, WebP, or UTF-8 text)" ];
              H.input
                [
                  H.id "attachment-file";
                  H.type_ "file";
                  H.name "file";
                  H.class_ "cm-input";
                  H.data "testid" "htmx-attachment-file";
                ];
              H.Forms.field_error ~field_id:"attachment-file"
                (Fe.for_field "file" vm.errors);
            ];
          H.div
            [ H.class_ "cm-field" ]
            [
              H.label
                [ H.for_ "attachment-visibility"; H.class_ "cm-label" ]
                [ H.txt "Visibility" ];
              H.select
                [
                  H.id "attachment-visibility";
                  H.name "visibility";
                  H.class_ "cm-input";
                  H.data "testid" "htmx-attachment-visibility";
                ]
                [
                  H.option_ [ H.value "team" ] [ H.txt "Team" ];
                  H.option_ [ H.value "private" ] [ H.txt "Private" ];
                ];
              H.Forms.field_error ~field_id:"attachment-visibility"
                (Fe.for_field "visibility" vm.errors);
            ];
          H.button
            [
              H.type_ "submit";
              H.class_ "cm-btn cm-btn-primary";
              H.data "testid" "htmx-attachment-submit";
            ]
            [ H.txt "Upload attachment" ];
        ];
      (match vm.attachments with
      | [] ->
          H.p
            [
              H.class_ "cm-post-meta"; H.data "testid" "htmx-attachments-empty";
            ]
            [ H.txt "No attachments yet." ]
      | items ->
          H.ul
            [ H.class_ "cm-post-list"; H.data "testid" "htmx-attachments-list" ]
            (List.map
               (fun (att : Starter_shared.Posts_contract.attachment_dto) ->
                 let att_id_s =
                   Starter_shared.Ids.Attachment_id.to_string att.id
                 in
                 H.li
                   [ H.class_ "cm-post-item"; H.data "attachment-id" att_id_s ]
                   [
                     H.div []
                       [
                         H.strong [] [ H.txt att.original_filename ];
                         H.div
                           [ H.class_ "cm-post-meta" ]
                           [
                             H.txt att.mime_type;
                             H.txt " | ";
                             H.int64 att.byte_size;
                             H.txt " bytes | ";
                             H.txt (visibility_label att.visibility);
                           ];
                       ];
                     H.div
                       [ H.class_ "cm-actions" ]
                       [
                         H.a_route
                           ~attrs:
                             [
                               H.class_ "cm-btn cm-btn-secondary";
                               H.data "testid" "htmx-attachment-download";
                             ]
                           Web_paths.post_attachments_download
                           (att.post_id, att.id)
                           [ H.txt "Download" ];
                         H.button
                           [
                             H.type_ "button";
                             H.class_ "cm-btn cm-btn-secondary";
                             Hx.delete Web_paths.html_post_attachments_delete
                               (att.post_id, att.id);
                             Hx.target "#post-attachments-panel";
                             Hx.swap `Outer_html;
                             Hx.csrf_header vm.csrf_token;
                             H.data "testid" "htmx-attachment-delete";
                           ]
                           [ H.txt "Delete" ];
                       ];
                   ])
               items));
    ]

let render_attachments_partial vm = H.to_string (attachments_panel_node vm)
let render_edit_partial vm = H.to_string (edit_panel_node vm)

let render_edit_page vm =
  let att_vm : attachments_vm =
    {
      post_id = vm.post.id;
      attachments = vm.attachments;
      csrf_token = vm.csrf_token;
      errors = Fe.empty;
      flash_success = None;
    }
  in
  shell ~title:("Edit: " ^ vm.post.title)
    ~principal_email:(Some vm.principal.email) ~active_nav:`Html
    ~flash_success:None ~flash_error:None
    [
      H.div [ H.class_ "cm-header-row" ] [ H.h1 [] [ H.txt "Edit Post" ] ];
      edit_panel_node vm;
      attachments_panel_node att_vm;
    ]

let render_login_page () =
  shell ~title:"Sign in" ~principal_email:None ~active_nav:`Html
    ~flash_success:None ~flash_error:None
    [
      H.section
        [ H.class_ "cm-card" ]
        [
          H.h1 [] [ H.txt "Sign in" ];
          H.p []
            [
              H.txt
                "Authentication is required to access Camavel Publishing \
                 routes.";
            ];
        ];
    ]
