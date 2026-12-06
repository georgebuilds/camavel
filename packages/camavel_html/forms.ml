(* MIT License. Accessible form inputs, validation error partials, and 3-state Patch fieldsets. *)

type patch_text_state = Keep of string option | Clear | Set of string

let parse_patch_mode ~mode_raw ~value_raw =
  let normalized =
    Option.map (fun s -> String.lowercase_ascii (String.trim s)) mode_raw
  in
  match normalized with
  | Some "clear" -> Camavel_shared.Patch.Clear
  | Some "set" -> Camavel_shared.Patch.Set (Option.value value_raw ~default:"")
  | Some "keep" | None | Some _ -> Camavel_shared.Patch.Keep

let field_error ~field_id messages =
  match messages with
  | [] -> Html.empty
  | msgs ->
      Html.ul
        [
          Html.id (field_id ^ "-errors");
          Html.role "alert";
          Html.class_ "cm-field-errors";
          Html.data "testid" ("error-" ^ field_id);
        ]
        (List.map (fun msg -> Html.li [] [ Html.txt msg ]) msgs)

let error_summary ?(heading = "Please fix the highlighted fields:") errs =
  let non_empty = List.filter (fun (_, msgs) -> msgs <> []) errs in
  match non_empty with
  | [] -> Html.empty
  | items ->
      Html.div
        [
          Html.role "alert";
          Html.class_ "cm-error-summary";
          Html.data "testid" "error-summary";
        ]
        [
          Html.p [ Html.class_ "cm-error-heading" ] [ Html.txt heading ];
          Html.ul
            [ Html.class_ "cm-error-list" ]
            (List.concat_map
               (fun (field, msgs) ->
                 List.map
                   (fun m -> Html.li [] [ Html.txt (field ^ ": " ^ m) ])
                   msgs)
               items);
        ]

let text_input ~id ~name ~label ~value ?placeholder ?(required = false)
    ~messages () =
  let has_err = messages <> [] in
  Html.div
    [ Html.class_ "cm-field" ]
    [
      Html.label [ Html.for_ id; Html.class_ "cm-label" ] [ Html.txt label ];
      Html.input
        [
          Html.id id;
          Html.name name;
          Html.type_ "text";
          Html.value value;
          Html.opt_attr "placeholder" placeholder;
          Html.required required;
          Html.aria "invalid" (if has_err then "true" else "false");
          Html.attr_if has_err (Html.aria "describedby" (id ^ "-errors"));
          Html.classes [ "cm-input"; (if has_err then "is-invalid" else "") ];
        ];
      field_error ~field_id:id messages;
    ]

let textarea_input ~id ~name ~label ~value ?(rows = 6) ?(required = false)
    ~messages () =
  let has_err = messages <> [] in
  Html.div
    [ Html.class_ "cm-field" ]
    [
      Html.label [ Html.for_ id; Html.class_ "cm-label" ] [ Html.txt label ];
      Html.textarea
        [
          Html.id id;
          Html.name name;
          Html.rows rows;
          Html.required required;
          Html.aria "invalid" (if has_err then "true" else "false");
          Html.attr_if has_err (Html.aria "describedby" (id ^ "-errors"));
          Html.classes [ "cm-textarea"; (if has_err then "is-invalid" else "") ];
        ]
        [ Html.txt value ];
      field_error ~field_id:id messages;
    ]

let patch_text_fieldset ~field_id ~name ~legend ~state ?placeholder ~messages ()
    =
  let has_err = messages <> [] in
  let mode, current =
    match state with
    | Keep opt -> ("keep", Option.value opt ~default:"")
    | Clear -> ("clear", "")
    | Set v -> ("set", v)
  in
  let mode_name = name ^ "_mode" in
  let radio_opt value_str label_str =
    Html.label
      [ Html.class_ "cm-radio-label" ]
      [
        Html.input
          [
            Html.type_ "radio";
            Html.name mode_name;
            Html.value value_str;
            Html.checked (String.equal mode value_str);
            Html.data "testid" (field_id ^ "-mode-" ^ value_str);
          ];
        Html.span [] [ Html.txt label_str ];
      ]
  in
  Html.fieldset
    [ Html.class_ "cm-patch-fieldset"; Html.data "patch-mode" mode ]
    [
      Html.legend [ Html.class_ "cm-legend" ] [ Html.txt legend ];
      Html.div
        [ Html.class_ "cm-radio-row" ]
        [
          radio_opt "keep" "Keep existing";
          radio_opt "set" "Replace value";
          radio_opt "clear" "Clear to null";
        ];
      Html.input
        [
          Html.id field_id;
          Html.name name;
          Html.type_ "text";
          Html.value current;
          Html.opt_attr "placeholder" placeholder;
          Html.aria "invalid" (if has_err then "true" else "false");
          Html.attr_if has_err (Html.aria "describedby" (field_id ^ "-errors"));
          Html.classes [ "cm-input"; (if has_err then "is-invalid" else "") ];
        ];
      field_error ~field_id messages;
    ]
