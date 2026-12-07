(* MIT License. Typed Inertia v3 page object and usePage bindings. *)

type raw

type 'props t = {
  props : 'props;
  component : string;
  url : string;
  version : string option;
  raw : raw;
}

external use_page_raw : unit -> raw = "usePage"
[@@mel.module "@inertiajs/react"]

let component_raw : raw -> string =
  [%mel.raw
    {| function(p) { return (p && typeof p.component === "string") ? p.component : ""; } |}]

let url_raw : raw -> string =
  [%mel.raw
    {| function(p) { return (p && typeof p.url === "string") ? p.url : ""; } |}]

let version_raw_nullable : raw -> string Js.Nullable.t =
  [%mel.raw
    {| function(p) { return (p && typeof p.version === "string") ? p.version : null; } |}]

let version_raw (r : raw) : string option =
  Js.Nullable.toOption (version_raw_nullable r)

let props_raw : raw -> Js.Json.t =
  [%mel.raw
    {| function(p) { return (p && p.props !== undefined) ? p.props : {}; } |}]

let flash_raw_nullable : raw -> Js.Json.t Js.Nullable.t =
  [%mel.raw
    {| function(p) { return (p && p.flash !== undefined && p.flash !== null) ? p.flash : null; } |}]

let flash_raw (r : raw) : Js.Json.t option =
  Js.Nullable.toOption (flash_raw_nullable r)

let get_raw_field : raw -> string -> Js.Json.t Js.Nullable.t =
  [%mel.raw
    {| function(p, k) { return (p && p[k] !== undefined && p[k] !== null) ? p[k] : null; } |}]

let string_list_of_json_opt (json_opt : Js.Json.t option) : string list =
  match json_opt with
  | None -> []
  | Some json -> (
      match Js.Json.decodeArray json with
      | None -> []
      | Some arr ->
          Array.to_list arr
          |> List.filter_map (fun v ->
              if String.equal (Js.typeof v) "string" then Js.Json.decodeString v
              else None))

let deferred_props_raw (r : raw) : (string * string list) list =
  match Js.Nullable.toOption (get_raw_field r "deferredProps") with
  | None -> []
  | Some json -> (
      match Js.Json.decodeObject json with
      | None -> []
      | Some dict ->
          Js.Dict.keys dict |> Array.to_list
          |> List.map (fun group ->
              let ks = string_list_of_json_opt (Js.Dict.get dict group) in
              (group, ks)))

let merge_props_raw (r : raw) : string list =
  string_list_of_json_opt (Js.Nullable.toOption (get_raw_field r "mergeProps"))

let deep_merge_props_raw (r : raw) : string list =
  string_list_of_json_opt
    (Js.Nullable.toOption (get_raw_field r "deepMergeProps"))

let scroll_props_raw (r : raw) : Js.Json.t option =
  Js.Nullable.toOption (get_raw_field r "scrollProps")

let encrypt_history_raw : raw -> bool =
  [%mel.raw {| function(p) { return !!(p && p.encryptHistory === true); } |}]

let clear_history_raw : raw -> bool =
  [%mel.raw {| function(p) { return !!(p && p.clearHistory === true); } |}]

let dict_has_own : Js.Json.t Js.Dict.t -> string -> bool =
  [%mel.raw
    {| function(o, k) { return Object.prototype.hasOwnProperty.call(o, k); } |}]

let dict_own_keys : Js.Json.t Js.Dict.t -> string array =
  [%mel.raw {| function(o) { return Object.keys(o); } |}]

let is_plain_object : Js.Json.t -> bool =
  [%mel.raw
    {| function(v) { return typeof v === "object" && v !== null && !Array.isArray(v); } |}]

let is_js_null_or_undefined : Js.Json.t -> bool =
  [%mel.raw {| function(v) { return v === null || v === undefined; } |}]

let flash_string (page : _ t) (key : string) : string option =
  match flash_raw page.raw with
  | None -> None
  | Some json -> (
      if not (is_plain_object json) then None
      else
        match Js.Json.decodeObject json with
        | None -> None
        | Some dict ->
            if not (dict_has_own dict key) then None
            else
              Option.bind (Js.Dict.get dict key) (fun v ->
                  if String.equal (Js.typeof v) "string" then
                    Js.Json.decodeString v
                  else None))

let extract_messages (v : Js.Json.t) : string list =
  if String.equal (Js.typeof v) "string" then
    match Js.Json.decodeString v with Some s -> [ s ] | None -> []
  else
    match Js.Json.decodeArray v with
    | None -> []
    | Some arr ->
        Array.to_list arr
        |> List.filter_map (fun item ->
            if String.equal (Js.typeof item) "string" then
              Js.Json.decodeString item
            else None)

let errors_of_js_object (json : Js.Json.t) : Camavel_shared.Field_errors.t =
  if not (is_plain_object json) then Camavel_shared.Field_errors.empty
  else
    match Js.Json.decodeObject json with
    | None -> Camavel_shared.Field_errors.empty
    | Some dict ->
        let keys = dict_own_keys dict in
        Array.fold_left
          (fun acc key ->
            match Js.Dict.get dict key with
            | None -> acc
            | Some v -> (
                match extract_messages v with
                | [] -> acc
                | msgs -> (key, msgs) :: acc))
          [] keys
        |> List.rev

let errors_from_raw ?bag (r : raw) : Camavel_shared.Field_errors.t =
  let props = props_raw r in
  if not (is_plain_object props) then Camavel_shared.Field_errors.empty
  else
    match Js.Json.decodeObject props with
    | None -> Camavel_shared.Field_errors.empty
    | Some pdict -> (
        if not (dict_has_own pdict "errors") then
          Camavel_shared.Field_errors.empty
        else
          match Js.Dict.get pdict "errors" with
          | None -> Camavel_shared.Field_errors.empty
          | Some errs_json -> (
              if not (is_plain_object errs_json) then
                Camavel_shared.Field_errors.empty
              else
                match Js.Json.decodeObject errs_json with
                | None -> Camavel_shared.Field_errors.empty
                | Some edict -> (
                    match bag with
                    | None | Some "default" ->
                        if dict_has_own edict "default" then
                          match Js.Dict.get edict "default" with
                          | Some sub when is_plain_object sub ->
                              errors_of_js_object sub
                          | _ -> errors_of_js_object errs_json
                        else errors_of_js_object errs_json
                    | Some bag_name -> (
                        if not (dict_has_own edict bag_name) then
                          Camavel_shared.Field_errors.empty
                        else
                          match Js.Dict.get edict bag_name with
                          | Some sub when is_plain_object sub ->
                              errors_of_js_object sub
                          | _ -> Camavel_shared.Field_errors.empty))))

let errors ?bag (page : _ t) : Camavel_shared.Field_errors.t =
  errors_from_raw ?bag page.raw

let field_error ?bag (page : _ t) (field : string) : string option =
  match Camavel_shared.Field_errors.for_field (errors ?bag page) ~field with
  | hd :: _ -> Some hd
  | [] -> None

let decode_shared (page : _ t) ~key (codec : 'a Camavel_shared.Contract.t) :
    ('a option, string) result =
  let props = props_raw page.raw in
  if not (is_plain_object props) then Ok None
  else
    match Js.Json.decodeObject props with
    | None -> Ok None
    | Some dict -> (
        if not (dict_has_own dict key) then Ok None
        else
          match Js.Dict.get dict key with
          | None -> Ok None
          | Some v when is_js_null_or_undefined v -> Ok None
          | Some v -> Result.map Option.some (Contract_melange.decode codec v))

let use_page (contract : 'props Camavel_shared.Contract.t) :
    ('props t, string) result =
  let raw = use_page_raw () in
  match Contract_melange.decode contract (props_raw raw) with
  | Error msg -> Error msg
  | Ok props ->
      Ok
        {
          props;
          component = component_raw raw;
          url = url_raw raw;
          version = version_raw raw;
          raw;
        }

let use_page_exn (contract : 'props Camavel_shared.Contract.t) : 'props t =
  match use_page contract with
  | Ok page -> page
  | Error msg -> failwith ("Camavel_inertia_melange.use_page_exn: " ^ msg)
