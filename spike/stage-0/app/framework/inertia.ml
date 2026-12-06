module Root_props = struct
  type t = {
    app_id : string;
    escaped_page_json : string;
    title : string;
    entry_js : string;
    entry_css : string list;
    dev_vite_origin : string option;
  }
end

module Page = struct
  type 'props spec = {
    component : string;
    props : 'props Shared.Contract.t;
  }
end

module Config = struct
  type t = {
    app_id : string;
    asset_version : unit -> string;
    entry_js : string;
    entry_css : string list;
    dev_vite_origin : string option;
    render_root : Root_props.t -> string;
  }
end

let escape_raw_json_for_script (s : string) : string =
  let len = String.length s in
  let buf = Buffer.create (len + 16) in
  let rec loop i =
    if i >= len then
      ()
    else
      let c = s.[i] in
      if c = '<' then (
        Buffer.add_string buf "\\u003c";
        loop (i + 1))
      else if c = '>' then (
        Buffer.add_string buf "\\u003e";
        loop (i + 1))
      else if c = '&' then (
        Buffer.add_string buf "\\u0026";
        loop (i + 1))
      else if
        c = '\xe2' && i + 2 < len && s.[i + 1] = '\x80'
        && (s.[i + 2] = '\xa8' || s.[i + 2] = '\xa9')
      then (
        Buffer.add_string buf
          (if s.[i + 2] = '\xa8' then "\\u2028" else "\\u2029");
        loop (i + 3))
      else (
        Buffer.add_char buf c;
        loop (i + 1))
  in
  loop 0;
  Buffer.contents buf

let escape_json_for_script j =
  escape_raw_json_for_script (Yojson.Safe.to_string j)

let is_inertia_request req =
  match Http.Request.header req "X-Inertia" with
  | Some v -> String.equal (String.lowercase_ascii (String.trim v)) "true"
  | None -> false

let check_version (config : Config.t) req =
  if Http.Request.meth req = Shared.Route.Method.GET && is_inertia_request req then
    match Http.Request.header req "X-Inertia-Version" with
    | Some client_ver when not (String.equal client_ver (config.asset_version ())) ->
        Some
          (Http.Response.empty Http.Status.conflict
          |> Http.Response.with_header "X-Inertia-Location"
               (Http.Request.raw_target req))
    | _ -> None
  else
    None

let errors_to_yojson bags =
  let bag_to_obj errs =
    let pairs =
      Domain.Validation.Field_errors.to_assoc errs
      |> List.filter_map (fun (field, msgs) ->
           match msgs with
           | hd :: _ -> Some (field, `String hd)
           | [] -> None)
    in
    `Assoc pairs
  in
  match bags with
  | [] -> `Assoc []
  | [ ("default", errs) ] -> bag_to_obj errs
  | many -> `Assoc (List.map (fun (bag, errs) -> (bag, bag_to_obj errs)) many)

let parse_csv_header req name =
  match Http.Request.header req name with
  | None -> None
  | Some s ->
      let items =
        String.split_on_char ',' s
        |> List.map String.trim
        |> List.filter (fun x -> String.length x > 0)
      in
      Some items

let render ~(config : Config.t) ~session ~req ~title ?(shared = [])
    (spec : 'props Page.spec) (props_val : 'props) =
  let encoded_props =
    match Contract_yojson.encode spec.props props_val with
    | `Assoc fields -> fields
    | other -> [ ("value", other) ]
  in
  let popped_errors = Session.pop_errors session in
  let errors_json = errors_to_yojson popped_errors in
  let shared_without_errors =
    List.filter (fun (k, _) -> not (String.equal k "errors")) shared
  in
  let shared_with_errors = shared_without_errors @ [ ("errors", errors_json) ] in
  let shared_prop_names =
    List.map (fun (k, _) -> `String k) shared_with_errors
  in
  let all_props = shared_with_errors @ encoded_props in
  let filtered_props =
    let is_partial =
      match Http.Request.header req "X-Inertia-Partial-Component" with
      | Some c -> String.equal c spec.component
      | None -> false
    in
    if not is_partial then
      all_props
    else
      let only_opt = parse_csv_header req "X-Inertia-Partial-Data" in
      let except_list = Option.value (parse_csv_header req "X-Inertia-Partial-Except") ~default:[] in
      let reset_list = Option.value (parse_csv_header req "X-Inertia-Reset") ~default:[] in
      let step1 =
        match only_opt with
        | None -> all_props
        | Some only_keys ->
            List.filter
              (fun (k, _) ->
                String.equal k "errors" || List.mem k only_keys || List.mem k reset_list)
              all_props
      in
      List.filter (fun (k, _) -> not (List.mem k except_list)) step1
  in
  let flash_fields = Session.pop_flash session in
  let base_fields =
    [
      ("component", `String spec.component);
      ("props", `Assoc filtered_props);
      ("sharedProps", `List shared_prop_names);
      ("url", `String (Http.Request.raw_target req));
      ("version", `String (config.asset_version ()));
    ]
  in
  let with_flash =
    if flash_fields = [] then
      base_fields
    else
      base_fields @ [ ("flash", `Assoc flash_fields) ]
  in
  let with_bigint =
    if Shared.Contract.uses_bigint spec.props then
      with_flash @ [ ("bigIntegers", `Bool true); ("preserveBigIntegers", `Bool true) ]
    else
      with_flash
  in
  let page_json = `Assoc with_bigint in
  if is_inertia_request req then
    Http.Response.json Http.Status.ok page_json
    |> Http.Response.with_header "X-Inertia" "true"
    |> Http.Response.add_vary "X-Inertia"
  else
    let html =
      config.render_root
        {
          app_id = config.app_id;
          escaped_page_json = escape_json_for_script page_json;
          title;
          entry_js = config.entry_js;
          entry_css = config.entry_css;
          dev_vite_origin = config.dev_vite_origin;
        }
    in
    Http.Response.html Http.Status.ok html
    |> Http.Response.add_vary "X-Inertia"

let redirect ~req ~location =
  let status =
    match Http.Request.meth req with
    | PUT | PATCH | DELETE | QUERY -> Http.Status.see_other
    | GET | POST -> Http.Status.found
  in
  Http.Response.redirect ~status location

let redirect_with_errors ~session ~req ~fallback errs =
  let bag =
    match Http.Request.header req "X-Inertia-Error-Bag" with
    | Some b when String.length (String.trim b) > 0 -> String.trim b
    | _ -> "default"
  in
  Session.put_errors session ~bag errs;
  let target =
    match Http.Request.header req "Referer" with
    | Some r when String.length (String.trim r) > 0 ->
        let u = Uri.of_string r in
        let p = Uri.path u in
        if String.length p > 0 then p else fallback
    | _ -> fallback
  in
  Http.Response.redirect ~status:Http.Status.see_other target
