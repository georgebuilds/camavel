(* MIT License. Client-agnostic Inertia v3 server protocol engine for Camavel. *)

module Vite = Vite
module Root_view = Root_view
module Prop = Prop
module Precognition = Precognition
module Ssr = Ssr

let clear_history_session_key = "_camavel_clear_history"

module Page = struct
  type 'props spec = {
    component : string;
    props : 'props Camavel_shared.Contract.t;
  }

  let make ~component ~props = { component; props }
end

module Config = struct
  type shared_resolver =
    Camavel_http.Request.t ->
    Camavel_http.Session.t ->
    (string * Yojson.Safe.t) list

  type head_resolver = Camavel_http.Request.t -> Camavel_html.node list

  type lang_resolver =
    Camavel_http.Request.t -> Camavel_http.Session.t -> string

  type t = {
    app_id : string;
    asset_version : unit -> string;
    entry_js : string;
    entry_css : string list;
    dev_vite_origin : string option;
    react_refresh : bool;
    encrypt_history : bool;
    ssr : Ssr.config option;
    shared_props : shared_resolver;
    default_head : head_resolver;
    default_lang : lang_resolver;
    render_root : Root_view.props -> string;
  }

  let default_shared_props _req _session = []
  let default_head_nodes _req = []
  let default_lang_resolver _req _session = "en"

  let make ?(app_id = "app") ?(react_refresh = false) ?(encrypt_history = false)
      ?(ssr = None) ?(shared_props = default_shared_props)
      ?(default_head = default_head_nodes)
      ?(default_lang = default_lang_resolver) ?(render_root = Root_view.render)
      ~asset_version (assets : Vite.resolved_assets) =
    {
      app_id;
      asset_version;
      entry_js = assets.entry_js;
      entry_css = assets.entry_css;
      dev_vite_origin = assets.dev_vite_origin;
      react_refresh;
      encrypt_history;
      ssr;
      shared_props;
      default_head;
      default_lang;
      render_root;
    }
end

let escape_json_for_script (j : Yojson.Safe.t) : string =
  Camavel_html.escape_json_for_script (Yojson.Safe.to_string j)

let is_inertia_request req =
  match Camavel_http.Request.header req "X-Inertia" with
  | Some v -> String.equal (String.lowercase_ascii (String.trim v)) "true"
  | None -> false

let error_bag_of_request req =
  match Camavel_http.Request.header req "X-Inertia-Error-Bag" with
  | Some v ->
      let trimmed = String.trim v in
      if String.length trimmed > 0 then trimmed else "default"
  | None -> "default"

let check_version (config : Config.t) req =
  if
    Camavel_http.Request.meth req = Camavel_shared.Route.Method.GET
    && is_inertia_request req
  then
    match Camavel_http.Request.header req "X-Inertia-Version" with
    | Some client_ver
      when not (String.equal (String.trim client_ver) (config.asset_version ()))
      ->
        Some
          (Camavel_http.Response.empty Camavel_http.Status.conflict
          |> Camavel_http.Response.with_header "X-Inertia-Location"
               (Camavel_http.Request.raw_target req)
          |> Camavel_http.Response.add_vary "X-Inertia")
    | _ -> None
  else None

let location ~req url =
  if is_inertia_request req then
    Camavel_http.Response.empty Camavel_http.Status.conflict
    |> Camavel_http.Response.with_header "X-Inertia-Location" url
    |> Camavel_http.Response.add_vary "X-Inertia"
  else Camavel_http.Response.redirect ~status:Camavel_http.Status.found url

let mark_clear_history session =
  Camavel_http.Session.put_flash session ~key:clear_history_session_key
    (`Bool true)

let clear_history_on_logout ~session_of_req next req =
  let resp = next req in
  (match session_of_req req with
  | Some session when Camavel_http.Session.is_invalidated session ->
      mark_clear_history session
  | _ -> ());
  resp

let errors_to_yojson (bags : (string * Camavel_http.Field_errors.t) list) :
    Yojson.Safe.t =
  let bag_to_obj errs =
    let pairs =
      Camavel_http.Field_errors.to_assoc errs
      |> List.filter_map (fun (field, msgs) ->
          match msgs with hd :: _ -> Some (field, `String hd) | [] -> None)
    in
    `Assoc pairs
  in
  match bags with
  | [] -> `Assoc []
  | [ ("default", errs) ] -> bag_to_obj errs
  | many -> `Assoc (List.map (fun (bag, errs) -> (bag, bag_to_obj errs)) many)

let parse_csv_header req name =
  match Camavel_http.Request.header req name with
  | None -> None
  | Some s ->
      let items =
        String.split_on_char ',' s |> List.map String.trim
        |> List.filter (fun x -> String.length x > 0)
      in
      Some items

let upsert_assoc pairs (k, v) =
  let rest = List.filter (fun (k0, _) -> not (String.equal k0 k)) pairs in
  rest @ [ (k, v) ]

let merge_assoc base overrides = List.fold_left upsert_assoc base overrides
let add_unique_string acc s = if List.mem s acc then acc else acc @ [ s ]

let add_deferred_group groups group key =
  let rec loop = function
    | [] -> [ (group, [ key ]) ]
    | (g, ks) :: rest when String.equal g group ->
        (g, add_unique_string ks key) :: rest
    | item :: rest -> item :: loop rest
  in
  loop groups

let scroll_merge_intent_of_request req =
  match
    Camavel_http.Request.header req "X-Inertia-Infinite-Scroll-Merge-Intent"
  with
  | Some v when String.equal (String.lowercase_ascii (String.trim v)) "prepend"
    ->
      Prop.Prepend
  | _ -> Prop.Append

let render ~(config : Config.t) ~session ~req ~title ?lang
    ?(body_class = "cm-body") ?(head = []) ?(shared = []) ?(lazy_props = [])
    ?(props = []) ?encrypt_history ?clear_history (spec : 'props Page.spec)
    (props_val : 'props) =
  let encoded_props =
    match Camavel_http.Contract_yojson.encode spec.props props_val with
    | `Assoc fields -> fields
    | other -> [ ("value", other) ]
  in
  let resolved_shared = config.shared_props req session in
  let merged_shared = merge_assoc resolved_shared shared in
  let popped_errors = Camavel_http.Session.pop_errors session in
  let errors_json = errors_to_yojson popped_errors in
  let shared_with_errors = upsert_assoc merged_shared ("errors", errors_json) in
  let shared_prop_names =
    List.map (fun (k, _) -> `String k) shared_with_errors
  in
  let regular_props = merge_assoc shared_with_errors encoded_props in
  let is_partial =
    is_inertia_request req
    &&
    match Camavel_http.Request.header req "X-Inertia-Partial-Component" with
    | Some c -> String.equal (String.trim c) spec.component
    | None -> false
  in
  let only_opt = parse_csv_header req "X-Inertia-Partial-Data" in
  let except_list =
    Option.value ~default:[] (parse_csv_header req "X-Inertia-Partial-Except")
  in
  let reset_list =
    Option.value ~default:[] (parse_csv_header req "X-Inertia-Reset")
  in
  let scroll_intent = scroll_merge_intent_of_request req in
  let deferred_groups = ref [] in
  let merge_props = ref [] in
  let prepend_props = ref [] in
  let deep_merge_props = ref [] in
  let match_props_on = ref [] in
  let scroll_props = ref [] in
  let record_match_on key fields =
    List.iter
      (fun f ->
        let trimmed = String.trim f in
        if String.length trimmed > 0 then
          match_props_on :=
            add_unique_string !match_props_on (key ^ "." ^ trimmed))
      fields
  in
  let record_merge_strategy key = function
    | Prop.Append -> merge_props := add_unique_string !merge_props key
    | Prop.Prepend -> prepend_props := add_unique_string !prepend_props key
  in
  let is_explicitly_requested k =
    match only_opt with
    | Some only_keys -> List.mem k only_keys || List.mem k reset_list
    | None -> List.mem k reset_list
  in
  let is_regular_selected k =
    match only_opt with
    | Some only_keys -> List.mem k only_keys || List.mem k reset_list
    | None -> true
  in
  let base_filtered =
    if not is_partial then regular_props
    else
      let step1 =
        match only_opt with
        | None -> regular_props
        | Some only_keys ->
            List.filter
              (fun (k, _) ->
                String.equal k "errors" || List.mem k only_keys
                || List.mem k reset_list)
              regular_props
      in
      let evaluated_lazy =
        List.filter_map
          (fun (k, thunk) ->
            if is_explicitly_requested k && not (List.mem k except_list) then
              Some (k, thunk ())
            else None)
          lazy_props
      in
      let combined = merge_assoc step1 evaluated_lazy in
      List.filter
        (fun (k, _) -> String.equal k "errors" || not (List.mem k except_list))
        combined
  in
  let filtered_props =
    List.fold_left
      (fun acc (k, prop) ->
        match Prop.Internal.kind prop with
        | Prop.Internal.Always v -> upsert_assoc acc (k, v)
        | Prop.Internal.Optional thunk ->
            if
              is_partial && is_explicitly_requested k
              && not (List.mem k except_list)
            then upsert_assoc acc (k, thunk ())
            else acc
        | Prop.Internal.Defer { group; thunk } ->
            if not is_partial then (
              deferred_groups := add_deferred_group !deferred_groups group k;
              acc)
            else if is_explicitly_requested k && not (List.mem k except_list)
            then upsert_assoc acc (k, thunk ())
            else acc
        | Prop.Internal.Merge { strategy; match_on; defer_group; thunk } ->
            if not is_partial then (
              match defer_group with
              | Some g ->
                  deferred_groups := add_deferred_group !deferred_groups g k;
                  acc
              | None ->
                  let v = thunk () in
                  record_merge_strategy k strategy;
                  record_match_on k match_on;
                  upsert_assoc acc (k, v))
            else
              let selected =
                (match defer_group with
                  | Some _ -> is_explicitly_requested k
                  | None -> is_regular_selected k)
                && not (List.mem k except_list)
              in
              if not selected then acc
              else
                let v = thunk () in
                let is_reset = List.mem k reset_list in
                if not is_reset then (
                  record_merge_strategy k strategy;
                  record_match_on k match_on);
                upsert_assoc acc (k, v)
        | Prop.Internal.Deep_merge { match_on; defer_group; thunk } ->
            if not is_partial then (
              match defer_group with
              | Some g ->
                  deferred_groups := add_deferred_group !deferred_groups g k;
                  acc
              | None ->
                  let v = thunk () in
                  deep_merge_props := add_unique_string !deep_merge_props k;
                  record_match_on k match_on;
                  upsert_assoc acc (k, v))
            else
              let selected =
                (match defer_group with
                  | Some _ -> is_explicitly_requested k
                  | None -> is_regular_selected k)
                && not (List.mem k except_list)
              in
              if not selected then acc
              else
                let v = thunk () in
                let is_reset = List.mem k reset_list in
                if not is_reset then (
                  deep_merge_props := add_unique_string !deep_merge_props k;
                  record_match_on k match_on);
                upsert_assoc acc (k, v)
        | Prop.Internal.Scroll { match_on; defer_group; meta; thunk } ->
            if not is_partial then (
              match defer_group with
              | Some g ->
                  deferred_groups := add_deferred_group !deferred_groups g k;
                  acc
              | None ->
                  let v = thunk () in
                  let meta_json =
                    Prop.Internal.scroll_meta_to_yojson (meta ~reset:false)
                  in
                  scroll_props := upsert_assoc !scroll_props (k, meta_json);
                  record_merge_strategy k scroll_intent;
                  record_match_on k match_on;
                  upsert_assoc acc (k, v))
            else
              let selected =
                (match defer_group with
                  | Some _ -> is_explicitly_requested k
                  | None -> is_regular_selected k)
                && not (List.mem k except_list)
              in
              if not selected then acc
              else
                let v = thunk () in
                let is_reset = List.mem k reset_list in
                let meta_json =
                  Prop.Internal.scroll_meta_to_yojson (meta ~reset:is_reset)
                in
                scroll_props := upsert_assoc !scroll_props (k, meta_json);
                if not is_reset then (
                  record_merge_strategy k scroll_intent;
                  record_match_on k match_on);
                upsert_assoc acc (k, v))
      base_filtered props
  in
  let raw_flash_fields = Camavel_http.Session.pop_flash session in
  let flash_had_clear =
    List.exists
      (fun (k, _) -> String.equal k clear_history_session_key)
      raw_flash_fields
  in
  let data_had_clear =
    match Camavel_http.Session.get session ~key:clear_history_session_key with
    | Some _ ->
        Camavel_http.Session.remove session ~key:clear_history_session_key;
        true
    | None -> false
  in
  let session_clear = flash_had_clear || data_had_clear in
  let flash_fields =
    List.filter
      (fun (k, _) -> not (String.equal k clear_history_session_key))
      raw_flash_fields
  in
  let effective_encrypt =
    Option.value ~default:config.encrypt_history encrypt_history
  in
  let effective_clear =
    Option.value ~default:false clear_history || session_clear
  in
  let fields =
    ref
      [
        ("component", `String spec.component);
        ("props", `Assoc filtered_props);
        ("sharedProps", `List shared_prop_names);
        ("url", `String (Camavel_http.Request.raw_target req));
        ("version", `String (config.asset_version ()));
      ]
  in
  let append_field pair = fields := !fields @ [ pair ] in
  if flash_fields <> [] then append_field ("flash", `Assoc flash_fields);
  if effective_encrypt then append_field ("encryptHistory", `Bool true);
  if effective_clear then append_field ("clearHistory", `Bool true);
  if !deferred_groups <> [] then
    append_field
      ( "deferredProps",
        `Assoc
          (List.map
             (fun (g, ks) -> (g, `List (List.map (fun k -> `String k) ks)))
             !deferred_groups) );
  if !merge_props <> [] then
    append_field
      ("mergeProps", `List (List.map (fun k -> `String k) !merge_props));
  if !prepend_props <> [] then
    append_field
      ("prependProps", `List (List.map (fun k -> `String k) !prepend_props));
  if !deep_merge_props <> [] then
    append_field
      ("deepMergeProps", `List (List.map (fun k -> `String k) !deep_merge_props));
  if !match_props_on <> [] then
    append_field
      ("matchPropsOn", `List (List.map (fun k -> `String k) !match_props_on));
  if !scroll_props <> [] then append_field ("scrollProps", `Assoc !scroll_props);
  let uses_bigint =
    Camavel_shared.Contract.uses_bigint spec.props
    || List.exists (fun (_, p) -> Prop.uses_bigint p) props
  in
  if uses_bigint then (
    append_field ("bigIntegers", `Bool true);
    append_field ("preserveBigIntegers", `Bool true));
  let page_json = `Assoc !fields in
  if is_inertia_request req then
    Camavel_http.Response.json Camavel_http.Status.ok page_json
    |> Camavel_http.Response.with_header "X-Inertia" "true"
    |> Camavel_http.Response.add_vary "X-Inertia"
  else
    let ssr_payload =
      match config.ssr with
      | None -> None
      | Some ssr_cfg -> (
          match
            Ssr.render ssr_cfg ~app_id:config.app_id ~component:spec.component
              ~url:(Camavel_http.Request.raw_target req)
              page_json
          with
          | Ssr.Rendered payload -> Some payload
          | Ssr.Skipped | Ssr.Fallback _ -> None)
    in
    let resolved_lang =
      match lang with Some l -> l | None -> config.default_lang req session
    in
    let resolved_head = config.default_head req @ head in
    let html =
      config.render_root
        {
          app_id = config.app_id;
          escaped_page_json = escape_json_for_script page_json;
          title;
          entry_js = config.entry_js;
          entry_css = config.entry_css;
          dev_vite_origin = config.dev_vite_origin;
          react_refresh = config.react_refresh;
          lang = resolved_lang;
          body_class;
          head = resolved_head;
          ssr = ssr_payload;
        }
    in
    Camavel_http.Response.html Camavel_http.Status.ok html
    |> Camavel_http.Response.add_vary "X-Inertia"

let redirect ~req ~location =
  let status =
    match Camavel_http.Request.meth req with
    | Camavel_shared.Route.Method.PUT | PATCH | DELETE | QUERY ->
        Camavel_http.Status.see_other
    | GET | POST | HEAD | OPTIONS -> Camavel_http.Status.found
  in
  Camavel_http.Response.redirect ~status location

let redirect_to ~req route params =
  redirect ~req ~location:(Camavel_shared.Route.url route params)

let normalize_authority ~scheme_opt ~host ~port_opt =
  let h = String.lowercase_ascii (String.trim host) in
  if h = "" then None
  else
    let sch = Option.map String.lowercase_ascii scheme_opt in
    let port_str =
      match (sch, port_opt) with
      | Some "http", Some 80 -> ""
      | Some "https", Some 443 -> ""
      | _, Some p -> Printf.sprintf ":%d" p
      | _, None -> ""
    in
    Some (h ^ port_str)

let expected_request_authority ~scheme_opt req =
  match Camavel_http.Request.header req "Host" with
  | Some raw when String.trim raw <> "" ->
      let trimmed = String.trim raw in
      let u = Uri.of_string ("http://" ^ trimmed) in
      if
        Option.is_some (Uri.user u)
        || Option.is_some (Uri.password u)
        || Uri.path u <> ""
        || Uri.query u <> []
        || Option.is_some (Uri.fragment u)
      then None
      else
        let eff_scheme =
          match scheme_opt with
          | Some _ as s -> s
          | None ->
              if Camavel_http.Trusted_proxy.is_https req then Some "https"
              else Some "http"
        in
        Option.bind (Uri.host u) (fun host ->
            normalize_authority ~scheme_opt:eff_scheme ~host
              ~port_opt:(Uri.port u))
  | _ -> None

let safe_referer_target ~req ~fallback =
  match Camavel_http.Request.header req "Referer" with
  | None -> fallback
  | Some raw -> (
      let trimmed = String.trim raw in
      if
        trimmed = ""
        || String.contains trimmed '\r'
        || String.contains trimmed '\n'
        || String.starts_with ~prefix:"//" trimmed
        || String.starts_with ~prefix:"/\\" trimmed
      then fallback
      else
        let u = Uri.of_string trimmed in
        let origin_ok =
          match (Uri.scheme u, Uri.host u) with
          | None, None -> true
          | Some sch, Some host -> (
              let sch_l = String.lowercase_ascii sch in
              if sch_l <> "http" && sch_l <> "https" then false
              else
                match
                  ( expected_request_authority ~scheme_opt:(Some sch_l) req,
                    normalize_authority ~scheme_opt:(Some sch_l) ~host
                      ~port_opt:(Uri.port u) )
                with
                | Some exp, Some got -> String.equal exp got
                | _ -> false)
          | _ -> false
        in
        if not origin_ok then fallback
        else
          let p = Uri.path u in
          if
            String.length p = 0
            || p.[0] <> '/'
            || String.starts_with ~prefix:"//" p
            || String.starts_with ~prefix:"/\\" p
          then fallback
          else
            match Uri.verbatim_query u with
            | Some q when q <> "" -> p ^ "?" ^ q
            | _ -> p)

let redirect_with_errors ~session ~req ~fallback errs =
  let bag = error_bag_of_request req in
  let fe = Camavel_http.Field_errors.of_assoc errs in
  Camavel_http.Session.put_errors session ~bag fe;
  let target = safe_referer_target ~req ~fallback in
  redirect ~req ~location:target
