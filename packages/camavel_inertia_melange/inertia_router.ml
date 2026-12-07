(* MIT License. Typed Inertia v3 Router and multipart FormData bindings. *)

module Form_data = struct
  type t
  type file

  let create : unit -> t =
    [%mel.raw {| function() { return new FormData(); } |}]

  let append_string : t -> string -> string -> unit =
    [%mel.raw {| function(fd, k, v) { fd.append(k, v); } |}]

  let append_file : t -> string -> file -> unit =
    [%mel.raw {| function(fd, k, f) { fd.append(k, f); } |}]

  let files_from_change_event : React.Event.Form.t -> file array =
    [%mel.raw
      {| function(ev) {
           var files = ev && ev.target && ev.target.files ? ev.target.files : [];
           return Array.from(files);
         } |}]

  let file_name : file -> string =
    [%mel.raw
      {| function(f) { return f && typeof f.name === "string" ? f.name : ""; } |}]

  let file_size : file -> float =
    [%mel.raw
      {| function(f) { return f && typeof f.size === "number" ? f.size : 0; } |}]
end

module Router = struct
  type visit_options = {
    method_ : Camavel_shared.Route.Method.t;
    data : Js.Json.t option;
    replace : bool;
    preserve_scroll : bool;
    preserve_state : bool;
    only : string list;
    except : string list;
    reset : string list;
    headers : (string * string) list;
    error_bag : string option;
    force_form_data : bool;
    on_start : (unit -> unit) option;
    on_success : (Inertia_page.raw -> unit) option;
    on_error : (Camavel_shared.Field_errors.t -> unit) option;
    on_finish : (unit -> unit) option;
  }

  type raw_options

  external raw_visit : string -> raw_options -> unit = "visit"
  [@@mel.module "@inertiajs/react"] [@@mel.scope "router"]

  external raw_reload : raw_options -> unit = "reload"
  [@@mel.module "@inertiajs/react"] [@@mel.scope "router"]

  let make_raw_options : unit -> raw_options =
    [%mel.raw {| function() { return {}; } |}]

  let set_opt_string : raw_options -> string -> string -> unit =
    [%mel.raw {| function(o, k, v) { o[k] = v; } |}]

  let set_opt_bool : raw_options -> string -> bool -> unit =
    [%mel.raw {| function(o, k, v) { o[k] = v; } |}]

  let set_opt_json : raw_options -> string -> Js.Json.t -> unit =
    [%mel.raw {| function(o, k, v) { o[k] = v; } |}]

  let set_opt_form_data : raw_options -> string -> Form_data.t -> unit =
    [%mel.raw {| function(o, k, v) { o[k] = v; } |}]

  let set_opt_string_array : raw_options -> string -> string array -> unit =
    [%mel.raw {| function(o, k, v) { o[k] = v; } |}]

  let set_opt_unit_cb : raw_options -> string -> (unit -> unit) -> unit =
    [%mel.raw {| function(o, k, cb) { o[k] = function() { cb(); }; } |}]

  let set_opt_page_cb :
      raw_options -> string -> (Inertia_page.raw -> unit) -> unit =
    [%mel.raw {| function(o, k, cb) { o[k] = function(p) { cb(p); }; } |}]

  let set_opt_error_cb : raw_options -> string -> (Js.Json.t -> unit) -> unit =
    [%mel.raw {| function(o, k, cb) { o[k] = function(e) { cb(e); }; } |}]

  let default_options ?(method_ = Camavel_shared.Route.Method.GET) () :
      visit_options =
    {
      method_;
      data = None;
      replace = false;
      preserve_scroll = false;
      preserve_state = false;
      only = [];
      except = [];
      reset = [];
      headers = [];
      error_bag = None;
      force_form_data = false;
      on_start = None;
      on_success = None;
      on_error = None;
      on_finish = None;
    }

  let build_raw_options ?form_data (opts : visit_options) : raw_options =
    let o = make_raw_options () in
    let meth_str =
      Camavel_shared.Route.Method.to_string opts.method_
      |> String.lowercase_ascii
    in
    set_opt_string o "method" meth_str;
    (match form_data with
    | Some fd -> set_opt_form_data o "data" fd
    | None -> (
        match opts.data with Some d -> set_opt_json o "data" d | None -> ()));
    if opts.replace then set_opt_bool o "replace" true;
    if opts.preserve_scroll then set_opt_bool o "preserveScroll" true;
    if opts.preserve_state then set_opt_bool o "preserveState" true;
    if opts.force_form_data then set_opt_bool o "forceFormData" true;
    (match opts.only with
    | [] -> ()
    | _ :: _ -> set_opt_string_array o "only" (Array.of_list opts.only));
    (match opts.except with
    | [] -> ()
    | _ :: _ -> set_opt_string_array o "except" (Array.of_list opts.except));
    (match opts.reset with
    | [] -> ()
    | _ :: _ -> set_opt_string_array o "reset" (Array.of_list opts.reset));
    (match opts.headers with
    | [] -> ()
    | _ :: _ ->
        let hdict = Js.Dict.empty () in
        List.iter
          (fun (k, v) -> Js.Dict.set hdict k (Js.Json.string v))
          opts.headers;
        set_opt_json o "headers" (Js.Json.object_ hdict));
    (match opts.error_bag with
    | Some b when String.length (String.trim b) > 0 ->
        set_opt_string o "errorBag" b
    | _ -> ());
    Option.iter (fun cb -> set_opt_unit_cb o "onStart" cb) opts.on_start;
    Option.iter (fun cb -> set_opt_page_cb o "onSuccess" cb) opts.on_success;
    Option.iter
      (fun cb ->
        set_opt_error_cb o "onError" (fun raw_errs ->
            cb (Inertia_page.errors_of_js_object raw_errs)))
      opts.on_error;
    Option.iter (fun cb -> set_opt_unit_cb o "onFinish" cb) opts.on_finish;
    o

  let visit ?(options = default_options ()) (url : string) : unit =
    raw_visit url (build_raw_options options)

  let reload ?(only = []) ?(except = []) ?(reset = [])
      ?(preserve_scroll = false) ?(headers = []) ?on_success ?on_finish () :
      unit =
    let o = make_raw_options () in
    if preserve_scroll then set_opt_bool o "preserveScroll" true;
    (match only with
    | [] -> ()
    | _ :: _ -> set_opt_string_array o "only" (Array.of_list only));
    (match except with
    | [] -> ()
    | _ :: _ -> set_opt_string_array o "except" (Array.of_list except));
    (match reset with
    | [] -> ()
    | _ :: _ -> set_opt_string_array o "reset" (Array.of_list reset));
    (match headers with
    | [] -> ()
    | _ :: _ ->
        let hdict = Js.Dict.empty () in
        List.iter (fun (k, v) -> Js.Dict.set hdict k (Js.Json.string v)) headers;
        set_opt_json o "headers" (Js.Json.object_ hdict));
    Option.iter (fun cb -> set_opt_page_cb o "onSuccess" cb) on_success;
    Option.iter (fun cb -> set_opt_unit_cb o "onFinish" cb) on_finish;
    raw_reload o

  let get ?(preserve_scroll = false) ?(preserve_state = false) ?(only = [])
      ?(headers = []) (url : string) : unit =
    let opts =
      {
        (default_options ~method_:Camavel_shared.Route.Method.GET ()) with
        preserve_scroll;
        preserve_state;
        only;
        headers;
      }
    in
    visit ~options:opts url

  let post ?error_bag ?(preserve_scroll = false) ?(preserve_state = false)
      ?on_success ?on_error ?on_finish ?data (url : string) : unit =
    let opts =
      {
        (default_options ~method_:Camavel_shared.Route.Method.POST ()) with
        data;
        preserve_scroll;
        preserve_state;
        error_bag;
        on_success;
        on_error;
        on_finish;
      }
    in
    visit ~options:opts url

  let patch ?error_bag ?(preserve_scroll = false) ?(preserve_state = false)
      ?on_success ?on_error ?on_finish ?data (url : string) : unit =
    let opts =
      {
        (default_options ~method_:Camavel_shared.Route.Method.PATCH ()) with
        data;
        preserve_scroll;
        preserve_state;
        error_bag;
        on_success;
        on_error;
        on_finish;
      }
    in
    visit ~options:opts url

  let delete ?error_bag ?(preserve_scroll = false) ?(preserve_state = false)
      ?on_success ?on_error ?on_finish (url : string) : unit =
    let opts =
      {
        (default_options ~method_:Camavel_shared.Route.Method.DELETE ()) with
        preserve_scroll;
        preserve_state;
        error_bag;
        on_success;
        on_error;
        on_finish;
      }
    in
    visit ~options:opts url

  let post_contract ?error_bag ?preserve_scroll ?preserve_state ?on_success
      ?on_error ?on_finish (contract : 'input Camavel_shared.Contract.t)
      (input : 'input) (url : string) : unit =
    let data = Contract_melange.encode contract input in
    post ?error_bag ?preserve_scroll ?preserve_state ?on_success ?on_error
      ?on_finish ~data url

  let patch_contract ?error_bag ?preserve_scroll ?preserve_state ?on_success
      ?on_error ?on_finish (contract : 'input Camavel_shared.Contract.t)
      (input : 'input) (url : string) : unit =
    let data = Contract_melange.encode contract input in
    patch ?error_bag ?preserve_scroll ?preserve_state ?on_success ?on_error
      ?on_finish ~data url

  let post_multipart ?error_bag ?(preserve_scroll = false)
      ?(preserve_state = false) ?on_success ?on_error ?on_finish
      (form_data : Form_data.t) (url : string) : unit =
    let opts =
      {
        (default_options ~method_:Camavel_shared.Route.Method.POST ()) with
        preserve_scroll;
        preserve_state;
        error_bag;
        force_form_data = true;
        on_success;
        on_error;
        on_finish;
      }
    in
    raw_visit url (build_raw_options ~form_data opts)
end
