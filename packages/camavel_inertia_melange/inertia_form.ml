(* MIT License. Contract-backed typed React form hook over Inertia v3. *)

module Form = struct
  type 'input t = {
    data : 'input;
    set_data : ('input -> 'input) -> unit;
    processing : bool;
    is_dirty : bool;
    recently_successful : bool;
    errors : Camavel_shared.Field_errors.t;
    field_error : string -> string option;
    has_errors : bool;
    clear_errors : ?fields:string list -> unit -> unit;
    reset : unit -> unit;
    submit :
      method_:Camavel_shared.Route.Method.t ->
      ?preserve_scroll:bool ->
      ?preserve_state:bool ->
      ?on_success:(unit -> unit) ->
      ?on_error:(Camavel_shared.Field_errors.t -> unit) ->
      ?on_finish:(unit -> unit) ->
      string ->
      unit;
    post :
      ?preserve_scroll:bool ->
      ?preserve_state:bool ->
      ?on_success:(unit -> unit) ->
      string ->
      unit;
    patch :
      ?preserve_scroll:bool ->
      ?preserve_state:bool ->
      ?on_success:(unit -> unit) ->
      string ->
      unit;
    delete :
      ?preserve_scroll:bool ->
      ?preserve_state:bool ->
      ?on_success:(unit -> unit) ->
      string ->
      unit;
  }

  let draft_string ~current = function
    | Camavel_shared.Patch.Keep -> current
    | Camavel_shared.Patch.Clear -> ""
    | Camavel_shared.Patch.Set v -> v

  let draft_optional_string ~current = function
    | Camavel_shared.Patch.Keep -> Option.value ~default:"" current
    | Camavel_shared.Patch.Clear -> ""
    | Camavel_shared.Patch.Set v -> v
end

let json_equal (a : Js.Json.t) (b : Js.Json.t) : bool =
  String.equal (Js.Json.stringify a) (Js.Json.stringify b)

let use_form ?error_bag ~(contract : 'input Camavel_shared.Contract.t)
    ~(initial : 'input) () : 'input Form.t =
  let data, set_data_state = React.useState (fun () -> initial) in
  let processing, set_processing = React.useState (fun () -> false) in
  let recently_successful, set_recently_successful =
    React.useState (fun () -> false)
  in
  let errors, set_errors =
    React.useState (fun () -> Camavel_shared.Field_errors.empty)
  in
  let initial_ref = React.useRef initial in
  let data_ref = React.useRef data in
  let set_data updater =
    let next = updater data_ref.current in
    data_ref.current <- next;
    set_data_state (fun _ -> next)
  in
  let is_dirty =
    not
      (json_equal
         (Contract_melange.encode contract data)
         (Contract_melange.encode contract initial_ref.current))
  in
  let clear_errors ?fields () =
    match fields with
    | None -> set_errors (fun _ -> Camavel_shared.Field_errors.empty)
    | Some drop ->
        set_errors (fun prev ->
            List.filter
              (fun (k, _) -> not (List.exists (String.equal k) drop))
              prev)
  in
  let reset () =
    let init = initial_ref.current in
    data_ref.current <- init;
    set_data_state (fun _ -> init);
    set_errors (fun _ -> Camavel_shared.Field_errors.empty);
    set_recently_successful (fun _ -> false)
  in
  let submit ~method_ ?(preserve_scroll = false) ?(preserve_state = false)
      ?on_success ?on_error ?on_finish (url : string) =
    let encoded = Contract_melange.encode contract data_ref.current in
    let opts : Inertia_router.Router.visit_options =
      {
        (Inertia_router.Router.default_options ~method_ ()) with
        data = Some encoded;
        preserve_scroll;
        preserve_state;
        error_bag;
        on_start =
          Some
            (fun () ->
              set_processing (fun _ -> true);
              set_recently_successful (fun _ -> false));
        on_success =
          Some
            (fun _raw_page ->
              set_errors (fun _ -> Camavel_shared.Field_errors.empty);
              set_recently_successful (fun _ -> true);
              Option.iter (fun cb -> cb ()) on_success);
        on_error =
          Some
            (fun errs ->
              set_errors (fun _ -> errs);
              set_recently_successful (fun _ -> false);
              Option.iter (fun cb -> cb errs) on_error);
        on_finish =
          Some
            (fun () ->
              set_processing (fun _ -> false);
              Option.iter (fun cb -> cb ()) on_finish);
      }
    in
    Inertia_router.Router.visit ~options:opts url
  in
  let post ?preserve_scroll ?preserve_state ?on_success url =
    submit ~method_:Camavel_shared.Route.Method.POST ?preserve_scroll
      ?preserve_state ?on_success url
  in
  let patch ?preserve_scroll ?preserve_state ?on_success url =
    submit ~method_:Camavel_shared.Route.Method.PATCH ?preserve_scroll
      ?preserve_state ?on_success url
  in
  let delete ?preserve_scroll ?preserve_state ?on_success url =
    submit ~method_:Camavel_shared.Route.Method.DELETE ?preserve_scroll
      ?preserve_state ?on_success url
  in
  let field_error field =
    match Camavel_shared.Field_errors.for_field errors ~field with
    | hd :: _ -> Some hd
    | [] -> None
  in
  {
    Form.data;
    set_data;
    processing;
    is_dirty;
    recently_successful;
    errors;
    field_error;
    has_errors = not (Camavel_shared.Field_errors.is_empty errors);
    clear_errors;
    reset;
    submit;
    post;
    patch;
    delete;
  }

module Precognition_form = struct
  type 'input t = {
    form : 'input Form.t;
    validating : bool;
    touched : string -> bool;
    valid : string -> bool;
    invalid : string -> bool;
    touch : string -> unit;
    validate : ?fields:string list -> unit -> unit;
  }
end

type abort_controller

let abort_if_present : abort_controller Js.Nullable.t -> unit =
  [%mel.raw
    {| function(c) { if (c && typeof c.abort === "function") c.abort(); } |}]

let send_precognition_fetch :
    method_str:string ->
    url:string ->
    body_str:string ->
    validate_only:string Js.Nullable.t ->
    on_success:(unit -> unit) ->
    on_validation_error:(Js.Json.t -> unit) ->
    on_done:(unit -> unit) ->
    abort_controller Js.Nullable.t =
  [%mel.raw
    {| function(method_str, url, body_str, validate_only, on_success, on_validation_error, on_done) {
         if (typeof fetch !== "function") {
           on_done();
           return null;
         }
         var controller = typeof AbortController === "function" ? new AbortController() : null;
         var headers = {
           "Content-Type": "application/json",
           "Accept": "application/json",
           "Precognition": "true"
         };
         if (validate_only !== null && validate_only !== undefined && validate_only.length > 0) {
           headers["Precognition-Validate-Only"] = validate_only;
         }
         if (typeof document !== "undefined" && typeof document.cookie === "string") {
           var m = document.cookie.match(/(?:^|;\s*)XSRF-TOKEN=([^;]+)/);
           if (m && m[1]) {
             try { headers["X-XSRF-TOKEN"] = decodeURIComponent(m[1]); }
             catch (_e) { headers["X-XSRF-TOKEN"] = m[1]; }
           }
         }
         var init = {
           method: method_str,
           headers: headers,
           credentials: "same-origin",
           body: body_str
         };
         if (controller) init.signal = controller.signal;
         fetch(url, init).then(function(resp) {
           var precogHdr = resp.headers && resp.headers.get ? resp.headers.get("precognition") : null;
           var successHdr = resp.headers && resp.headers.get ? resp.headers.get("precognition-success") : null;
           if (resp.status === 204 && precogHdr === "true" && successHdr === "true") {
             on_success();
             on_done();
             return;
           }
           if (resp.status === 422 && precogHdr === "true") {
             return resp.json().then(function(payload) {
               var errs = (payload && payload.errors && typeof payload.errors === "object") ? payload.errors : {};
               on_validation_error(errs);
               on_done();
             }).catch(function() { on_done(); });
           }
           on_done();
         }).catch(function(err) {
           if (!err || err.name !== "AbortError") {
             on_done();
           }
         });
         return controller;
       } |}]

let merge_field_errors ~scope ~(prev : Camavel_shared.Field_errors.t)
    ~(incoming : Camavel_shared.Field_errors.t) : Camavel_shared.Field_errors.t
    =
  match scope with
  | None -> incoming
  | Some fields ->
      let kept =
        List.filter
          (fun (k, _) ->
            not
              (List.exists
                 (fun f ->
                   String.equal k f || String.starts_with ~prefix:(f ^ ".") k)
                 fields))
          prev
      in
      kept @ incoming

let use_precognition_form ?error_bag ~(method_ : Camavel_shared.Route.Method.t)
    ~(url : string) ~(contract : 'input Camavel_shared.Contract.t)
    ~(initial : 'input) () : 'input Precognition_form.t =
  let base_form = use_form ?error_bag ~contract ~initial () in
  let validating, set_validating = React.useState (fun () -> false) in
  let touched_fields, set_touched_fields = React.useState (fun () -> []) in
  let validated_fields, set_validated_fields = React.useState (fun () -> []) in
  let precog_errors, set_precog_errors =
    React.useState (fun () -> Camavel_shared.Field_errors.empty)
  in
  let abort_ref = React.useRef Js.Nullable.null in
  let data_ref = React.useRef base_form.data in
  data_ref.current <- base_form.data;
  let touch field =
    set_touched_fields (fun prev ->
        if List.exists (String.equal field) prev then prev else field :: prev)
  in
  let combined_errors =
    if Camavel_shared.Field_errors.is_empty base_form.errors then precog_errors
    else
      let precog_only =
        List.filter
          (fun (k, _) -> not (List.mem_assoc k base_form.errors))
          precog_errors
      in
      base_form.errors @ precog_only
  in
  let field_error field =
    match Camavel_shared.Field_errors.for_field combined_errors ~field with
    | hd :: _ -> Some hd
    | [] -> None
  in
  let clear_errors ?fields () =
    base_form.clear_errors ?fields ();
    match fields with
    | None -> set_precog_errors (fun _ -> Camavel_shared.Field_errors.empty)
    | Some drop ->
        set_precog_errors (fun prev ->
            List.filter
              (fun (k, _) -> not (List.exists (String.equal k) drop))
              prev)
  in
  let reset () =
    abort_if_present abort_ref.current;
    abort_ref.current <- Js.Nullable.null;
    base_form.reset ();
    set_validating (fun _ -> false);
    set_touched_fields (fun _ -> []);
    set_validated_fields (fun _ -> []);
    set_precog_errors (fun _ -> Camavel_shared.Field_errors.empty)
  in
  let validate ?fields () =
    let scope =
      match fields with
      | Some [] -> None
      | Some xs -> Some xs
      | None -> ( match touched_fields with [] -> None | xs -> Some xs)
    in
    (match scope with Some xs -> List.iter touch xs | None -> ());
    abort_if_present abort_ref.current;
    set_validating (fun _ -> true);
    let body_str =
      Js.Json.stringify (Contract_melange.encode contract data_ref.current)
    in
    let validate_only =
      match scope with
      | None -> Js.Nullable.null
      | Some xs -> Js.Nullable.return (String.concat "," xs)
    in
    let method_str = Camavel_shared.Route.Method.to_string method_ in
    let controller =
      send_precognition_fetch ~method_str ~url ~body_str ~validate_only
        ~on_success:(fun () ->
          set_precog_errors (fun prev ->
              merge_field_errors ~scope ~prev
                ~incoming:Camavel_shared.Field_errors.empty);
          match scope with
          | Some xs ->
              set_validated_fields (fun prev ->
                  List.fold_left
                    (fun acc f ->
                      if List.exists (String.equal f) acc then acc else f :: acc)
                    prev xs)
          | None -> ())
        ~on_validation_error:(fun raw_errs ->
          let parsed = Inertia_page.errors_of_js_object raw_errs in
          set_precog_errors (fun prev ->
              merge_field_errors ~scope ~prev ~incoming:parsed);
          match scope with
          | Some xs ->
              set_validated_fields (fun prev ->
                  List.fold_left
                    (fun acc f ->
                      if List.exists (String.equal f) acc then acc else f :: acc)
                    prev xs)
          | None -> ())
        ~on_done:(fun () -> set_validating (fun _ -> false))
    in
    abort_ref.current <- controller
  in
  let wrapped_form =
    {
      base_form with
      errors = combined_errors;
      field_error;
      has_errors = not (Camavel_shared.Field_errors.is_empty combined_errors);
      clear_errors;
      reset;
    }
  in
  let touched field = List.exists (String.equal field) touched_fields in
  let invalid field = Option.is_some (field_error field) in
  let valid field =
    List.exists (String.equal field) validated_fields && not (invalid field)
  in
  {
    Precognition_form.form = wrapped_form;
    validating;
    touched;
    valid;
    invalid;
    touch;
    validate;
  }
