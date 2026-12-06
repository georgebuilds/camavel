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
