(* MIT License. Typed Inertia v3 page registry and React 19 createRoot mount. *)

type page_entry = { name : string; component : Js.Json.t React.component }

type setup_args = {
  el : Dom.element;
  app_component : Js.Json.t React.component;
  props : Js.Json.t;
}

type create_app_config

external create_inertia_app : create_app_config -> unit = "createInertiaApp"
[@@mel.module "@inertiajs/react"]

let make_app_config :
    string ->
    (string -> Js.Json.t React.component) ->
    (setup_args -> unit) ->
    create_app_config =
  [%mel.raw
    {| function(id, resolve, setup) {
         return {
           id: id,
           resolve: function(name) { return resolve(name); },
           setup: function(args) {
             setup({ el: args.el, app_component: args.App, props: args.props });
           }
         };
       } |}]

let throw_unknown_page : string -> Js.Json.t React.component =
  [%mel.raw
    {| function(name) { throw new Error("Unknown Inertia page component: " + name); } |}]

let page ~name ~(contract : 'props Camavel_shared.Contract.t)
    (render_fn : props:'props -> page:'props Inertia_page.t -> React.element) :
    page_entry =
  let component (_ignored : Js.Json.t) : React.element =
    match Inertia_page.use_page contract with
    | Ok page -> render_fn ~props:page.props ~page
    | Error msg ->
        let alert_el =
          ReactDOM.createDOMElementVariadic "div"
            ~props:
              (ReactDOM.domProps ~role:"alert" ~className:"cm-error-summary" ())
            [|
              React.string
                ("Inertia contract decode error (" ^ name ^ "): " ^ msg);
            |]
        in
        Dom_attrs.with_testid "inertia-contract-error" alert_el
  in
  { name; component }

let component_of_entry (entry : page_entry) : Js.Json.t React.component =
  entry.component

let mount ?(id = "app") (entries : page_entry list) : unit =
  let resolve name =
    match List.find_opt (fun e -> String.equal e.name name) entries with
    | Some e -> e.component
    | None -> throw_unknown_page name
  in
  let setup (args : setup_args) =
    let root = ReactDOM.Client.createRoot args.el in
    ReactDOM.Client.render root
      (React.createElement args.app_component args.props)
  in
  create_inertia_app (make_app_config id resolve setup)
