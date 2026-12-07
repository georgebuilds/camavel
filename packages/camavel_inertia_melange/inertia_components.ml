(* MIT License. Typed Inertia v3 Head and Link reason-react components. *)

type raw_props

let make_props : unit -> raw_props = [%mel.raw {| function() { return {}; } |}]

let set_str : raw_props -> string -> string -> unit =
  [%mel.raw {| function(o, k, v) { o[k] = v; } |}]

let set_bool : raw_props -> string -> bool -> unit =
  [%mel.raw {| function(o, k, v) { o[k] = v; } |}]

let set_str_arr : raw_props -> string -> string array -> unit =
  [%mel.raw {| function(o, k, v) { o[k] = v; } |}]

let set_json : raw_props -> string -> Js.Json.t -> unit =
  [%mel.raw {| function(o, k, v) { o[k] = v; } |}]

let set_el : raw_props -> string -> React.element -> unit =
  [%mel.raw {| function(o, k, v) { o[k] = v; } |}]

module Head = struct
  external inertia_head : raw_props React.component = "Head"
  [@@mel.module "@inertiajs/react"]

  let[@react.component] make ?title ?children () =
    let p = make_props () in
    Option.iter (fun t -> set_str p "title" t) title;
    Option.iter (fun c -> set_el p "children" c) children;
    React.createElement inertia_head p
end

module Link = struct
  external inertia_link : raw_props React.component = "Link"
  [@@mel.module "@inertiajs/react"]

  let[@react.component] make ~href ?method_ ?as_ ?replace ?preserve_scroll
      ?preserve_state ?only ?headers ?class_name ?testid ~children () =
    let p = make_props () in
    set_str p "href" href;
    Option.iter
      (fun m ->
        set_str p "method"
          (Camavel_shared.Route.Method.to_string m |> String.lowercase_ascii))
      method_;
    Option.iter (fun a -> set_str p "as" a) as_;
    Option.iter (fun b -> set_bool p "replace" b) replace;
    Option.iter (fun b -> set_bool p "preserveScroll" b) preserve_scroll;
    Option.iter (fun b -> set_bool p "preserveState" b) preserve_state;
    Option.iter
      (fun xs ->
        match xs with
        | [] -> ()
        | _ :: _ -> set_str_arr p "only" (Array.of_list xs))
      only;
    Option.iter
      (fun hs ->
        match hs with
        | [] -> ()
        | _ :: _ ->
            let d = Js.Dict.empty () in
            List.iter (fun (k, v) -> Js.Dict.set d k (Js.Json.string v)) hs;
            set_json p "headers" (Js.Json.object_ d))
      headers;
    Option.iter (fun c -> set_str p "className" c) class_name;
    Option.iter (fun tid -> set_str p "data-testid" tid) testid;
    set_el p "children" children;
    React.createElement inertia_link p

  let route_href = Camavel_shared.Route.url
end

module Deferred = struct
  external inertia_deferred : raw_props React.component = "Deferred"
  [@@mel.module "@inertiajs/react"]

  let[@react.component] make ~data ~fallback ~children () =
    let p = make_props () in
    (match data with
    | [ single ] -> set_str p "data" single
    | many -> set_str_arr p "data" (Array.of_list many));
    set_el p "fallback" fallback;
    set_el p "children" children;
    React.createElement inertia_deferred p
end
