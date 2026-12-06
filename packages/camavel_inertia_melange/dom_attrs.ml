(* MIT License. HTML5 data-* attribute helpers for reason-react elements. *)

let with_data (attrs : (string * string) list) (el : React.element) :
    React.element =
  let dict = Js.Dict.empty () in
  List.iter (fun (k, v) -> Js.Dict.set dict k v) attrs;
  React.cloneElement el dict

let with_testid (id : string) (el : React.element) : React.element =
  with_data [ ("data-testid", id) ] el
