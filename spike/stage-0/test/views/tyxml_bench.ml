(* Isolated TyXML diagnostics benchmark fixture; excluded from app/. *)
open Tyxml.Html

let text_input ~id ~name ~label_text ~value_str =
  div
    ~a:[ a_class [ "space-y-1.5" ] ]
    [
      label ~a:[ a_label_for id ] [ txt label_text ];
      input ~a:[ a_id id; a_name name; a_input_type `Text; a_value value_str ] ();
    ]

let form_snippet (post_id : Shared.Ids.Post_id.t) =
  let update_url = Shared.Route.url Shared.Web_paths.posts_update post_id in
  form
    ~a:[ a_method `Post; a_action update_url; a_class [ "space-y-5" ] ]
    [ text_input ~id:"title" ~name:"title" ~label_text:"Post title" ~value_str:"Draft" ]
