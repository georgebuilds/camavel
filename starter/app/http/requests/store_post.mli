(* MIT License. Applicative JSON and HTML form decoder for creating a post. *)

type t = {
  title : Domain.Posts.Post_title.t;
  slug : Domain.Posts.Post_slug.t;
  subtitle : Domain.Posts.Post_subtitle.t option;
  body : Domain.Posts.Post_body.t;
  publish_now : bool;
}

val decode_json : Yojson.Safe.t -> (t, Camavel_http.Field_errors.t) result

val decode_form :
  (string * string list) list -> (t, Camavel_http.Field_errors.t) result
