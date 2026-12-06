(* MIT License. Applicative JSON and HTML form decoder for 3-state Patch post updates. *)

type t = {
  title : Domain.Posts.Post_title.t Camavel_shared.Patch.t;
  subtitle : Domain.Posts.Post_subtitle.t Camavel_shared.Patch.t;
  body : Domain.Posts.Post_body.t Camavel_shared.Patch.t;
  version : int32;
}

val decode_json : Yojson.Safe.t -> (t, Camavel_http.Field_errors.t) result

val decode_form :
  (string * string list) list -> (t, Camavel_http.Field_errors.t) result
