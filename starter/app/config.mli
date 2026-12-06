type t = {
  framework : Camavel.Config.t;
  default_team_slug : string;
  posts_per_page : int;
}

val decode : Camavel.Config.Source.t -> (t, Camavel.Config.Boot_error.t) result
(** Composes [Camavel.Config.decode] with starter keys [DEFAULT_TEAM_SLUG]
    (default ["acme"], lowercase slug validation) and [POSTS_PER_PAGE] (default
    [20], range [1..100]) using [Camavel.Config.Source.Syntax]. *)

val load :
  ?fs:Eio.Fs.dir_ty Eio.Path.t ->
  ?dotenv_path:string ->
  ?env:(string -> string option) ->
  unit ->
  (t, Camavel.Config.Boot_error.t) result
