type t = { framework : Camavel.Config.t }

val decode : Camavel.Config.Source.t -> (t, Camavel.Config.Boot_error.t) result

val load :
  ?fs:Eio.Fs.dir_ty Eio.Path.t ->
  ?dotenv_path:string ->
  ?env:(string -> string option) ->
  unit ->
  (t, Camavel.Config.Boot_error.t) result
