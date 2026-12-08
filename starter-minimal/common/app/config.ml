type t = { framework : Camavel.Config.t }

let decode src =
  match Camavel.Config.decode src with
  | Ok framework -> Ok { framework }
  | Error issues -> Error issues

let load_dotenv_posix path =
  if not (Sys.file_exists path) then Ok []
  else
    try
      let content = In_channel.with_open_bin path In_channel.input_all in
      Camavel.Dotenv.parse_string content
    with Sys_error msg ->
      Error [ { Camavel.Dotenv.line = 0; key_hint = None; reason = msg } ]

let dotenv_errors_to_issues errs =
  List.map
    (fun (e : Camavel.Dotenv.parse_error) ->
      let key =
        match e.key_hint with
        | Some k -> k
        | None -> Printf.sprintf ".env:%d" e.line
      in
      let message = Format.asprintf "%a" Camavel.Dotenv.pp_parse_error e in
      { Camavel.Config.Boot_error.key; code = "dotenv_parse_error"; message })
    errs

let load ?fs ?dotenv_path ?(env = Sys.getenv_opt) () =
  let dotenv_res =
    match fs with
    | Some dir ->
        let path = Option.value ~default:".env" dotenv_path in
        Camavel.Dotenv.load_optional_file ~fs:dir ~path
    | None -> (
        match dotenv_path with
        | Some path -> load_dotenv_posix path
        | None -> load_dotenv_posix ".env")
  in
  let dotenv_pairs, dotenv_issues =
    match dotenv_res with
    | Ok pairs -> (pairs, [])
    | Error errs -> ([], dotenv_errors_to_issues errs)
  in
  let src = Camavel.Config.Source.make ~dotenv:dotenv_pairs ~env () in
  match (dotenv_issues, decode src) with
  | [], Ok cfg -> Ok cfg
  | [], Error issues -> Error issues
  | d_issues, Ok _ -> Error d_issues
  | d_issues, Error issues -> Error (d_issues @ issues)
