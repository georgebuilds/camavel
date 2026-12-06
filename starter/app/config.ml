type t = {
  framework : Camavel.Config.t;
  default_team_slug : string;
  posts_per_page : int;
}

let decode_team_slug src =
  match
    Camavel.Config.Source.optional_nonempty src ~key:"DEFAULT_TEAM_SLUG"
  with
  | None -> Ok "acme"
  | Some raw -> (
      match Camavel_shared.Ids.Team_slug.of_string raw with
      | Ok slug -> Ok (Camavel_shared.Ids.Team_slug.to_string slug)
      | Error msg ->
          Error
            [
              {
                Camavel.Config.Boot_error.key = "DEFAULT_TEAM_SLUG";
                code = "invalid_team_slug";
                message = msg;
              };
            ])

let decode_posts_per_page src =
  match Camavel.Config.Source.optional_nonempty src ~key:"POSTS_PER_PAGE" with
  | None -> Ok 20
  | Some raw -> (
      match int_of_string_opt raw with
      | Some n when n >= 1 && n <= 100 -> Ok n
      | _ ->
          Error
            [
              {
                Camavel.Config.Boot_error.key = "POSTS_PER_PAGE";
                code = "invalid_int_range";
                message =
                  Printf.sprintf
                    "POSTS_PER_PAGE must be an integer between 1 and 100 (got \
                     %S)"
                    raw;
              };
            ])

let decode src =
  let open Camavel.Config.Source.Syntax in
  let+ framework = Camavel.Config.decode src
  and+ default_team_slug = decode_team_slug src
  and+ posts_per_page = decode_posts_per_page src in
  { framework; default_team_slug; posts_per_page }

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
