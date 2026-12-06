type layout = Monorepo_starter | Standalone_app

type t = {
  layout : layout;
  dune_root : string;
  app_root : string;
  package_slug : string;
  shared_lib : string;
  shared_module : string;
  app_lib : string;
  app_module : string;
  worker_target : string;
  utop_target : string;
  migrations_dir : string;
  skills_dir : string;
}

let read_file_opt path =
  if not (Sys.file_exists path && not (Sys.is_directory path)) then None
  else
    try
      let ic = open_in_bin path in
      Fun.protect
        ~finally:(fun () -> close_in_noerr ic)
        (fun () ->
          let len = in_channel_length ic in
          Some (really_input_string ic len))
    with _ -> None

let extract_sexp_field ~field content =
  let needle = "(" ^ field in
  let nlen = String.length needle in
  let clen = String.length content in
  let is_ws c = c = ' ' || c = '\t' || c = '\n' || c = '\r' in
  let rec find i =
    if i + nlen >= clen then None
    else if String.sub content i nlen = needle && is_ws content.[i + nlen] then (
      let j = ref (i + nlen) in
      while !j < clen && is_ws content.[!j] do
        incr j
      done;
      let start = !j in
      while
        !j < clen
        && (not (is_ws content.[!j]))
        && content.[!j] <> ')'
        && content.[!j] <> '('
      do
        incr j
      done;
      if !j > start then
        let raw = String.sub content start (!j - start) in
        let cleaned =
          if
            String.length raw >= 2
            && raw.[0] = '"'
            && raw.[String.length raw - 1] = '"'
          then String.sub raw 1 (String.length raw - 2)
          else raw
        in
        Some cleaned
      else find (i + 1))
    else find (i + 1)
  in
  find 0

let module_name_of_lib lib =
  if String.length lib = 0 then "" else String.capitalize_ascii lib

let find_dune_project start_dir =
  let rec walk dir =
    let candidate = Filename.concat dir "dune-project" in
    if Sys.file_exists candidate && not (Sys.is_directory candidate) then
      Some dir
    else
      let parent = Filename.dirname dir in
      if String.equal parent dir then None else walk parent
  in
  walk start_dir

let detect ?start_dir () =
  let initial =
    match start_dir with
    | Some d when String.length (String.trim d) > 0 ->
        let trimmed = String.trim d in
        if Filename.is_relative trimmed then
          Filename.concat (Sys.getcwd ()) trimmed
        else trimmed
    | _ -> Sys.getcwd ()
  in
  let resolved_start = try Unix.realpath initial with _ -> initial in
  match find_dune_project resolved_start with
  | None ->
      Error
        (Printf.sprintf
           "Could not locate a Camavel project root (dune-project) starting \
            from %s."
           resolved_start)
  | Some dune_root ->
      let dune_project_content =
        Option.value ~default:""
          (read_file_opt (Filename.concat dune_root "dune-project"))
      in
      let package_slug =
        Option.value
          ~default:(Filename.basename dune_root)
          (extract_sexp_field ~field:"name" dune_project_content)
      in
      let is_monorepo =
        String.equal package_slug "camavel"
        && Sys.file_exists (Filename.concat dune_root "packages/camavel")
        && Sys.file_exists (Filename.concat dune_root "starter/app/dune")
      in
      if is_monorepo then
        let app_root = Filename.concat dune_root "starter" in
        Ok
          {
            layout = Monorepo_starter;
            dune_root;
            app_root;
            package_slug = "camavel";
            shared_lib = "starter_shared";
            shared_module = "Starter_shared";
            app_lib = "starter_app";
            app_module = "Starter_app";
            worker_target = "starter/bin/main.bc";
            utop_target = "starter/app";
            migrations_dir = Filename.concat app_root "database/migrations";
            skills_dir = Filename.concat app_root ".agents/skills";
          }
      else if
        Sys.file_exists (Filename.concat dune_root "app/dune")
        && Sys.file_exists (Filename.concat dune_root "bin/dune")
      then
        let app_dune =
          Option.value ~default:""
            (read_file_opt (Filename.concat dune_root "app/dune"))
        in
        let shared_dune =
          Option.value ~default:""
            (read_file_opt (Filename.concat dune_root "shared/dune"))
        in
        let snake_slug =
          String.map (fun c -> if c = '-' then '_' else c) package_slug
        in
        let app_lib =
          Option.value ~default:(snake_slug ^ "_app")
            (extract_sexp_field ~field:"name" app_dune)
        in
        let shared_lib =
          Option.value ~default:(snake_slug ^ "_shared")
            (extract_sexp_field ~field:"name" shared_dune)
        in
        Ok
          {
            layout = Standalone_app;
            dune_root;
            app_root = dune_root;
            package_slug;
            shared_lib;
            shared_module = module_name_of_lib shared_lib;
            app_lib;
            app_module = module_name_of_lib app_lib;
            worker_target = "bin/main.bc";
            utop_target = "app";
            migrations_dir = Filename.concat dune_root "database/migrations";
            skills_dir = Filename.concat dune_root ".agents/skills";
          }
      else
        Error
          (Printf.sprintf
             "Found dune-project at %s, but it does not contain a recognized \
              Camavel application layout (expected starter/app/dune or \
              app/dune + bin/dune)."
             dune_root)

let read_dotenv_var ?start_dir ~key () =
  let candidates =
    match detect ?start_dir () with
    | Ok ctx ->
        [
          Filename.concat ctx.app_root ".env";
          Filename.concat ctx.dune_root ".env";
          ".env";
        ]
    | Error _ -> [ ".env" ]
  in
  let rec try_paths seen = function
    | [] -> None
    | path :: rest -> (
        if List.mem path seen then try_paths seen rest
        else
          match read_file_opt path with
          | None -> try_paths (path :: seen) rest
          | Some contents -> (
              match Camavel.Dotenv.parse_string contents with
              | Error _ -> try_paths (path :: seen) rest
              | Ok pairs -> (
                  match List.assoc_opt key pairs with
                  | Some v when String.length (String.trim v) > 0 ->
                      Some (String.trim v)
                  | _ -> try_paths (path :: seen) rest)))
  in
  try_paths [] candidates
