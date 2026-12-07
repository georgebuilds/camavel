(* MIT License. Application binary discovery and process-image replacement for
   container-native CLI execution. *)

let find_project_root () =
  let rec walk dir =
    if Sys.file_exists (Filename.concat dir "dune-project") then Some dir
    else
      let parent = Filename.dirname dir in
      if String.equal parent dir then None else walk parent
  in
  walk (Sys.getcwd ())

let candidate_paths root =
  match Project_context.detect () with
  | Ok ctx
    when ctx.layout = Project_context.Monorepo_starter
         && ctx.frontend = Project_context.Melange_react ->
      [
        Filename.concat root "_build/default/starter-melange/bin/main.exe";
        Filename.concat root "_build/default/starter-melange/bin/main.bc";
        Filename.concat root "_build/default/starter/bin/main.exe";
        Filename.concat root "_build/default/starter/bin/main.bc";
        Filename.concat root "_build/default/starter-react/bin/main.exe";
        Filename.concat root "_build/default/starter-react/bin/main.bc";
      ]
  | Ok ctx
    when ctx.layout = Project_context.Monorepo_starter
         && ctx.frontend = Project_context.React_ts ->
      [
        Filename.concat root "_build/default/starter-react/bin/main.exe";
        Filename.concat root "_build/default/starter-react/bin/main.bc";
        Filename.concat root "_build/default/starter/bin/main.exe";
        Filename.concat root "_build/default/starter/bin/main.bc";
        Filename.concat root "_build/default/starter-melange/bin/main.exe";
        Filename.concat root "_build/default/starter-melange/bin/main.bc";
      ]
  | _ ->
      [
        Filename.concat root "_build/default/bin/main.exe";
        Filename.concat root "_build/default/bin/main.bc";
        Filename.concat root "_build/default/starter/bin/main.exe";
        Filename.concat root "_build/default/starter/bin/main.bc";
        Filename.concat root "_build/default/starter-react/bin/main.exe";
        Filename.concat root "_build/default/starter-react/bin/main.bc";
        Filename.concat root "_build/default/starter-melange/bin/main.exe";
        Filename.concat root "_build/default/starter-melange/bin/main.bc";
      ]

let container_fallback_paths =
  [ "./bin/main.exe"; "/usr/local/bin/camavel-web" ]

let is_existing_file path =
  try Sys.file_exists path && not (Sys.is_directory path)
  with Sys_error _ -> false

let resolve_app_binary ?app_bin () =
  let explicit =
    match app_bin with
    | Some p when String.length (String.trim p) > 0 -> Some (String.trim p)
    | _ -> (
        match Sys.getenv_opt "CAMAVEL_APP_BIN" with
        | Some p when String.length (String.trim p) > 0 -> Some (String.trim p)
        | _ -> None)
  in
  match explicit with
  | Some path ->
      if is_existing_file path then Ok path
      else Error (Printf.sprintf "App binary does not exist: %s" path)
  | None -> (
      let project_candidates =
        match find_project_root () with
        | None -> []
        | Some root -> candidate_paths root
      in
      let all_candidates = project_candidates @ container_fallback_paths in
      match List.find_opt is_existing_file all_candidates with
      | Some found -> Ok found
      | None -> (
          match find_project_root () with
          | None ->
              Error
                "Could not locate an application binary (checked \
                 CAMAVEL_APP_BIN, ./bin/main.exe, and \
                 /usr/local/bin/camavel-web). Set CAMAVEL_APP_BIN, pass \
                 --app-bin PATH, or run inside a project directory."
          | Some root ->
              Error
                (Printf.sprintf
                   "Could not find a built application executable under %s \
                    (_build/default/bin/main.exe or \
                    _build/default/starter/bin/main.exe). Run 'dune build' \
                    first, set CAMAVEL_APP_BIN, or pass --app-bin PATH."
                   root)))

let read_all ic =
  let buf = Buffer.create 512 in
  (try
     while true do
       Buffer.add_string buf (input_line ic);
       Buffer.add_char buf '\n'
     done
   with End_of_file -> ());
  Buffer.contents buf

let run_app_json ~app_bin ~args =
  let argv = Array.of_list (app_bin :: args) in
  let env = Native_env.subprocess_env () in
  try
    let ic_out, oc_in, ic_err = Unix.open_process_args_full app_bin argv env in
    close_out oc_in;
    let out_s = read_all ic_out in
    let err_s = read_all ic_err in
    let status = Unix.close_process_full (ic_out, oc_in, ic_err) in
    let code =
      match status with
      | Unix.WEXITED c -> c
      | Unix.WSIGNALED s -> 128 + s
      | Unix.WSTOPPED s -> 128 + s
    in
    let trimmed = String.trim out_s in
    if String.length trimmed = 0 then
      Error
        (Printf.sprintf
           "App introspection (%s) produced empty output (exit %d): %s" app_bin
           code (String.trim err_s))
    else
      match Yojson.Safe.from_string trimmed with
      | json -> Ok (code, json)
      | exception Yojson.Json_error msg ->
          Error
            (Printf.sprintf "Invalid JSON from app introspection (%s): %s"
               app_bin msg)
  with
  | Unix.Unix_error (err, _, _) ->
      Error
        (Printf.sprintf "Failed to execute app binary %s: %s" app_bin
           (Unix.error_message err))
  | Sys_error msg -> Error msg

let exec_app_subcommand ~app_bin ~flag ~args =
  let argv = Array.of_list (app_bin :: flag :: args) in
  let env = Native_env.subprocess_env () in
  Unix.execve app_bin argv env
