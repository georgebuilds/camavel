type resolution = {
  library_dirs : string list;
  pkgconfig_dirs : string list;
  include_dirs : string list;
  bin_dirs : string list;
}

let default_is_macos () =
  Sys.file_exists "/System/Library/CoreServices/SystemVersion.plist"

let default_dir_exists path =
  try Sys.file_exists path && Sys.is_directory path with Sys_error _ -> false

let dedup_preserve_order items =
  let seen = Hashtbl.create (List.length items) in
  List.filter
    (fun item ->
      if String.length item = 0 || Hashtbl.mem seen item then false
      else (
        Hashtbl.add seen item ();
        true))
    items

let formulae = [ "libpq"; "sqlite"; "argon2"; "libffi" ]

let collect_existing ~dir_exists candidates =
  candidates |> List.filter dir_exists |> dedup_preserve_order

let detect ?is_macos ?probe_roots ?(dir_exists = default_dir_exists) () =
  let running_macos =
    match is_macos with Some flag -> flag | None -> default_is_macos ()
  in
  if not running_macos then
    { library_dirs = []; pkgconfig_dirs = []; include_dirs = []; bin_dirs = [] }
  else
    let roots =
      match probe_roots with
      | Some rs -> rs
      | None -> [ "/opt/homebrew"; "/usr/local" ]
    in
    let formula_paths suffix =
      List.concat_map
        (fun root ->
          List.map
            (fun formula ->
              Filename.concat
                (Filename.concat (Filename.concat root "opt") formula)
                suffix)
            formulae
          @ [ Filename.concat root suffix ])
        roots
    in
    {
      library_dirs = collect_existing ~dir_exists (formula_paths "lib");
      pkgconfig_dirs =
        collect_existing ~dir_exists (formula_paths "lib/pkgconfig");
      include_dirs = collect_existing ~dir_exists (formula_paths "include");
      bin_dirs = collect_existing ~dir_exists (formula_paths "bin");
    }

let split_path_value raw =
  String.split_on_char ':' raw |> List.filter (fun seg -> String.length seg > 0)

let merge_path_var ~key ~prepend env =
  match prepend with
  | [] -> env
  | dirs ->
      let existing =
        match List.assoc_opt key env with
        | Some raw -> split_path_value raw
        | None -> []
      in
      let merged = dedup_preserve_order (dirs @ existing) in
      let value = String.concat ":" merged in
      let found = ref false in
      let updated =
        List.map
          (fun (k, v) ->
            if String.equal k key then (
              found := true;
              (k, value))
            else (k, v))
          env
      in
      if !found then updated else updated @ [ (key, value) ]

let apply_to_env res env =
  env
  |> merge_path_var ~key:"LIBRARY_PATH" ~prepend:res.library_dirs
  |> merge_path_var ~key:"PKG_CONFIG_PATH" ~prepend:res.pkgconfig_dirs
  |> merge_path_var ~key:"C_INCLUDE_PATH" ~prepend:res.include_dirs
  |> merge_path_var ~key:"PATH" ~prepend:res.bin_dirs

let parse_env_entry raw =
  match String.index_opt raw '=' with
  | None -> (raw, "")
  | Some idx ->
      ( String.sub raw 0 idx,
        String.sub raw (idx + 1) (String.length raw - idx - 1) )

let subprocess_env () =
  let base = Unix.environment () |> Array.to_list |> List.map parse_env_entry in
  let res = detect () in
  apply_to_env res base |> List.map (fun (k, v) -> k ^ "=" ^ v) |> Array.of_list
