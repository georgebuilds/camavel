let pkg_config_lib_dirs () =
  let tmp = Filename.temp_file "camavel_argon2_pc_" ".txt" in
  let cmd =
    Printf.sprintf "pkg-config --libs-only-L libargon2 > %s 2>/dev/null"
      (Filename.quote tmp)
  in
  let rc = Sys.command cmd in
  let out =
    if rc = 0 && Sys.file_exists tmp then (
      let ic = open_in tmp in
      let buf = Buffer.create 64 in
      (try
         while true do
           Buffer.add_string buf (input_line ic);
           Buffer.add_char buf ' '
         done
       with End_of_file -> ());
      close_in ic;
      Buffer.contents buf)
    else ""
  in
  (try Sys.remove tmp with _ -> ());
  String.split_on_char ' ' (String.trim out)
  |> List.map String.trim
  |> List.filter (fun s -> String.length s > 2 && s.[0] = '-' && s.[1] = 'L')

let () =
  let is_macos =
    Sys.file_exists "/System/Library/CoreServices/SystemVersion.plist"
  in
  if Sys.unix && not is_macos then
    let lib_dirs =
      match pkg_config_lib_dirs () with
      | _ :: _ as dirs -> dirs
      | [] ->
          if
            Sys.file_exists "/usr/local/lib/libargon2.so"
            || Sys.file_exists "/usr/local/lib/libargon2.so.1"
          then [ "-L/usr/local/lib" ]
          else []
    in
    let dir_flags = List.concat_map (fun d -> [ "-cclib"; d ]) lib_dirs in
    let all_flags =
      [ "-ccopt"; "-Wl,--no-as-needed" ] @ dir_flags @ [ "-cclib"; "-largon2" ]
    in
    Printf.printf "(%s)\n" (String.concat " " all_flags)
  else print_endline "()"
