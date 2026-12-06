let () =
  let is_macos =
    Sys.file_exists "/System/Library/CoreServices/SystemVersion.plist"
  in
  if Sys.unix && not is_macos then
    print_endline "(-ccopt -Wl,--no-as-needed -cclib -largon2)"
  else
    print_endline "()"
