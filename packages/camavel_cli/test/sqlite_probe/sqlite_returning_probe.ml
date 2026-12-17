let () =
  if Sqlite3.sqlite_version () >= 3_035_000 then print_string "true"
  else print_string "false"
