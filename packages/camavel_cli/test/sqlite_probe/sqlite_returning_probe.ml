let () =
  print_string
    (if Camavel_db.Pool.sqlite_version_supported () then "true" else "false")
