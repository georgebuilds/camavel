let () =
  let routes = Shared.Web_paths.all_meta @ Shared.Api_paths.all_meta in
  Printf.printf "{\"schemaVersion\":1,\"routeCount\":%d}\n" (List.length routes)
