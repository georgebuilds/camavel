let test_starter_kernel () =
  Alcotest.(check string)
    "app_name" "camavel-starter"
    (Camavel.Application.app_name Starter_app.Kernel.app);
  Alcotest.(check int)
    "registered routes"
    (List.length Starter_app.Application.route_meta)
    (List.length (Camavel.Application.routes Starter_app.Kernel.app));
  Alcotest.(check int)
    "registered migration sources" 1
    (List.length (Camavel.Application.migration_sources Starter_app.Kernel.app));
  Alcotest.(check string)
    "canary team slug" "acme-core" Starter_shared.Canary.sample_team_slug;
  Alcotest.(check (option string))
    "canary patch result" (Some "published")
    Starter_shared.Canary.sample_patch_result

let test_runtime_shims_and_argon2 () =
  Camavel.ensure_runtime_shims ();
  let encoded_len =
    Argon2.encoded_len ~t_cost:1 ~m_cost:1024 ~parallelism:1 ~salt_len:16
      ~hash_len:32 ~kind:Argon2.ID
  in
  match
    Argon2.ID.hash_encoded ~t_cost:1 ~m_cost:1024 ~parallelism:1 ~pwd:"secret"
      ~salt:"0123456789abcdef" ~hash_len:32 ~encoded_len
  with
  | Ok encoded -> (
      let raw = Argon2.ID.encoded_to_string encoded in
      Alcotest.(check bool)
        "argon2id prefix" true
        (String.starts_with ~prefix:"$argon2id$" raw);
      match Argon2.ID.verify ~encoded ~pwd:"secret" with
      | Ok true -> ()
      | Ok false -> Alcotest.fail "Argon2id verify returned false"
      | Error err ->
          Alcotest.fail
            ("Argon2id verify failed: " ^ Argon2.ErrorCodes.message err))
  | Error err ->
      Alcotest.fail ("Argon2id hash failed: " ^ Argon2.ErrorCodes.message err)

let () =
  Alcotest.run "starter_smoke_test"
    [
      ( "starter",
        [
          Alcotest.test_case "kernel and shared canary" `Quick
            test_starter_kernel;
          Alcotest.test_case "bytecode shim and argon2id preload" `Quick
            test_runtime_shims_and_argon2;
        ] );
    ]
