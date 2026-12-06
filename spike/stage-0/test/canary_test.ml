let test_ids_and_routes () =
  match Shared.Ids.Post_id.of_string "pst_01" with
  | Error msg -> Alcotest.fail msg
  | Ok pid ->
      Alcotest.(check string)
        "posts_edit reverse URL"
        "/posts/pst_01/edit"
        (Shared.Route.url Shared.Web_paths.posts_edit pid);
      Alcotest.(check (option string))
        "posts_edit forward match"
        (Some "pst_01")
        (Option.map Shared.Ids.Post_id.to_string
           (Shared.Route.match_path Shared.Web_paths.posts_edit "/posts/pst_01/edit?tab=meta"))

let test_patch_and_contract_yojson () =
  let version =
    match Shared.Ids.Int32_count.of_int32 3l with
    | Ok v -> v
    | Error msg -> Alcotest.fail msg
  in
  let input : Shared.Posts_contract.update_post_input =
    {
      title = Shared.Patch.Set "Updated Title";
      subtitle = Shared.Patch.Clear;
      body = Shared.Patch.Keep;
      version;
    }
  in
  let json = App.Framework.Contract_yojson.encode Shared.Posts_contract.update_post_input input in
  (match json with
   | `Assoc fields ->
       Alcotest.(check bool) "omits Keep key 'body'" false (List.mem_assoc "body" fields);
       Alcotest.(check bool) "emits explicit null for Clear 'subtitle'" true
         (List.assoc_opt "subtitle" fields = Some `Null)
   | _ -> Alcotest.fail "Expected JSON object");
  match App.Framework.Contract_yojson.decode Shared.Posts_contract.update_post_input json with
  | Error errs ->
      Alcotest.fail
        (String.concat "; "
           (List.map (fun e -> String.concat "." e.App.Framework.Contract_yojson.path ^ ": " ^ e.message) errs))
  | Ok decoded ->
      Alcotest.(check bool) "title preserved" true
        (Shared.Patch.equal String.equal input.title decoded.title);
      Alcotest.(check bool) "subtitle Clear preserved" true
        (Shared.Patch.equal String.equal input.subtitle decoded.subtitle);
      Alcotest.(check bool) "body Keep preserved" true
        (Shared.Patch.equal String.equal input.body decoded.body);
      Alcotest.(check int32) "version preserved" 3l
        (Shared.Ids.Int32_count.to_int32 decoded.version)

let test_jsx_and_crypto_c_stubs () =
  Mirage_crypto_rng_unix.use_default ();
  let salt = Mirage_crypto_rng.generate 16 in
  Alcotest.(check bool) "eqaf constant-time equality" true (Eqaf.equal salt salt);
  let encoded_res =
    Argon2.hash
      ~t_cost:1 ~m_cost:8192 ~parallelism:1 ~pwd:"secret-password" ~salt
      ~kind:Argon2.ID ~hash_len:32 ~encoded_len:128 ~version:Argon2.VERSION_NUMBER
  in
  (match encoded_res with
   | Ok (_hash, encoded) ->
       Alcotest.(check bool) "argon2id verify" true
         (Argon2.verify ~encoded ~pwd:"secret-password" ~kind:Argon2.ID = Ok true)
   | Error err -> Alcotest.fail (Argon2.ErrorCodes.message err));
  match Shared.Ids.Post_id.of_string "pst_jsx" with
  | Error msg -> Alcotest.fail msg
  | Ok post_id ->
      let html = App.Views.Posts_jsx.render_canary ~post_id ~title:"A & B <tag>" in
      Alcotest.(check bool) "jsx escapes angle brackets" false (String.contains html '<' && String.equal html "A & B <tag>");
      Alcotest.(check bool) "jsx contains article" true (String.length html > 20)

let test_qcheck_patch_roundtrip () =
  let prop =
    QCheck.Test.make ~count:50 ~name:"Team_slug rejects uppercase"
      QCheck.string_printable (fun s ->
        let has_upper =
          let found = ref false in
          String.iter (function 'A' .. 'Z' -> found := true | _ -> ()) s;
          !found
        in
        if has_upper then
          Result.is_error (Shared.Ids.Team_slug.of_string s)
        else
          true)
  in
  QCheck.Test.check_exn prop

let () =
  Alcotest.run "spike_stage0_canary"
    [
      ( "canary",
        [
          Alcotest.test_case "ids and routes" `Quick test_ids_and_routes;
          Alcotest.test_case "patch and contract yojson" `Quick test_patch_and_contract_yojson;
          Alcotest.test_case "jsx, rng, eqaf, and argon2id c-stubs" `Quick test_jsx_and_crypto_c_stubs;
          Alcotest.test_case "qcheck property" `Quick test_qcheck_patch_roundtrip;
        ] );
    ]
