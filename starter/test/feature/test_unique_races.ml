(* MIT License. Dual-dialect concurrent unique-constraint race tests (SQLite 3 WAL & PostgreSQL 16). *)

module D = Starter_app.Domain
module Fe = Camavel_http.Field_errors
module Ids = Starter_shared.Ids

let migrations_dir () =
  let candidates =
    [
      "starter/database/migrations";
      "../../database/migrations";
      "../database/migrations";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some d -> d
  | None -> failwith "Could not locate starter/database/migrations"

let must_ok = function Ok v -> v | Error msg -> Alcotest.fail msg

let select_one_req =
  Caqti_request.Infix.((Caqti_type.unit ->! Caqti_type.int) @@ "SELECT 1")

let test_concurrent_email_and_slug_races _dialect pool =
  Starter_test_support.Factories.reset_sequences ();
  Eio_main.run @@ fun _stdenv ->
  (* 1. Concurrent UNIQUE (email) registration race via Accounts.register_user_tx *)
  let email = must_ok (D.Email.parse "  Race.User@Example.COM ") in
  let u1_id =
    must_ok (Ids.User_id.of_string "31000000-0000-4000-8000-000000000001")
  in
  let u2_id =
    must_ok (Ids.User_id.of_string "31000000-0000-4000-8000-000000000002")
  in
  let run_register uid =
    Camavel_db.Tx.transaction pool (fun tx ->
        let res =
          Starter_app.Models.Accounts.register_user_tx tx ~id:uid ~email
            ~password_hash:"$argon2id$v=19$m=1024,t=1,p=1$c2FsdA$hash" ()
        in
        (* Follow-up SQL inside the same outer Tx proves PG is NOT in 25P02 aborted state *)
        let health =
          Camavel_db.Query.find ~name:"test.tx_health_after_email_savepoint" tx
            select_one_req ()
        in
        Alcotest.(check int) "outer tx healthy after savepoint" 1 health;
        res)
  in
  let r1, r2 =
    Eio.Fiber.pair (fun () -> run_register u1_id) (fun () -> run_register u2_id)
  in
  let ok_users, email_errs =
    List.fold_left
      (fun (oks, errs) -> function
        | Ok u -> (u :: oks, errs) | Error fe -> (oks, fe :: errs))
      ([], []) [ r1; r2 ]
  in
  Alcotest.(check int) "exactly 1 user inserted" 1 (List.length ok_users);
  Alcotest.(check int) "exactly 1 email field error" 1 (List.length email_errs);
  Alcotest.(check bool)
    "field error targets email" true
    (Fe.for_field "email" (List.hd email_errs) <> []);
  let winner = List.hd ok_users in

  (* 2. Concurrent UNIQUE (team_slug, slug) post creation race via Publishing.create_post_tx *)
  let team_slug = must_ok (D.Team_slug.parse "acme") in
  let p1_id =
    must_ok (Ids.Post_id.of_string "41000000-0000-4000-8000-000000000001")
  in
  let p2_id =
    must_ok (Ids.Post_id.of_string "41000000-0000-4000-8000-000000000002")
  in
  let input : D.Posts.create_input =
    {
      title = must_ok (D.Posts.Post_title.parse "Concurrent Post");
      slug = must_ok (D.Posts.Post_slug.parse "shared-race-slug");
      subtitle = None;
      body = must_ok (D.Posts.Post_body.parse "Race test body.");
      publish_now = false;
    }
  in
  let run_create pid =
    Camavel_db.Tx.transaction pool (fun tx ->
        let res =
          Starter_app.Models.Publishing.create_post_tx tx
            ~now_iso:"2026-12-05T10:00:00Z" ~id:pid ~team_slug
            ~author_id:winner.id input
        in
        let health =
          Camavel_db.Query.find ~name:"test.tx_health_after_slug_savepoint" tx
            select_one_req ()
        in
        Alcotest.(check int) "outer tx healthy after slug savepoint" 1 health;
        res)
  in
  let pr1, pr2 =
    Eio.Fiber.pair (fun () -> run_create p1_id) (fun () -> run_create p2_id)
  in
  let ok_posts, slug_errs =
    List.fold_left
      (fun (oks, errs) -> function
        | Ok p -> (p :: oks, errs) | Error fe -> (oks, fe :: errs))
      ([], []) [ pr1; pr2 ]
  in
  Alcotest.(check int) "exactly 1 post inserted" 1 (List.length ok_posts);
  Alcotest.(check int) "exactly 1 slug field error" 1 (List.length slug_errs);
  Alcotest.(check bool)
    "field error targets slug" true
    (Fe.for_field "slug" (List.hd slug_errs) <> []);
  let winning_post = List.hd ok_posts in

  (* 3. Unrelated unique constraint violation (duplicate primary key id) is NOT masked *)
  let distinct_slug_input : D.Posts.create_input =
    {
      input with
      slug = must_ok (D.Posts.Post_slug.parse "unrelated-pk-collision");
    }
  in
  let reraised =
    try
      ignore
        (Camavel_db.Tx.transaction pool (fun tx ->
             Starter_app.Models.Publishing.create_post_tx tx
               ~now_iso:"2026-12-05T10:01:00Z" ~id:winning_post.id ~team_slug
               ~author_id:winner.id distinct_slug_input));
      false
    with Camavel_db.Error.Db_error _ -> true
  in
  Alcotest.(check bool)
    "unrelated primary-key violation is re-raised unmasked" true reraised

let () =
  let mdir = migrations_dir () in
  Alcotest.run "test_unique_races"
    [
      ( "unique_races",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "concurrent email and slug races translate cleanly without 25P02 and \
           re-raise unrelated constraints"
          test_concurrent_email_and_slug_races );
    ]
