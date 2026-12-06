(* Verifies Camavel_db.Query.Batch_loader (Publishing.load_authors) loads
   authors for 25 posts in exactly 2 SQL queries (0 queries on an empty list)
   under Camavel_test.Query_counter.with_max_queries ~max:2, and that an
   unbatched per-post query loop raises Query_budget_exceeded listing all 26
   executed query names. *)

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

let test_batch_loader_and_n_plus_1 _dialect pool =
  Starter_test_support.Factories.reset_sequences ();
  let authors =
    List.init 5 (fun _ ->
        Starter_test_support.Factories.User_factory.create pool)
  in
  let author_arr = Array.of_list authors in
  for i = 0 to 24 do
    let author = author_arr.(i mod 5) in
    ignore
      (Starter_test_support.Factories.Post_factory.create ~author_id:author.id
         ~status:(`Published "2026-01-10T00:00:00Z") pool)
  done;

  (* 1. Empty list executes 0 SQL queries *)
  let empty_res, empty_summary =
    Camavel_test.Query_counter.with_counter (fun () ->
        Starter_app.Models.Publishing.load_authors pool [])
  in
  Alcotest.(check int) "empty list returns 0 pairs" 0 (List.length empty_res);
  Alcotest.(check int)
    "empty list executes 0 queries" 0 empty_summary.total_count;

  (* 2. Batched load of 25 posts + authors executes in <= 2 SQL queries (1 keyset + 1 IN batch) *)
  let paired, batched_summary =
    Camavel_test.Query_counter.with_counter (fun () ->
        Camavel_test.Query_counter.with_max_queries
          ~label:"batched_posts_authors" ~max:2 (fun () ->
            let page =
              Starter_app.Models.Publishing.list_posts_keyset ~per_page:25 pool
            in
            Starter_app.Models.Publishing.load_authors pool page.items))
  in
  Alcotest.(check int) "25 posts returned" 25 (List.length paired);
  Alcotest.(check int) "exact 2 SQL queries" 2 batched_summary.total_count;
  List.iter
    (fun ((post : Starter_app.Models.Publishing.post), author_opt) ->
      match author_opt with
      | None -> Alcotest.fail "Expected loaded author for post"
      | Some (u : Starter_app.Models.Accounts.user) ->
          Alcotest.(check bool)
            "author id matches post.author_id" true
            (Starter_shared.Ids.User_id.equal post.author_id u.id))
    paired;

  (* 3. Unbatched per-post query loop raises Query_budget_exceeded with all 26 queries *)
  let exceeded_ok =
    try
      ignore
        (Camavel_test.Query_counter.with_max_queries ~label:"unbatched_n_plus_1"
           ~max:2 (fun () ->
             let page =
               Starter_app.Models.Publishing.list_posts_keyset ~per_page:25 pool
             in
             List.map
               (fun (p : Starter_app.Models.Publishing.post) ->
                 (p, Starter_app.Models.Accounts.find_by_id pool p.author_id))
               page.items));
      false
    with
    | Camavel_test.Query_counter.Query_budget_exceeded
        { max_queries; actual_queries; queries; _ }
    ->
      max_queries = 2 && actual_queries = 26
      && List.length queries = 26
      && List.for_all
           (fun (q : Camavel_test.Query_counter.recorded_query) ->
             String.length q.query_name > 0)
           queries
  in
  Alcotest.(check bool)
    "unbatched loop raises Query_budget_exceeded listing all 26 queries" true
    exceeded_ok

let () =
  let mdir = migrations_dir () in
  Alcotest.run "models_and_n_plus_1"
    [
      ( "batch_loader",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "Publishing.load_authors executes 2 queries for 25 posts and catches \
           N+1 (26)"
          test_batch_loader_and_n_plus_1 );
    ]
