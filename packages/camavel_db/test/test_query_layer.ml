(* Verifies find_or_fail, Record_not_found, Db_error query_name attribution,
   composable Query.Scope, unsafe identifier rejection, and 55-record offset &
   keyset pagination with mid-walk insertion stability on SQLite 3 and PG 16. *)

let migrations_dir () =
  let candidates =
    [
      "starter/database/migrations";
      "../../../starter/database/migrations";
      "../../starter/database/migrations";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some d -> d
  | None -> failwith "Could not locate starter/database/migrations"

let insert_user_req dialect =
  match dialect with
  | Camavel_db.Dialect.Postgres ->
      Caqti_request.Infix.(
        Caqti_type.(t3 string string string) ->. Caqti_type.unit)
        ~oneshot:true
        "INSERT INTO users (id, email, password_hash) VALUES (?::uuid, ?, ?)"
  | Camavel_db.Dialect.Sqlite ->
      Caqti_request.Infix.(
        Caqti_type.(t3 string string string) ->. Caqti_type.unit)
        ~oneshot:true
        "INSERT INTO users (id, email, password_hash) VALUES (?, ?, ?)"

let find_user_email_req dialect =
  match dialect with
  | Camavel_db.Dialect.Postgres ->
      Caqti_request.Infix.(Caqti_type.string ->? Caqti_type.string)
        ~oneshot:true "SELECT email FROM users WHERE id = ?::uuid"
  | Camavel_db.Dialect.Sqlite ->
      Caqti_request.Infix.(Caqti_type.string ->? Caqti_type.string)
        ~oneshot:true "SELECT email FROM users WHERE id = ?"

let insert_post_ts_req dialect =
  match dialect with
  | Camavel_db.Dialect.Postgres ->
      Caqti_request.Infix.(
        Caqti_type.(
          t2 (t4 string string string string) (t4 string string string string))
        ->. Caqti_type.unit)
        ~oneshot:true
        "INSERT INTO posts (id, team_slug, author_id, slug, title, body, \
         status, created_at) VALUES (?::uuid, ?, ?::uuid, ?, ?, ?, ?, \
         ?::text::timestamptz)"
  | Camavel_db.Dialect.Sqlite ->
      Caqti_request.Infix.(
        Caqti_type.(
          t2 (t4 string string string string) (t4 string string string string))
        ->. Caqti_type.unit)
        ~oneshot:true
        "INSERT INTO posts (id, team_slug, author_id, slug, title, body, \
         status, created_at) VALUES (?, ?, ?, ?, ?, ?, ?, ?)"

let test_find_or_fail_and_error_attribution dialect pool =
  let u1 = "50000000-0000-4000-8000-000000000001" in
  let missing = "50000000-0000-4000-8000-000000000999" in
  let _ =
    Camavel_db.Tx.transaction pool (fun tx ->
        Camavel_db.Query.exec ~name:"seed.u1" tx (insert_user_req dialect)
          (u1, "found@camavel.test", "hash");
        let found =
          Camavel_db.Query.find_or_fail ~name:"tx.find_present" ~resource:"user"
            ~id:u1 tx
            (find_user_email_req dialect)
            u1
        in
        Alcotest.(check bool)
          "Tx.find_or_fail present" true
          (found = Ok "found@camavel.test");
        let not_found =
          Camavel_db.Query.find_or_fail ~name:"tx.find_missing" ~resource:"user"
            ~id:missing tx
            (find_user_email_req dialect)
            missing
        in
        Alcotest.(check bool)
          "Tx.find_or_fail missing" true
          (not_found
          = Error
              (`Not_found { Camavel_db.Error.resource = "user"; id = missing })
          );
        Ok ())
  in
  let pool_found =
    Camavel_db.Query.On_pool.find_or_fail ~name:"pool.find_present"
      ~resource:"user" ~id:u1 pool
      (find_user_email_req dialect)
      u1
  in
  Alcotest.(check bool)
    "On_pool.find_or_fail present" true
    (pool_found = Ok "found@camavel.test");
  let pool_missing =
    Camavel_db.Query.On_pool.find_or_fail ~name:"pool.find_missing"
      ~resource:"user" ~id:missing pool
      (find_user_email_req dialect)
      missing
  in
  Alcotest.(check bool)
    "On_pool.find_or_fail missing" true
    (pool_missing
    = Error (`Not_found { Camavel_db.Error.resource = "user"; id = missing }));
  let exn_ok =
    try
      ignore
        (Camavel_db.Query.On_pool.find_or_fail_exn ~name:"pool.find_exn"
           ~resource:"user" ~id:missing pool
           (find_user_email_req dialect)
           missing);
      false
    with Camavel_db.Error.Record_not_found nf ->
      nf.resource = "user" && nf.id = missing
  in
  Alcotest.(check bool) "find_or_fail_exn raises Record_not_found" true exn_ok;
  let bad_req =
    Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int)
      ~oneshot:true "SELECT nonexistent_col FROM users"
  in
  let attr_ok =
    try
      ignore
        (Camavel_db.Query.On_pool.find ~name:"custom.broken_query" pool bad_req
           ());
      false
    with Camavel_db.Error.Db_error { query_name; _ } ->
      query_name = Some "custom.broken_query"
  in
  Alcotest.(check bool) "Db_error preserves query_name" true attr_ok

let test_scope_composition_and_injection dialect pool =
  (* Reject unsafe column identifiers *)
  List.iter
    (fun bad ->
      let rejected =
        try
          ignore
            (Camavel_db.Query.Scope.order_by ~column:bad
               Camavel_db.Query.Scope.Desc Camavel_db.Query.Scope.empty);
          false
        with Invalid_argument _ -> true
      in
      Alcotest.(check bool) ("rejects unsafe column " ^ bad) true rejected)
    [
      "";
      "created_at; DROP TABLE posts";
      "1bad";
      "posts..id";
      "posts.";
      "id DESC";
    ];
  let u1 = "51000000-0000-4000-8000-000000000001" in
  let _ =
    Camavel_db.Tx.transaction pool (fun tx ->
        Camavel_db.Query.exec ~name:"seed.u1" tx (insert_user_req dialect)
          (u1, "scope@camavel.test", "hash");
        let rows =
          [
            ( "51000000-0000-4000-8000-000000000011",
              "acme",
              "s1",
              "published",
              "2026-01-01T00:00:01.000000Z" );
            ( "51000000-0000-4000-8000-000000000012",
              "acme",
              "s2",
              "draft",
              "2026-01-01T00:00:02.000000Z" );
            ( "51000000-0000-4000-8000-000000000013",
              "beta",
              "s3",
              "published",
              "2026-01-01T00:00:03.000000Z" );
            ( "51000000-0000-4000-8000-000000000014",
              "acme",
              "s4",
              "published",
              "2026-01-01T00:00:04.000000Z" );
          ]
        in
        List.iter
          (fun (id, team, slug, status, ts) ->
            Camavel_db.Query.exec ~name:"seed.post" tx
              (insert_post_ts_req dialect)
              ((id, team, u1, slug), ("Title " ^ slug, "Body", status, ts)))
          rows;
        Ok ())
  in
  let module S = Camavel_db.Query.Scope in
  let scope =
    S.all
      [
        S.where "posts.team_slug = ?" Caqti_type.string "acme";
        S.where_raw "posts.status = 'published'";
        S.where_opt
          (fun slug -> S.where "posts.slug <> ?" Caqti_type.string slug)
          None;
      ]
    |> S.order_by ~column:"posts.created_at" S.Desc
  in
  let page =
    Camavel_db.Query.Page.paginate_offset ~name:"scope.test" pool
      ~select_columns:"slug" ~from_table:"posts" ~row_type:Caqti_type.string
      ~decode:Option.some ~scope ~page:1 ~per_page:10
  in
  Alcotest.(check (list string))
    "composed scope filters and orders" [ "s4"; "s1" ] page.items;
  let scope_with_opt =
    S.and_ scope
      (S.where_opt
         (fun slug -> S.where "posts.slug = ?" Caqti_type.string slug)
         (Some "s1"))
  in
  let page2 =
    Camavel_db.Query.Page.paginate_offset ~name:"scope.opt" pool
      ~select_columns:"slug" ~from_table:"posts" ~row_type:Caqti_type.string
      ~decode:Option.some ~scope:scope_with_opt ~page:1 ~per_page:10
  in
  Alcotest.(check (list string)) "where_opt Some applied" [ "s1" ] page2.items

let test_55_record_offset_and_keyset_pagination dialect pool =
  let u1 = "52000000-0000-4000-8000-000000000001" in
  let _ =
    Camavel_db.Tx.transaction pool (fun tx ->
        Camavel_db.Query.exec ~name:"seed.u1" tx (insert_user_req dialect)
          (u1, "page@camavel.test", "hash");
        for i = 1 to 55 do
          let id = Printf.sprintf "52000000-0000-4000-8000-%012d" i in
          (* Deliberate ties every 5 records to exercise tie-breaker ID *)
          let bucket = (i - 1) / 5 in
          let ts = Printf.sprintf "2026-01-01T00:%02d:00.000000Z" bucket in
          Camavel_db.Query.exec ~name:"seed.55" tx
            (insert_post_ts_req dialect)
            ( (id, "acme", u1, Printf.sprintf "p-%02d" i),
              (Printf.sprintf "Post %02d" i, "Body", "published", ts) )
        done;
        Ok ())
  in
  let select_columns =
    match dialect with
    | Camavel_db.Dialect.Postgres ->
        "id::text, slug, to_char(created_at AT TIME ZONE 'UTC', \
         'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"')"
    | Camavel_db.Dialect.Sqlite -> "id, slug, created_at"
  in
  let row_type = Caqti_type.(t3 string string string) in
  let scope =
    Camavel_db.Query.Scope.empty
    |> Camavel_db.Query.Scope.order_by ~column:"created_at"
         Camavel_db.Query.Scope.Desc
    |> Camavel_db.Query.Scope.order_by ~column:"id" Camavel_db.Query.Scope.Desc
  in
  (* 1. Multi-page offset walk over 55 records (per_page = 12 -> 5 pages) *)
  let offset_seen = ref [] in
  let rec walk_offset p =
    let pg =
      Camavel_db.Query.Page.paginate_offset ~name:"walk.offset" pool
        ~select_columns ~from_table:"posts" ~row_type ~decode:Option.some ~scope
        ~page:p ~per_page:12
    in
    Alcotest.(check int) "total_count = 55" 55 pg.total_count;
    Alcotest.(check int) "total_pages = 5" 5 pg.total_pages;
    offset_seen := !offset_seen @ List.map (fun (id, _, _) -> id) pg.items;
    if pg.has_next then walk_offset (p + 1)
  in
  walk_offset 1;
  Alcotest.(check int) "offset total visited = 55" 55 (List.length !offset_seen);
  let beyond =
    Camavel_db.Query.Page.paginate_offset ~name:"walk.beyond" pool
      ~select_columns ~from_table:"posts" ~row_type ~decode:Option.some ~scope
      ~page:max_int ~per_page:12
  in
  Alcotest.(check int) "huge page is empty" 0 (List.length beyond.items);
  Alcotest.(check int) "huge page keeps the total" 55 beyond.total_count;
  Alcotest.(check bool) "huge page is last" false beyond.has_next;
  let unique_offset = List.sort_uniq String.compare !offset_seen in
  Alcotest.(check int) "offset 0 duplicates" 55 (List.length unique_offset);

  (* 2. Keyset walk over 55 records WITH mid-walk insertion of 3 newer rows *)
  let keyset_seen = ref [] in
  let inserted_midwalk = ref false in
  let rec walk_keyset after =
    let pg =
      Camavel_db.Query.Page.paginate_keyset ~name:"walk.keyset"
        ~id_pg_cast:"uuid" ~sort_pg_cast:"text::timestamptz" pool
        ~select_columns ~from_table:"posts" ~sort_column:"created_at"
        ~id_column:"id" ~direction:Camavel_db.Query.Scope.Desc ~row_type
        ~decode:Option.some
        ~cursor_of_item:(fun (id, _slug, created_at) -> (created_at, id))
        ~scope:Camavel_db.Query.Scope.empty ~after ~per_page:12
    in
    (* Verify cursor round-trip *)
    (match pg.next_cursor with
    | None -> ()
    | Some c -> (
        let encoded = Camavel_db.Query.Page.Cursor.to_string c in
        match Camavel_db.Query.Page.Cursor.of_string encoded with
        | Ok c2 ->
            Alcotest.(check string)
              "cursor roundtrip" encoded
              (Camavel_db.Query.Page.Cursor.to_string c2)
        | Error msg -> Alcotest.fail ("Cursor decode failed: " ^ msg)));
    keyset_seen := !keyset_seen @ List.map (fun (id, _, _) -> id) pg.items;
    if not !inserted_midwalk then (
      inserted_midwalk := true;
      let _ =
        Camavel_db.Tx.transaction pool (fun tx ->
            for k = 1 to 3 do
              let id = Printf.sprintf "52999999-0000-4000-8000-%012d" k in
              let ts = Printf.sprintf "2026-02-01T00:%02d:00.000000Z" k in
              Camavel_db.Query.exec ~name:"seed.midwalk" tx
                (insert_post_ts_req dialect)
                ( (id, "acme", u1, Printf.sprintf "new-%d" k),
                  ("New", "Body", "published", ts) )
            done;
            Ok ())
      in
      ());
    if pg.has_more then walk_keyset pg.next_cursor
  in
  walk_keyset None;
  Alcotest.(check int)
    "keyset visited all 55 original records without duplicates or drops" 55
    (List.length !keyset_seen);
  Alcotest.(check (list string))
    "keyset exact same ordering as offset walk" !offset_seen !keyset_seen;

  (* Filtered decode preserves has_more = true when raw_rows > per_page *)
  let filtered_page =
    Camavel_db.Query.Page.paginate_keyset pool ~select_columns
      ~from_table:"posts" ~sort_column:"created_at" ~id_column:"id"
      ~sort_pg_cast:"text::timestamptz" ~id_pg_cast:"uuid"
      ~direction:Camavel_db.Query.Scope.Desc
      ~row_type:Caqti_type.(t3 string string string)
      ~decode:(fun (id, slug, ts) ->
        if slug = "post-054" then None else Some (id, slug, ts))
      ~cursor_of_item:(fun (id, _, ts) -> (ts, id))
      ~scope:Camavel_db.Query.Scope.empty ~after:None ~per_page:5
  in
  Alcotest.(check bool)
    "filtered row still keeps has_more = true" true filtered_page.has_more;
  Alcotest.(check bool)
    "filtered row still emits next_cursor" true
    (Option.is_some filtered_page.next_cursor);

  (* On_tx pagination runs inside Tx.transaction without Nested_pool_checkout *)
  let tx_offset_count, tx_keyset_more =
    Result.get_ok
      (Camavel_db.Tx.transaction pool (fun tx ->
           let off =
             Camavel_db.Query.Page.On_tx.paginate_offset tx ~select_columns
               ~from_table:"posts"
               ~row_type:Caqti_type.(t3 string string string)
               ~decode:Option.some ~scope ~page:1 ~per_page:5
           in
           let ks =
             Camavel_db.Query.Page.On_tx.paginate_keyset tx ~select_columns
               ~from_table:"posts" ~sort_column:"created_at" ~id_column:"id"
               ~sort_pg_cast:"text::timestamptz" ~id_pg_cast:"uuid"
               ~direction:Camavel_db.Query.Scope.Desc
               ~row_type:Caqti_type.(t3 string string string)
               ~decode:Option.some
               ~cursor_of_item:(fun (id, _, ts) -> (ts, id))
               ~scope:Camavel_db.Query.Scope.empty ~after:None ~per_page:5
           in
           Ok (off.total_count, ks.has_more)))
  in
  Alcotest.(check bool)
    "On_tx.paginate_offset total >= 55" true (tx_offset_count >= 55);
  Alcotest.(check bool) "On_tx.paginate_keyset has_more" true tx_keyset_more;

  (* Invalid from_table and pg casts raise Invalid_argument *)
  (match
     Camavel_db.Query.Page.paginate_offset pool ~select_columns
       ~from_table:"posts; DROP TABLE users"
       ~row_type:Caqti_type.(t3 string string string)
       ~decode:Option.some ~scope ~page:1 ~per_page:5
   with
  | exception Invalid_argument _ -> ()
  | _ -> Alcotest.fail "Expected Invalid_argument for unsafe from_table");
  match
    Camavel_db.Query.Batch_loader.in_clause_request
      ~pg_elem_cast:"uuid; DROP TABLE users"
      ~select_prefix:"SELECT id FROM posts" ~in_column:"id"
      ~row_type:Caqti_type.string [ "a" ] ()
  with
  | exception Invalid_argument _ -> ()
  | _ -> Alcotest.fail "Expected Invalid_argument for unsafe pg_elem_cast"

let () =
  let mdir = migrations_dir () in
  Alcotest.run "query_layer"
    [
      ( "find_or_fail",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "find_or_fail, find_or_fail_exn, and query_name attribution"
          test_find_or_fail_and_error_attribution );
      ( "scope",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "composable Scope.t and unsafe column rejection"
          test_scope_composition_and_injection );
      ( "pagination",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "55-record offset and keyset pagination with mid-walk insert \
           stability"
          test_55_record_offset_and_keyset_pagination );
    ]
