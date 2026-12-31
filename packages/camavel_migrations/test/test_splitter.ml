module Splitter = Camavel_migrations.Splitter

let test_basic_and_literals () =
  Alcotest.(check int)
    "atomic function and following query" 2
    (List.length
       (Splitter.split_statements
          "CREATE OR REPLACE FUNCTION f() RETURNS int LANGUAGE SQL BEGIN \
           ATOMIC SELECT CASE WHEN true THEN 1 END; SELECT 2; END; SELECT 3;"));
  let trigger =
    "CREATE TEMP TRIGGER log AFTER INSERT ON t BEGIN INSERT INTO audit \
     VALUES(CASE WHEN new.x = 1 THEN 'END;' ELSE 'no' END); /* END; */ UPDATE \
     t SET x=2; END; SELECT 1;"
  in
  Alcotest.(check int)
    "SQLite trigger and following query" 2
    (List.length (Splitter.split_statements trigger));
  let sql =
    {|
    CREATE TABLE items (
      id INT PRIMARY KEY,
      label TEXT DEFAULT 'a;b''c;d',
      esc TEXT DEFAULT E'x\';y\\;z',
      "col;name""x" TEXT
    );
    INSERT INTO items VALUES (1, 'hello;world', E'line1\';line2', 'ok');
    -- trailing comment with ; semicolon
    /* nested /* block; comment */ still; comment */
    |}
  in
  let stmts = Splitter.split_statements sql in
  Alcotest.(check int)
    "2 statements (trailing comments dropped)" 2 (List.length stmts);
  Alcotest.(check bool)
    "first statement preserves E-string semicolon" true
    (String.contains (List.nth stmts 0) ';');
  Alcotest.(check bool)
    "second statement preserves literal semicolon" true
    (String.contains (List.nth stmts 1) ';')

let test_dollar_quoted_and_nested_comments () =
  let sql =
    {|
    CREATE FUNCTION bump() RETURNS void AS $$
    BEGIN
      PERFORM 1;
      PERFORM 2;
    END;
    $$ LANGUAGE plpgsql;

    CREATE FUNCTION tagged() RETURNS text AS $fn_body$
    BEGIN
      RETURN 'a;b';
    END;
    $fn_body$ LANGUAGE plpgsql;

    /* outer /* inner ; */ ; still comment */
    SELECT $1;
    |}
  in
  let stmts = Splitter.split_statements sql in
  Alcotest.(check int) "3 statements" 3 (List.length stmts);
  Alcotest.(check bool)
    "untagged dollar block intact" true
    (List.nth stmts 0 |> fun s -> String.length s > 40);
  Alcotest.(check bool)
    "tagged dollar block intact" true
    (List.nth stmts 1 |> fun s -> String.length s > 40);
  Alcotest.(check bool)
    "positional $1 not confused with dollar tag" true
    (String.ends_with ~suffix:"SELECT $1" (List.nth stmts 2))

let test_crlf_checksum_and_directives () =
  let lf =
    "-- camavel: transaction=false\nCREATE INDEX CONCURRENTLY i ON t(a);\n"
  in
  let crlf =
    "-- camavel: transaction=false\r\nCREATE INDEX CONCURRENTLY i ON t(a);\r\n"
  in
  Alcotest.(check string)
    "CRLF and LF produce identical SHA-256"
    (Splitter.checksum_sha256 lf)
    (Splitter.checksum_sha256 crlf);
  Alcotest.(check int)
    "64-char hex digest" 64
    (String.length (Splitter.checksum_sha256 lf));
  (match Splitter.parse_directives ~path:"test.sql" crlf with
  | Ok Splitter.Non_transactional -> ()
  | _ -> Alcotest.fail "expected Non_transactional");
  (match
     Splitter.parse_directives ~path:"test.sql"
       "-- camavel: transaction=true\nSELECT 1;"
   with
  | Ok Splitter.Transactional -> ()
  | _ -> Alcotest.fail "expected Transactional");
  (match
     Splitter.parse_directives ~path:"test.sql"
       "-- camavel: transactions=false\nSELECT 1;"
   with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "expected error on typo directive");
  (match
     Splitter.parse_directives ~path:"test.sql"
       "-- laravel-ml: transaction=false\nSELECT 1;"
   with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "expected error on legacy directive");
  let rebuild = "-- camavel: sqlite-rebuild=true\nDROP TABLE t;" in
  Alcotest.(check bool)
    "sqlite-rebuild parses" true
    (Splitter.parse_directives ~path:"test.sql" rebuild
     = Ok Splitter.Transactional
    && Splitter.is_sqlite_rebuild rebuild);
  Alcotest.(check bool)
    "sqlite-rebuild is opt-in" false
    (Splitter.is_sqlite_rebuild "DROP TABLE t;");
  Alcotest.(check bool)
    "sqlite-rebuild rejects transaction=false" true
    (Result.is_error
       (Splitter.parse_directives ~path:"test.sql"
          ("-- camavel: transaction=false\n" ^ rebuild)));
  match
    Splitter.parse_directives ~path:"test.sql"
      "SELECT 1;\n-- camavel: transaction=false\n"
  with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "expected error on late directive"

let test_qcheck_lexical_properties () =
  let open QCheck2 in
  let gen_safe_text =
    Gen.(
      string_size
        ~gen:(oneof_list [ 'a'; 'b'; '0'; ';'; ' '; '\n'; '_'; ':' ])
        (int_range 0 24))
  in
  let gen_single_literal =
    Gen.map
      (fun s ->
        let escaped = String.split_on_char '\'' s |> String.concat "''" in
        "'" ^ escaped ^ "'")
      gen_safe_text
  in
  let gen_escape_literal =
    Gen.map
      (fun s ->
        let b = Buffer.create ((String.length s * 2) + 4) in
        Buffer.add_string b "E'";
        String.iter
          (fun c ->
            if c = '\'' then Buffer.add_string b "\\'"
            else if c = '\\' then Buffer.add_string b "\\\\"
            else Buffer.add_char b c)
          s;
        Buffer.add_char b '\'';
        Buffer.contents b)
      gen_safe_text
  in
  let gen_ident =
    Gen.map
      (fun s ->
        let escaped = String.split_on_char '"' s |> String.concat "\"\"" in
        "\"col_" ^ escaped ^ "\"")
      gen_safe_text
  in
  let gen_dollar =
    Gen.map2
      (fun tag body ->
        let clean_body = String.split_on_char '$' body |> String.concat "_" in
        Printf.sprintf "$%s$%s$%s$" tag clean_body tag)
      (Gen.oneof_list [ ""; "fn"; "tag_1"; "body" ])
      gen_safe_text
  in
  let gen_nested_comment =
    Gen.map2
      (fun a b ->
        let clean x =
          x |> String.split_on_char '/' |> String.concat "_"
          |> String.split_on_char '*' |> String.concat "_"
        in
        Printf.sprintf "/* %s /* %s ; */ ; */" (clean a) (clean b))
      gen_safe_text gen_safe_text
  in
  let gen_stmt =
    Gen.oneof
      [
        Gen.map (fun lit -> "SELECT " ^ lit) gen_single_literal;
        Gen.map (fun lit -> "SELECT " ^ lit) gen_escape_literal;
        Gen.map2
          (fun id lit -> Printf.sprintf "SELECT %s AS %s" lit id)
          gen_ident gen_single_literal;
        Gen.map (fun d -> "SELECT " ^ d) gen_dollar;
        Gen.map2
          (fun c lit -> Printf.sprintf "%s SELECT %s" c lit)
          gen_nested_comment gen_single_literal;
      ]
  in
  let gen_script =
    Gen.pair (Gen.list_size (Gen.int_range 1 6) gen_stmt) gen_nested_comment
  in
  let prop =
    Test.make ~count:500 ~name:"split_statements preserves statement count"
      gen_script (fun (stmts, trailing_comment) ->
        let joined =
          String.concat ";\n" stmts ^ ";\n-- trailing ; comment\n"
          ^ trailing_comment ^ "\n"
        in
        let parsed = Splitter.split_statements joined in
        List.length parsed = List.length stmts)
  in
  Test.check_exn prop

let () =
  Alcotest.run "camavel_migrations_splitter"
    [
      ( "splitter",
        [
          Alcotest.test_case "quotes, E-strings, identifiers, comments" `Quick
            test_basic_and_literals;
          Alcotest.test_case "dollar-quoted blocks and nested comments" `Quick
            test_dollar_quoted_and_nested_comments;
          Alcotest.test_case "CRLF SHA-256 and directive parsing" `Quick
            test_crlf_checksum_and_directives;
          Alcotest.test_case "500-case QCheck2 lexical property suite" `Quick
            test_qcheck_lexical_properties;
        ] );
    ]
