(* Focused unit tests for Camavel_http.Contract_yojson wire conversions,
   primitive codecs, path-accurate decode errors, and fixture path safety. *)

module Cy = Camavel_http.Contract_yojson
module C = Camavel_shared.Contract
module Wire = Camavel_shared.Contract.Wire

let fails label f =
  match f () with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail (label ^ " unexpectedly succeeded")
  | exception _ -> Alcotest.fail (label ^ " unexpectedly raised")

let test_wire_roundtrips () =
  let values =
    [
      Wire.Null;
      Wire.Bool true;
      Wire.Bool false;
      Wire.Int32 0l;
      Wire.Int32 Int32.max_int;
      Wire.Int32 Int32.min_int;
      Wire.Int64_bigint 0L;
      Wire.Int64_bigint Int64.max_int;
      Wire.Int64_bigint Int64.min_int;
      Wire.String "hello";
      Wire.Array [ Wire.Int32 1l; Wire.String "two" ];
      Wire.Assoc [ ("k", Wire.Bool true) ];
      Wire.Array [ Wire.Array []; Wire.Assoc [] ];
    ]
  in
  List.iter
    (fun value ->
      let json = Cy.wire_to_yojson value in
      match Cy.wire_of_yojson json with
      | Ok decoded ->
          Alcotest.(check bool) "wire roundtrip" true (Wire.equal value decoded)
      | Error msg -> Alcotest.fail ("wire decode failed: " ^ msg))
    values;
  Alcotest.(check string)
    "int64 wire encoding" "{\"$bigint\":\"9223372036854775807\"}"
    (Yojson.Safe.to_string
       (Cy.wire_to_yojson (Wire.Int64_bigint Int64.max_int)));

  List.iter
    (fun (label, json) -> fails label (fun () -> Cy.wire_of_yojson json))
    [
      ("float wire", `Float 1.5);
      ("int out of range", `Int 2147483648);
      ("intlit out of range", `Intlit "2147483648");
      ("bad bigint", `Assoc [ ("$bigint", `String "nope") ]);
      ("array with float", `List [ `Float 1.0 ]);
      ("assoc with float", `Assoc [ ("k", `Float 1.0) ]);
    ]

let test_primitive_codecs_and_errors () =
  let roundtrip label contract value =
    let json = Cy.encode contract value in
    match Cy.decode contract json with
    | Ok decoded ->
        Alcotest.(check bool) (label ^ " roundtrip") true (decoded = value)
    | Error errs ->
        Alcotest.fail
          (Printf.sprintf "%s decode failed: %d error(s)" label
             (List.length errs))
  in
  roundtrip "string" C.string "hello";
  roundtrip "bool" C.bool true;
  roundtrip "int32_count" C.int32_count
    (Result.get_ok (Camavel_shared.Ids.Int32_count.of_int 42));
  roundtrip "int64_bigint" C.int64_bigint 42L;
  roundtrip "iso_date" C.Iso_date "2026-06-01";
  roundtrip "rfc3339" C.Rfc3339_utc "2026-06-01T12:00:00Z";
  roundtrip "option" (C.Option C.string) (Some "x");
  roundtrip "option none" (C.Option C.string) None;
  roundtrip "list" (C.List C.int64_bigint) [ 1L; 2L ];
  roundtrip "patch set" (C.Patch C.string) (Camavel_shared.Patch.Set "x");
  roundtrip "patch clear" (C.Patch C.string) Camavel_shared.Patch.Clear;
  roundtrip "named" (C.Named { name = "Name"; inner = C.string }) "x";

  let decode_error label contract json expected =
    match Cy.decode contract json with
    | Ok _ -> Alcotest.fail (label ^ " unexpectedly decoded")
    | Error errs ->
        Alcotest.(check bool)
          (label ^ " error count") true
          (List.length errs > 0);
        let messages =
          List.map (fun (e : Cy.decode_error) -> e.message) errs
          |> String.concat " | "
        in
        Alcotest.(check bool)
          (label ^ " mentions " ^ expected)
          true
          (let lower = String.lowercase_ascii messages in
           let needle = String.lowercase_ascii expected in
           let nlen = String.length needle in
           let rec scan i =
             i + nlen <= String.length lower
             && (String.sub lower i nlen = needle || scan (i + 1))
           in
           scan 0)
  in
  decode_error "bool" C.bool (`Int 1) "boolean";
  decode_error "iso date" C.Iso_date (`String "not-a-date") "date";
  decode_error "rfc3339" C.Rfc3339_utc (`String "not-a-time") "rfc";
  decode_error "int32 range" C.int32_count (`Int 2147483648) "range";
  decode_error "int64 string" C.int64_bigint (`String "nope") "integer";
  decode_error "list element" (C.List C.string) (`List [ `Int 1 ]) "string";
  decode_error "option" (C.Option C.string) (`Int 1) "string";
  decode_error "named"
    (C.Named { name = "N"; inner = C.bool })
    (`Int 1) "boolean";
  match Cy.decode (C.List C.string) (`List [ `String "a"; `Int 2 ]) with
  | Error errs ->
      Alcotest.(check bool)
        "list error path includes index" true
        (List.exists
           (fun (e : Cy.decode_error) ->
             match e.path with "1" :: _ -> true | _ -> false)
           errs)
  | Ok _ -> Alcotest.fail "mixed list unexpectedly decoded"

let () =
  Alcotest.run "test_contract_yojson"
    [
      ( "wire",
        [
          Alcotest.test_case "wire conversions roundtrip and reject floats"
            `Quick test_wire_roundtrips;
        ] );
      ( "codecs",
        [
          Alcotest.test_case "primitive codecs and path-accurate errors" `Quick
            test_primitive_codecs_and_errors;
        ] );
    ]
