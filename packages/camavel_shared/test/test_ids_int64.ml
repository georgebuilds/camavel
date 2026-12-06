(* MIT License. Unit tests for Camavel_shared.Ids.Make_int64_id. *)

module Positive_id = Camavel_shared.Ids.Make_int64_id (struct
  let brand = "PositiveId"
  let allow_non_positive = false
end)

module Signed_id = Camavel_shared.Ids.Make_int64_id (struct
  let brand = "SignedId"
  let allow_non_positive = true
end)

let assert_true msg cond = if not cond then failwith ("ASSERT FAILED: " ^ msg)

let () =
  assert_true "brand matches" (String.equal Positive_id.brand "PositiveId");
  assert_true "signed brand matches" (String.equal Signed_id.brand "SignedId");
  let valid_pos = [ "1"; "42"; "9007199254740993"; "9223372036854775807" ] in
  List.iter
    (fun raw ->
      match Positive_id.of_string raw with
      | Error msg -> failwith ("expected valid positive id " ^ raw ^ ": " ^ msg)
      | Ok id ->
          assert_true ("round-trip " ^ raw)
            (String.equal (Positive_id.to_string id) raw);
          let n = Positive_id.to_int64 id in
          assert_true ("int64 value " ^ raw)
            (Int64.equal n (Int64.of_string raw));
          let id2 = Result.get_ok (Positive_id.of_int64 n) in
          assert_true ("equal " ^ raw) (Positive_id.equal id id2);
          assert_true ("compare " ^ raw) (Positive_id.compare id id2 = 0))
    valid_pos;
  let invalid_pos =
    [
      "";
      "0";
      "-1";
      "-0";
      "00";
      "01";
      "+1";
      " 1";
      "1 ";
      "1_000";
      "0x10";
      "9223372036854775808";
      "-9223372036854775809";
      "abc";
    ]
  in
  List.iter
    (fun raw ->
      match Positive_id.of_string raw with
      | Ok _ -> failwith ("expected invalid positive id: " ^ raw)
      | Error _ -> ())
    invalid_pos;
  assert_true "of_int64 rejects 0L" (Result.is_error (Positive_id.of_int64 0L));
  assert_true "of_int64 rejects -5L"
    (Result.is_error (Positive_id.of_int64 (-5L)));
  let valid_signed =
    [
      "0";
      "-1";
      "9007199254740993";
      "-9007199254740993";
      Int64.to_string Int64.min_int;
      Int64.to_string Int64.max_int;
    ]
  in
  List.iter
    (fun raw ->
      match Signed_id.of_string raw with
      | Error msg -> failwith ("expected valid signed id " ^ raw ^ ": " ^ msg)
      | Ok id ->
          assert_true
            ("signed round-trip " ^ raw)
            (String.equal (Signed_id.to_string id) raw))
    valid_signed;
  let invalid_signed = [ "-0"; "00"; "01"; "-01"; "+0"; "+5"; " 0"; "0 " ] in
  List.iter
    (fun raw ->
      match Signed_id.of_string raw with
      | Ok _ -> failwith ("expected invalid signed id: " ^ raw)
      | Error _ -> ())
    invalid_signed;
  (* Verify integration with Contract.id and Route.Param.id *)
  let codec = Camavel_shared.Contract.id (module Positive_id) in
  assert_true "contract id does not set uses_bigint"
    (not (Camavel_shared.Contract.uses_bigint codec));
  let param =
    Camavel_shared.Route.Param.id ~name:"item_id" (module Positive_id)
  in
  let big = Result.get_ok (Positive_id.of_int64 9007199254740993L) in
  let encoded = param.encode big in
  assert_true "route param encode" (String.equal encoded "9007199254740993");
  let decoded = Result.get_ok (param.decode encoded) in
  assert_true "route param decode" (Positive_id.equal big decoded)
