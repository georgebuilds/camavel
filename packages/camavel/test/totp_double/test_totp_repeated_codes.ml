module Totp = Auth_totp
module Enrolment = Totp.Enrolment

let secret = Result.get_ok (Totp.secret_of_raw_bytes "12345678901234567890")
let repeated = "111111"
let current = 1_000L
let at offset = Int64.add current (Int64.of_int offset)

let time_of_step step =
  let seconds = Int64.to_int step * 30 in
  Option.get (Ptime.of_span (Ptime.Span.of_int_s seconds))

let now = time_of_step current

(* [algorithm] gives the repeated code in [steps], and another code in every
   other step. The other algorithms never give it. *)
let repeat ~algorithm steps =
  Digestif.code :=
    fun name step ->
      if name = algorithm && List.mem step steps then 111_111l else 222_222l

let offsets = [ -2; -1; 0; 1; 2 ]

let rec subsets = function
  | [] -> [ [] ]
  | x :: rest ->
      let rest = subsets rest in
      rest @ List.map (fun subset -> x :: subset) rest

let check = Alcotest.(check (option int64))

(* Every set of matching steps in a window of 2, with every last used step. *)
let test_latest_step () =
  List.iter
    (fun matching ->
      repeat ~algorithm:"SHA1" (List.map at matching);
      List.iter
        (fun last_used ->
          let expected =
            List.filter
              (fun offset ->
                match last_used with None -> true | Some l -> offset > l)
              matching
            |> List.fold_left
                 (fun latest offset -> max latest (Some offset))
                 None
            |> Option.map at
          in
          let last_used_step = Option.map at last_used in
          check "the shared verifier" expected
            (Totp.verify_at_step
               ~config:{ Totp.default_config with window = 2 }
               ?last_used_step ~secret ~now repeated);
          check "an enrolment" expected
            (Enrolment.verify_at_step ~window:2 ?last_used_step ~now
               (Enrolment.create secret) repeated))
        (None :: List.map Option.some (-3 :: offsets)))
    (subsets offsets)

let test_used_code_is_blocked () =
  List.iter
    (fun (algorithm, name) ->
      repeat ~algorithm:name [ at (-1); at 0; at 1 ];
      let offered = Enrolment.create ~algorithm:Sha256 secret in
      let recorded, used =
        Option.get (Enrolment.confirm ~now offered repeated)
      in
      Alcotest.(check bool)
        (name ^ " is recorded") true
        (Enrolment.algorithm recorded = algorithm);
      Alcotest.(check int64) (name ^ ": the latest step") (at 1) used;
      List.iter
        (fun offset ->
          check
            (Printf.sprintf "%s: again, %d steps later" name offset)
            None
            (Enrolment.verify_at_step ~last_used_step:used
               ~now:(time_of_step (at offset))
               recorded repeated))
        [ 0; 1; 2; 3 ])
    [ (Totp.Sha256, "SHA256"); (Totp.Sha1, "SHA1") ]

let test_ambiguous_in_different_steps () =
  (Digestif.code :=
     fun name step ->
       if (name = "SHA256" && step = at (-1)) || (name = "SHA1" && step = at 1)
       then 111_111l
       else 222_222l);
  Alcotest.(check bool)
    "refused" true
    (Enrolment.confirm ~now (Enrolment.create ~algorithm:Sha256 secret) repeated
    = None)

(* A malformed code is compared as zeros, which can be the correct code. *)
let test_malformed_code () =
  (Digestif.code := fun _ _ -> 0l);
  let verify = Totp.verify_at_step ~secret ~now in
  check "zeros are correct" (Some (at 1)) (verify "000000");
  List.iter
    (fun code -> check (Printf.sprintf "%S" code) None (verify code))
    [ ""; "00000"; "0000000"; "00000a"; "abcdef" ]

let () =
  Alcotest.run "test_totp_repeated_codes"
    [
      ( "Repeated_codes",
        [
          Alcotest.test_case "the latest matching step is returned" `Quick
            test_latest_step;
          Alcotest.test_case "a confirmation code is blocked in the window"
            `Quick test_used_code_is_blocked;
          Alcotest.test_case "both algorithms match in different steps" `Quick
            test_ambiguous_in_different_steps;
          Alcotest.test_case "a malformed code never matches" `Quick
            test_malformed_code;
        ] );
    ]
