(* MIT License. Exact-name ability requirement tests. *)

let check label expected requirement abilities =
  Alcotest.(check bool)
    label expected
    (Camavel_sanctum.Ability.satisfies ~abilities requirement)

let test_all () =
  let open Camavel_sanctum.Ability in
  check "all present" true
    (All [ "posts:read"; "posts:write" ])
    [ "posts:read"; "posts:write"; "posts:publish" ];
  check "one missing" false
    (All [ "posts:read"; "posts:write" ])
    [ "posts:read" ];
  check "empty abilities" false (All [ "posts:read" ]) [];
  check "empty requirement is refused" false (All []) [ "posts:read" ];
  check "exact name only" false (All [ "posts:read" ]) [ "posts:read-drafts" ]

let test_any () =
  let open Camavel_sanctum.Ability in
  check "first present" true
    (Any [ "posts:read"; "posts:write" ])
    [ "posts:read" ];
  check "second present" true
    (Any [ "posts:read"; "posts:write" ])
    [ "posts:write"; "posts:publish" ];
  check "none present" false
    (Any [ "posts:read"; "posts:write" ])
    [ "posts:publish" ];
  check "empty requirement is refused" false (Any []) [ "posts:read" ]

let test_wildcards_are_not_matched_yet () =
  let open Camavel_sanctum.Ability in
  check "posts:* does not cover posts:read in this release" false
    (All [ "posts:read" ]) [ "posts:*" ];
  check "* does not cover a name in this release" false (All [ "posts:read" ])
    [ "*" ]

let test_names_and_rendering () =
  let open Camavel_sanctum.Ability in
  Alcotest.(check (list string))
    "names" [ "a:b"; "c:d" ]
    (names (All [ "a:b"; "c:d" ]));
  Alcotest.(check string)
    "all renders space separated" "a:b c:d"
    (requirement_to_string (All [ "a:b"; "c:d" ]));
  Alcotest.(check string)
    "any renders comma separated" "a:b, c:d"
    (requirement_to_string (Any [ "a:b"; "c:d" ]))

let () =
  Alcotest.run "camavel_sanctum ability"
    [
      ( "ability",
        [
          Alcotest.test_case "all" `Quick test_all;
          Alcotest.test_case "any" `Quick test_any;
          Alcotest.test_case "wildcards not matched yet" `Quick
            test_wildcards_are_not_matched_yet;
          Alcotest.test_case "names and rendering" `Quick
            test_names_and_rendering;
        ] );
    ]
