module Accept_language = Camavel_http.Accept_language

let check label expected header =
  Alcotest.(check string) label expected (Accept_language.negotiate header)

let test_defaults_and_language_matching () =
  check "missing header uses deterministic fallback" "en_US" None;
  check "empty header uses deterministic fallback" "en_US" (Some "  ");
  check "malformed header uses deterministic fallback" "en_US"
    (Some "not a locale");
  check "canonical exact match" "en_US" (Some "en-US");
  check "case and underscore normalization" "fr" (Some "FR_ca");
  check "regional English falls back to English catalog" "en_US" (Some "en-GB");
  check "regional Spanish falls back to Spanish catalog" "es" (Some "es-MX");
  check "unsupported language falls back" "en_US" (Some "de-DE, de;q=0.8")

let test_quality_order_and_ties () =
  check "higher q-value wins" "fr" (Some "es;q=0.8, fr;q=0.9");
  check "client order breaks equal-q tie" "es" (Some "es, fr");
  check "reverse client order breaks equal-q tie" "fr" (Some "fr, es");
  check "specific exact match supplies quality before wildcard" "en_US"
    (Some "*;q=1, fr;q=0");
  check "specific zero excludes locale from wildcard" "en_US"
    (Some "fr;q=0, *;q=0.5");
  check "all supported locales excluded uses fallback" "en_US"
    (Some "en-US;q=0, es;q=0, fr;q=0");
  check "wildcard chooses server catalog order" "en_US" (Some "*");
  check "explicit range outranks an earlier equal-q wildcard" "fr"
    (Some "*;q=0.8, fr;q=0.8");
  check "invalid q-value range is ignored" "es" (Some "fr;q=1.5, es;q=0.7");
  check "nonstandard q-value range is ignored" "fr" (Some "es;q=.8, fr;q=0.8");
  check "three fractional digits accepted" "es" (Some "es;q=0.875, fr;q=0.874");
  check "one with more than three fractional digits rejected" "fr"
    (Some "es;q=0.0000, fr;q=0.5")

let test_custom_catalogs_and_fallback () =
  Alcotest.(check string)
    "custom fallback canonicalized" "es"
    (Accept_language.negotiate ~supported:[ "fr"; "es" ] ~fallback:"ES"
       (Some "de"));
  Alcotest.(check string)
    "first custom catalog is default fallback" "fr"
    (Accept_language.negotiate ~supported:[ "fr"; "es" ] None);
  Alcotest.(check bool)
    "empty supported catalog rejected" true
    (match Accept_language.negotiate ~supported:[] None with
    | _ -> false
    | exception Invalid_argument _ -> true);
  Alcotest.(check bool)
    "fallback must belong to supported catalog" true
    (match
       Accept_language.negotiate ~supported:[ "fr"; "es" ] ~fallback:"en_US"
         None
     with
    | _ -> false
    | exception Invalid_argument _ -> true)

let test_random_headers_never_raise () =
  let gen_header =
    QCheck2.Gen.(
      let* len = int_range 0 256 in
      string_size ~gen:char (return len))
  in
  QCheck2.Test.check_exn
    (QCheck2.Test.make ~count:500
       ~name:"500 random headers always return a supported catalog" gen_header
       (fun header ->
         let selected = Accept_language.negotiate (Some header) in
         List.mem selected Accept_language.supported_locales))

let () =
  Alcotest.run "accept_language"
    [
      ( "defaults_and_matching",
        [
          Alcotest.test_case "defaults and language matching" `Quick
            test_defaults_and_language_matching;
        ] );
      ( "quality",
        [
          Alcotest.test_case "quality, specificity, exclusions, and ties" `Quick
            test_quality_order_and_ties;
          Alcotest.test_case "custom catalogs and fallback validation" `Quick
            test_custom_catalogs_and_fallback;
          Alcotest.test_case "random headers are total" `Quick
            test_random_headers_never_raise;
        ] );
    ]
