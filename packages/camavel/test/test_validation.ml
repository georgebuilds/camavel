(* MIT License. Unit and QCheck2 tests for Camavel.Validation and Camavel.Form_request. *)

module V = Camavel.Validation
module Fr = Camavel.Form_request
module Fe = Camavel_http.Field_errors
module Patch = Camavel_shared.Patch
module Http = Camavel_http
module Html = Camavel_html

let gen_field_name =
  QCheck2.Gen.oneof_list
    [ "title"; "slug"; "subtitle"; "body"; "email"; "password"; "tags.0" ]

let gen_non_empty_ascii =
  let ch =
    QCheck2.Gen.oneof_list [ 'a'; 'b'; 'c'; 'd'; 'e'; '1'; '2'; ' '; '.' ]
  in
  QCheck2.Gen.(string_size ~gen:ch (int_range 1 24))

let gen_field_errors =
  QCheck2.Gen.(
    let pair =
      pair gen_field_name (list_size (int_range 1 3) gen_non_empty_ascii)
    in
    map Fe.of_assoc (list_size (int_range 0 6) pair))

let test_syntax_multi_field_accumulation () =
  let open V.Syntax in
  let res =
    let+ _a = V.trimmed_non_empty ~field:"title" (Some "   ")
    and+ _b = V.slug ~field:"slug" "BAD SLUG!"
    and+ _c = V.max_chars ~field:"subtitle" ~max:5 "123456"
    and+ _d = V.email ~field:"email" "invalid-at"
    and+ _e =
      V.nested ~prefix:"author"
        (let+ _n = V.trimmed_non_empty ~field:"name" None
         and+ _r = V.one_of ~field:"role" [ ("admin", `Admin) ] "guest" in
         ())
    and+ _tags =
      V.all_indexed ~prefix:"tags"
        (fun raw -> V.slug ~field:"label" raw)
        [ "ok-tag"; "BAD ONE"; "good-2"; "Also Bad!" ]
    in
    ()
  in
  match res with
  | Ok () -> Alcotest.fail "Expected accumulated validation errors"
  | Error errs -> (
      Alcotest.(check int) "8 distinct failing fields" 8 (Fe.field_count errs);
      List.iter
        (fun k ->
          Alcotest.(check bool)
            ("error recorded for " ^ k)
            true
            (Fe.for_field k errs <> []))
        [
          "title";
          "slug";
          "subtitle";
          "email";
          "author.name";
          "author.role";
          "tags.1.label";
          "tags.3.label";
        ];
      Alcotest.(check bool)
        "valid tag 0 has no error" true
        (Fe.for_field "tags.0.label" errs = []);
      Alcotest.(check bool)
        "valid tag 2 has no error" true
        (Fe.for_field "tags.2.label" errs = []);
      (* Multiple checks on the same field accumulate both messages *)
      let multi =
        let+ _x = V.min_chars ~field:"code" ~min:8 "ab"
        and+ _y = V.slug ~field:"code" "AB!" in
        ()
      in
      match multi with
      | Ok () -> Alcotest.fail "Expected two errors on same field"
      | Error fe ->
          Alcotest.(check int)
            "2 errors accumulated on code" 2
            (List.length (Fe.for_field "code" fe)))

let test_qcheck_error_merge_and_yojson () =
  let prop_merge_assoc =
    QCheck2.Test.make ~count:500
      ~name:"Field_errors merge associativity, identity, and Yojson round-trip"
      QCheck2.Gen.(triple gen_field_errors gen_field_errors gen_field_errors)
      (fun (a, b, c) ->
        let lhs = Fe.merge (Fe.merge a b) c in
        let rhs = Fe.merge a (Fe.merge b c) in
        let id_l = Fe.equal (Fe.merge Fe.empty a) a in
        let id_r = Fe.equal (Fe.merge a Fe.empty) a in
        let json_ok =
          match Fe.of_yojson (Fe.to_yojson lhs) with
          | Ok decoded -> Fe.equal lhs decoded
          | Error _ -> false
        in
        let total_preserved =
          Fe.error_count (Fe.merge a b) = Fe.error_count a + Fe.error_count b
        in
        Fe.equal lhs rhs && id_l && id_r && json_ok && total_preserved)
  in
  QCheck2.Test.check_exn prop_merge_assoc

let repeat_str s n =
  let buf = Buffer.create (String.length s * n) in
  for _ = 1 to n do
    Buffer.add_string buf s
  done;
  Buffer.contents buf

let test_utf8_and_composable_validators () =
  (* 180 multi-byte scalars (emoji = 4 bytes each -> 720 bytes, 180 scalars) *)
  let emoji_180 = repeat_str "\xF0\x9F\x9A\x80" 180 in
  let emoji_181 = repeat_str "\xF0\x9F\x9A\x80" 181 in
  let accented_180 = repeat_str "\xC3\xA9" 180 in
  let invalid_utf8 = "hello\xFFworld" in
  Alcotest.(check bool)
    "emoji_180 byte length > 360" true
    (String.length emoji_180 = 720);
  Alcotest.(check bool)
    "utf8_char_count emoji_180 = 180" true
    (V.utf8_char_count emoji_180 = Ok 180);
  Alcotest.(check bool)
    "utf8_char_count accented_180 = 180" true
    (V.utf8_char_count accented_180 = Ok 180);
  Alcotest.(check bool)
    "utf8_char_count rejects invalid UTF-8" true
    (V.utf8_char_count invalid_utf8 = Error `Invalid_utf8);
  Alcotest.(check bool)
    "max_chars 180 accepts 180 emoji scalars" true
    (Result.is_ok (V.max_chars ~field:"subtitle" ~max:180 emoji_180));
  Alcotest.(check bool)
    "max_chars 180 accepts 180 accented scalars" true
    (Result.is_ok (V.max_chars ~field:"subtitle" ~max:180 accented_180));
  Alcotest.(check bool)
    "max_chars 180 rejects 181 emoji scalars" true
    (Result.is_error (V.max_chars ~field:"subtitle" ~max:180 emoji_181));
  Alcotest.(check bool)
    "max_chars rejects invalid UTF-8" true
    (Result.is_error (V.max_chars ~field:"subtitle" ~max:180 invalid_utf8));
  Alcotest.(check bool)
    "min_chars counts scalars" true
    (Result.is_ok (V.min_chars ~field:"name" ~min:3 "\xC3\xA9\xC3\xA9\xC3\xA9")
    && Result.is_error
         (V.min_chars ~field:"name" ~min:4 "\xC3\xA9\xC3\xA9\xC3\xA9"));

  (* required & trimmed_non_empty *)
  Alcotest.(check bool)
    "required None errors" true
    (Result.is_error (V.required ~field:"title" None));
  Alcotest.(check bool)
    "required Some ok" true
    (V.required ~field:"title" (Some 42) = Ok 42);
  Alcotest.(check bool)
    "trimmed_non_empty trims Unicode NBSP and spaces" true
    (V.trimmed_non_empty ~field:"title" (Some " \xC2\xA0Hello\xC2\xA0 ")
    = Ok "Hello");
  Alcotest.(check bool)
    "trimmed_non_empty rejects whitespace-only" true
    (Result.is_error
       (V.trimmed_non_empty ~field:"title" (Some "   \xE3\x80\x80  ")));
  Alcotest.(check bool)
    "trimmed_non_empty rejects invalid UTF-8" true
    (Result.is_error (V.trimmed_non_empty ~field:"title" (Some invalid_utf8)));

  (* email *)
  Alcotest.(check bool)
    "email trims and lowercases" true
    (V.email ~field:"email" "  Ada.Lovelace+dev@Example.COM "
    = Ok "ada.lovelace+dev@example.com");
  List.iter
    (fun bad ->
      Alcotest.(check bool)
        ("email rejects " ^ bad) true
        (Result.is_error (V.email ~field:"email" bad)))
    [
      "";
      "no-at.example.com";
      "a@localhost";
      ".leading@example.com";
      "trailing.@example.com";
      "two..dots@example.com";
      "bad@-leading.example.com";
      "bad@trailing-.example.com";
      "a b@example.com";
      "two@@example.com";
    ];

  (* slug *)
  Alcotest.(check bool)
    "slug accepts valid" true
    (V.slug ~field:"slug" "  hello-ocaml-55  " = Ok "hello-ocaml-55");
  List.iter
    (fun bad ->
      Alcotest.(check bool)
        ("slug rejects " ^ bad) true
        (Result.is_error (V.slug ~field:"slug" bad)))
    [ ""; "-lead"; "trail-"; "double--dash"; "Upper"; "has space"; "a_b" ];

  (* one_of, int32_positive, byte_bounds *)
  Alcotest.(check bool)
    "one_of accepts case-insensitive match" true
    (V.one_of ~field:"role" [ ("editor", `Editor); ("admin", `Admin) ] "ADMIN"
    = Ok `Admin);
  Alcotest.(check bool)
    "one_of custom message" true
    (match
       V.one_of ~field:"role" ~message:"Pick a role." [ ("admin", `Admin) ] "x"
     with
    | Error fe -> Fe.first "role" fe = Some "Pick a role."
    | Ok _ -> false);
  Alcotest.(check bool)
    "int32_positive accepts 1 and rejects 0/-1" true
    (Result.is_ok (V.int32_positive ~field:"version" "1")
    && Result.is_error (V.int32_positive ~field:"version" "0")
    && Result.is_error (V.int32_positive ~field:"version" "-3"));
  Alcotest.(check bool)
    "byte_bounds enforces min/max bytes" true
    (Result.is_ok (V.byte_bounds ~field:"body" ~min_bytes:2 ~max_bytes:5 "abc")
    && Result.is_error
         (V.byte_bounds ~field:"body" ~min_bytes:2 ~max_bytes:5 "abcdef"));

  (* confirmed *)
  Alcotest.(check bool)
    "confirmed matches equal values" true
    (V.confirmed ~field:"password" ~confirmation_field:"password_confirmation"
       "secret123" (Some "secret123")
    = Ok "secret123");
  Alcotest.(check bool)
    "confirmed attaches mismatch to confirmation_field" true
    (match
       V.confirmed ~field:"password" ~confirmation_field:"password_confirmation"
         "secret123" (Some "different")
     with
    | Error fe ->
        Fe.for_field "password_confirmation" fe <> []
        && Fe.for_field "password" fe = []
    | Ok _ -> false);

  (* optional & optional_trimmed *)
  Alcotest.(check bool)
    "optional None -> Ok None" true
    (V.optional (V.slug ~field:"tag") None = Ok None);
  Alcotest.(check bool)
    "optional_trimmed whitespace -> Ok None" true
    (V.optional_trimmed ~field:"subtitle"
       (fun ~field s -> V.max_chars ~field ~max:10 s)
       (Some "   ")
    = Ok None);
  Alcotest.(check bool)
    "optional_trimmed validates trimmed value" true
    (V.optional_trimmed ~field:"subtitle"
       (fun ~field s -> V.max_chars ~field ~max:10 s)
       (Some "  Deck  ")
    = Ok (Some "Deck"));

  (* patch_field & patch_required_field *)
  let parse_non_empty s =
    let t = String.trim s in
    if t = "" then Error "Cannot be empty." else Ok t
  in
  Alcotest.(check bool)
    "patch_field Keep/Clear/Set" true
    (V.patch_field ~field:"subtitle" ~parse:parse_non_empty Patch.Keep
     = Ok Patch.Keep
    && V.patch_field ~field:"subtitle" ~parse:parse_non_empty Patch.Clear
       = Ok Patch.Clear
    && V.patch_field ~field:"subtitle" ~parse:parse_non_empty (Patch.Set " hi ")
       = Ok (Patch.Set "hi")
    && Result.is_error
         (V.patch_field ~field:"subtitle" ~parse:parse_non_empty (Patch.Set " "))
    );
  Alcotest.(check bool)
    "patch_required_field rejects Clear with default message" true
    (match
       V.patch_required_field ~field:"title" ~parse:parse_non_empty Patch.Clear
     with
    | Error fe ->
        Fe.first "title" fe = Some "Title is required and cannot be cleared."
    | Ok _ -> false)

let header_val resp name = Http.Headers.get (Http.Response.headers resp) name

let body_string resp =
  match Http.Response.body resp with
  | Http.Body.String s -> s
  | Http.Body.Empty -> ""
  | Http.Body.Stream _ -> failwith "unexpected stream response"

let test_form_request_decode_and_negotiation () =
  (* 1. JSON decoding into Raw_input *)
  let json_req =
    Http.Request.make ~meth:Camavel_shared.Route.Method.PATCH
      ~target:"/api/posts/123"
      ~headers:[ ("Content-Type", "application/json; charset=utf-8") ]
      ~body:{|{"title":"Hello","subtitle":null,"publish_now":true,"version":2}|}
      ()
  in
  let raw_json =
    match Fr.decode_raw json_req with
    | Ok r -> r
    | Error _ -> Alcotest.fail "Expected Json_object Raw_input"
  in
  Alcotest.(check bool)
    "format = Json_object" true
    (Fr.Raw_input.format raw_json = Fr.Raw_input.Json_object);
  Alcotest.(check bool)
    "title = Set Hello" true
    (Fr.Raw_input.patch_string_field raw_json "title" = Ok (Patch.Set "Hello"));
  Alcotest.(check bool)
    "subtitle = Clear" true
    (Fr.Raw_input.patch_string_field raw_json "subtitle" = Ok Patch.Clear);
  Alcotest.(check bool)
    "body omitted = Keep" true
    (Fr.Raw_input.patch_string_field raw_json "body" = Ok Patch.Keep);
  Alcotest.(check bool)
    "publish_now = true" true
    (Fr.Raw_input.bool_field raw_json "publish_now" = Ok true);
  Alcotest.(check bool)
    "version = 2" true
    (match Fr.Raw_input.int32_count_field raw_json "version" with
    | Ok v -> Camavel_shared.Id.Int32_count.to_int32 v = 2l
    | Error _ -> false);

  (* 2. Form-urlencoded decoding into Raw_input *)
  let form_req =
    Http.Request.make ~meth:Camavel_shared.Route.Method.PATCH
      ~target:"/html/posts/123"
      ~headers:[ ("Content-Type", "application/x-www-form-urlencoded") ]
      ~body:"title=Updated&subtitle_mode=clear&subtitle=ignored&version=3" ()
  in
  let raw_form =
    match Fr.decode_raw form_req with
    | Ok r -> r
    | Error _ -> Alcotest.fail "Expected Form_urlencoded Raw_input"
  in
  Alcotest.(check bool)
    "format = Form_urlencoded" true
    (Fr.Raw_input.format raw_form = Fr.Raw_input.Form_urlencoded);
  Alcotest.(check bool)
    "form title = Set Updated" true
    (Fr.Raw_input.patch_string_field raw_form "title" = Ok (Patch.Set "Updated"));
  Alcotest.(check bool)
    "form subtitle = Clear" true
    (Fr.Raw_input.patch_string_field raw_form "subtitle" = Ok Patch.Clear);
  Alcotest.(check bool)
    "form slug omitted = Keep" true
    (Fr.Raw_input.patch_string_field raw_form "slug" = Ok Patch.Keep);

  (* 3. Payload_too_large and Unsupported_media_type *)
  let big_req =
    Http.Request.make ~meth:Camavel_shared.Route.Method.POST
      ~target:"/api/posts"
      ~headers:[ ("Content-Type", "application/json") ]
      ~body:(String.make 128 'x') ()
  in
  Alcotest.(check bool)
    "Payload_too_large caught" true
    (match Fr.decode_raw ~max_bytes:32 big_req with
    | Error (Fr.Payload_too_large _) -> true
    | _ -> false);
  let bad_ct_req =
    Http.Request.make ~meth:Camavel_shared.Route.Method.POST
      ~target:"/api/posts"
      ~headers:[ ("Content-Type", "text/plain") ]
      ~body:"hello" ()
  in
  Alcotest.(check bool)
    "Unsupported_media_type caught" true
    (match Fr.decode_raw bad_ct_req with
    | Error (Fr.Unsupported_media_type (Some "text/plain")) -> true
    | _ -> false);

  (* 4. Negotiation: API JSON 422 *)
  let errs =
    Fe.empty
    |> Fe.add "title" "Title is required."
    |> Fe.add "slug" "Slug is invalid."
  in
  let api_resp = Fr.invalid_response json_req errs in
  Alcotest.(check int) "API 422 status" 422 (Http.Response.status api_resp);
  let api_json = Yojson.Safe.from_string (body_string api_resp) in
  Alcotest.(check string)
    "API error code" "validation_failed"
    Yojson.Safe.Util.(member "error" api_json |> to_string);
  Alcotest.(check string)
    "API firstErrors.title" "Title is required."
    Yojson.Safe.Util.(
      member "firstErrors" api_json |> member "title" |> to_string);

  (* 5. Negotiation: Accept: application/json without Inertia/HTMX -> 422 JSON *)
  let accept_json_req =
    Http.Request.make ~meth:Camavel_shared.Route.Method.POST ~target:"/posts"
      ~headers:[ ("Accept", "application/json") ]
      ()
  in
  Alcotest.(check bool)
    "expects_json_api on Accept: application/json" true
    (Fr.expects_json_api accept_json_req);
  Alcotest.(check int)
    "Accept JSON gets 422" 422
    (Http.Response.status (Fr.invalid_response accept_json_req errs));

  (* 6. Negotiation: HTMX fragment -> 422 HTML + HX-Reswap: outerHTML *)
  let htmx_req =
    Http.Request.make ~meth:Camavel_shared.Route.Method.PATCH
      ~target:"/html/posts/123"
      ~headers:[ ("HX-Request", "true"); ("HX-Target", "post-edit-panel") ]
      ()
  in
  let htmx_resp =
    Fr.invalid_response
      ~htmx_render:(fun e ->
        Html.div
          [ Html.id "post-edit-panel" ]
          [ Html.Forms.error_summary (Fe.to_assoc e) ])
      htmx_req errs
  in
  Alcotest.(check int) "HTMX 422 status" 422 (Http.Response.status htmx_resp);
  Alcotest.(check (option string))
    "HTMX HX-Reswap: outerHTML" (Some "outerHTML")
    (header_val htmx_resp "HX-Reswap");

  (* 7. Negotiation: Inertia XHR PATCH -> 303 + X-Inertia-Error-Bag *)
  let session = Http.Session.Internal.fresh_at ~now_s:1_700_000_000.0 in
  let inertia_patch_req =
    Http.Request.make ~meth:Camavel_shared.Route.Method.PATCH
      ~target:"/posts/123"
      ~headers:
        [
          ("X-Inertia", "true");
          ("X-Inertia-Error-Bag", "postEdit");
          ("Accept", "text/html, application/xhtml+xml, application/json");
        ]
      ()
  in
  Alcotest.(check bool)
    "Inertia request is not json_api even with Accept json" false
    (Fr.expects_json_api inertia_patch_req);
  let inertia_resp =
    Fr.invalid_response ~session ~fallback_url:"/posts/123/edit"
      inertia_patch_req errs
  in
  Alcotest.(check int)
    "Inertia PATCH invalid -> 303" 303
    (Http.Response.status inertia_resp);
  Alcotest.(check (option string))
    "Inertia Location" (Some "/posts/123/edit")
    (header_val inertia_resp "Location");
  let popped = Http.Session.pop_errors session in
  Alcotest.(check bool)
    "Errors stored under postEdit bag" true
    (match List.assoc_opt "postEdit" popped with
    | Some fe -> Fe.first "title" fe = Some "Title is required."
    | None -> false);

  (* 8. Negotiation: Browser POST -> 302 redirect *)
  let browser_post_req =
    Http.Request.make ~meth:Camavel_shared.Route.Method.POST ~target:"/posts"
      ~headers:[ ("Accept", "text/html") ]
      ()
  in
  let browser_resp =
    Fr.invalid_response ~session ~fallback_url:"/posts/create" browser_post_req
      errs
  in
  Alcotest.(check int)
    "Browser POST invalid -> 302" 302
    (Http.Response.status browser_resp);

  (* 9. Conflict responses across API (409 JSON), HTMX (409 + HX-Reswap), Inertia (303 + flash.conflict) *)
  let v1 = Result.get_ok (Camavel_shared.Id.Int32_count.of_int 1) in
  let v2 = Result.get_ok (Camavel_shared.Id.Int32_count.of_int 2) in
  let conflict : Fr.version_conflict =
    {
      resource = "post";
      id = "01950000-0000-7000-8000-000000000601";
      expected_version = v1;
      actual_version = v2;
      latest_json = `Assoc [ ("version", `Int 2) ];
      message = "Version conflict (expected 1, actual 2).";
    }
  in
  let api_409 = Fr.conflict_response json_req conflict in
  Alcotest.(check int) "API conflict 409" 409 (Http.Response.status api_409);
  let cjson = Yojson.Safe.from_string (body_string api_409) in
  Alcotest.(check int)
    "expectedVersion = 1" 1
    Yojson.Safe.Util.(member "expectedVersion" cjson |> to_int);
  Alcotest.(check int)
    "actualVersion = 2" 2
    Yojson.Safe.Util.(member "actualVersion" cjson |> to_int);

  let htmx_409 = Fr.conflict_response htmx_req conflict in
  Alcotest.(check int) "HTMX conflict 409" 409 (Http.Response.status htmx_409);
  Alcotest.(check (option string))
    "HTMX conflict HX-Reswap" (Some "outerHTML")
    (header_val htmx_409 "HX-Reswap");

  let s2 = Http.Session.Internal.fresh_at ~now_s:1_700_000_000.0 in
  let inertia_303 =
    Fr.conflict_response ~session:s2 ~fallback_url:"/posts/123/edit"
      inertia_patch_req conflict
  in
  Alcotest.(check int)
    "Inertia conflict 303" 303
    (Http.Response.status inertia_303);
  let flash = Http.Session.pop_flash s2 in
  Alcotest.(check bool)
    "Inertia flash.conflict populated" true
    (match List.assoc_opt "conflict" flash with
    | Some (`Assoc kvs) ->
        List.assoc_opt "expectedVersion" kvs = Some (`Int 1)
        && List.assoc_opt "actualVersion" kvs = Some (`Int 2)
    | _ -> false)

type precog_post_raw = {
  title : string;
  slug : string;
  seq : int64;
  subtitle : string Camavel_shared.Patch.t;
}

let precog_post_contract : precog_post_raw Camavel_shared.Contract.t =
  let module C = Camavel_shared.Contract in
  C.object_ ~name:"PrecogPostRaw"
    (C.Obj.make (fun title slug seq subtitle -> { title; slug; seq; subtitle })
    |> C.Obj.field "title" C.string (fun p -> p.title)
    |> C.Obj.field "slug" C.string (fun p -> p.slug)
    |> C.Obj.field "seq" C.int64_bigint (fun p -> p.seq)
    |> C.Obj.patch_field "subtitle" C.string (fun p -> p.subtitle))

let test_form_request_invalid_raw_and_validation () =
  let module Fr = Camavel.Form_request in
  let json kvs = Fr.Raw_input.of_json_assoc kvs in
  let form fields = Fr.Raw_input.of_form_fields fields in
  (match Fr.Raw_input.field_opt (json [ ("x", `Int 1) ]) "x" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "field_opt accepted an integer");
  (match Fr.Raw_input.field_opt (json [ ("x", `Null) ]) "x" with
  | Ok None -> ()
  | _ -> Alcotest.fail "field_opt null");
  (match Fr.Raw_input.field_opt (json []) "x" with
  | Ok None -> ()
  | _ -> Alcotest.fail "field_opt missing");
  (match Fr.Raw_input.bool_field (json [ ("b", `Int 1) ]) "b" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "bool_field accepted an integer");
  (match
     Fr.Raw_input.bool_field (json [ ("b", `String " ") ]) ~default:true "b"
   with
  | Ok true -> ()
  | _ -> Alcotest.fail "bool_field empty string default");
  (match Fr.Raw_input.bool_field (json [ ("b", `String "maybe") ]) "b" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "bool_field accepted maybe");
  (match Fr.Raw_input.bool_field (form [ ("b", [ "1" ]) ]) "b" with
  | Ok true -> ()
  | _ -> Alcotest.fail "form bool 1");
  (match Fr.Raw_input.bool_field (form [ ("b", [ "" ]) ]) ~default:true "b" with
  | Ok true -> ()
  | _ -> Alcotest.fail "form bool empty default");
  (match Fr.Raw_input.bool_field (form [ ("b", [ "nope" ]) ]) "b" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "form bool accepted nope");
  (match Fr.Raw_input.int32_count_field (json []) "version" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "int32 missing accepted");
  (match
     Fr.Raw_input.int32_count_field
       (json [ ("version", `String "2147483648") ])
       "version"
   with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "int32 overflow accepted");
  (match
     Fr.Raw_input.int32_count_field (json [ ("version", `Bool true) ]) "version"
   with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "int32 accepted bool");
  (match
     Fr.Raw_input.patch_string_field
       (form [ ("x_mode", [ "clear" ]); ("x", [ "ignored" ]) ])
       "x"
   with
  | Ok Camavel_shared.Patch.Clear -> ()
  | _ -> Alcotest.fail "form patch clear failed");
  (match Fr.Raw_input.patch_string_field (form [ ("x", [ "v" ]) ]) "x" with
  | Ok (Camavel_shared.Patch.Set "v") -> ()
  | _ -> Alcotest.fail "form patch set failed");
  (match Fr.Raw_input.patch_string_field (json [ ("x", `Int 1) ]) "x" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "patch accepted integer");

  let mk_req ?(headers = []) ?(body = "") target =
    Camavel_http.Request.make ~headers ~body ~meth:Camavel_http.Method.POST
      ~target ()
  in
  (match
     Fr.decode_raw
       (mk_req "/x"
          ~headers:[ ("Content-Type", "application/json") ]
          ~body:"not-json")
   with
  | Error (Fr.Malformed_body errs) ->
      Alcotest.(check bool)
        "malformed JSON body errors" true
        (not (Camavel.Validation.Field_errors.is_empty errs))
  | _ -> Alcotest.fail "malformed JSON not reported");
  (match
     Fr.decode_raw
       (mk_req "/x"
          ~headers:[ ("Content-Type", "application/json") ]
          ~body:"[]")
   with
  | Error (Fr.Malformed_body _) -> ()
  | _ -> Alcotest.fail "non-object JSON not reported");
  (match Fr.decode_raw (mk_req "/x") with
  | Error (Fr.Unsupported_media_type None) -> ()
  | _ -> Alcotest.fail "missing content type not reported");
  (match
     Fr.validate_raw
       (mk_req "/x"
          ~headers:[ ("Content-Type", "application/json") ]
          ~body:{|{"x":1}|})
       (fun raw -> Fr.Raw_input.field_opt raw "x")
   with
  | Error (`Invalid errs) ->
      Alcotest.(check bool)
        "validate_raw invalid errors" true
        (not (Camavel.Validation.Field_errors.is_empty errs))
  | _ -> Alcotest.fail "validate_raw should return Invalid");
  (match
     Fr.validate_contract Camavel_shared.Contract.string
       (fun s -> Camavel.Validation.ok s)
       (mk_req "/x"
          ~headers:[ ("Content-Type", "application/json") ]
          ~body:{|{"x":"y"}|})
   with
  | Error (`Invalid _) -> ()
  | _ -> Alcotest.fail "validate_contract object for string should be Invalid");
  let desc =
    { Camavel_http.Contract_yojson.path = [ "field"; "sub" ]; message = "bad" }
  in
  let errs = Fr.field_errors_of_contract_errors [ desc ] in
  Alcotest.(check bool)
    "contract errors mapped" true
    (not (Camavel.Validation.Field_errors.is_empty errs));
  Alcotest.(check bool)
    "expects_json_api api path" true
    (Fr.expects_json_api (mk_req "/api/x"));
  Alcotest.(check bool)
    "expects_json_api accept" true
    (Fr.expects_json_api
       (mk_req ~headers:[ ("Accept", "application/json") ] "/x"));
  Alcotest.(check bool)
    "expects_json_api inertia excluded" false
    (Fr.expects_json_api
       (mk_req
          ~headers:[ ("Accept", "application/json"); ("X-Inertia", "true") ]
          "/x"))

let test_form_request_precognition_isolation () =
  let validate_raw_post (raw : Fr.Raw_input.t) =
    let open V.Syntax in
    let+ title =
      Result.bind
        (Fr.Raw_input.field_opt raw "title")
        (V.trimmed_non_empty ~field:"title")
    and+ slug =
      Result.bind (Fr.Raw_input.field_opt raw "slug") (fun opt ->
          Result.bind
            (V.trimmed_non_empty ~field:"slug" opt)
            (V.slug ~field:"slug"))
    and+ body =
      Result.bind
        (Fr.Raw_input.field_opt raw "body")
        (V.trimmed_non_empty ~field:"body")
    in
    (title, slug, body)
  in
  let side_effects = ref 0 in
  let readonly_checks = ref 0 in
  let check_readonly (_title, slug, _body) =
    incr readonly_checks;
    if String.equal slug "taken-slug" then
      V.error "slug" "Slug is already taken."
    else Ok ()
  in
  let on_submit _domain =
    incr side_effects;
    Http.Response.json Http.Status.created (`Assoc [ ("created", `Bool true) ])
  in
  (* 1. Precognitive full pass -> 204, 0 side effects, 1 readonly check *)
  let req_pass =
    Http.Request.make ~meth:Camavel_shared.Route.Method.POST ~target:"/posts"
      ~headers:
        [ ("Content-Type", "application/json"); ("Precognition", "true") ]
      ~body:{|{"title":"Hello","slug":"hello-world","body":"Content"}|} ()
  in
  let r1 =
    Fr.precognition_or_run_raw ~req:req_pass ~validate:validate_raw_post
      ~check_readonly ~on_submit ()
  in
  Alcotest.(check int) "precog pass status 204" 204 (Http.Response.status r1);
  Alcotest.(check (option string))
    "precog pass Precognition header" (Some "true")
    (header_val r1 "Precognition");
  Alcotest.(check (option string))
    "precog pass Precognition-Success header" (Some "true")
    (header_val r1 "Precognition-Success");
  Alcotest.(check (option string))
    "precog pass Vary header" (Some "Precognition") (header_val r1 "Vary");
  Alcotest.(check int) "precog pass 0 side effects" 0 !side_effects;
  Alcotest.(check int) "precog pass 1 readonly check" 1 !readonly_checks;

  (* 2. Precognitive Validate-Only filters errors to requested fields, 0 side effects *)
  let req_scoped_fail =
    Http.Request.make ~meth:Camavel_shared.Route.Method.POST ~target:"/posts"
      ~headers:
        [
          ("Content-Type", "application/json");
          ("Precognition", "true");
          ("Precognition-Validate-Only", "title, slug");
        ]
      ~body:{|{"title":"","slug":"BAD SLUG","body":""}|} ()
  in
  let r2 =
    Fr.precognition_or_run_raw ~req:req_scoped_fail ~validate:validate_raw_post
      ~check_readonly ~on_submit ()
  in
  Alcotest.(check int) "precog fail status 422" 422 (Http.Response.status r2);
  Alcotest.(check (option string))
    "precog fail Precognition header" (Some "true")
    (header_val r2 "Precognition");
  Alcotest.(check (option string))
    "precog fail omits Precognition-Success" None
    (header_val r2 "Precognition-Success");
  let j2 = Yojson.Safe.from_string (body_string r2) in
  let errs2 = Yojson.Safe.Util.(member "errors" j2 |> to_assoc) in
  Alcotest.(check bool) "has title error" true (List.mem_assoc "title" errs2);
  Alcotest.(check bool) "has slug error" true (List.mem_assoc "slug" errs2);
  Alcotest.(check bool)
    "excludes body error" false
    (List.mem_assoc "body" errs2);
  Alcotest.(check int) "precog fail 0 side effects" 0 !side_effects;

  (* 3. Precognitive Validate-Only passes with 204 when invalid fields are outside Validate-Only *)
  let req_scoped_pass =
    Http.Request.make ~meth:Camavel_shared.Route.Method.POST ~target:"/posts"
      ~headers:
        [
          ("Content-Type", "application/json");
          ("Precognition", "true");
          ("Precognition-Validate-Only", "title");
        ]
      ~body:{|{"title":"Valid Title","slug":"BAD SLUG","body":""}|} ()
  in
  let r3 =
    Fr.precognition_or_run_raw ~req:req_scoped_pass ~validate:validate_raw_post
      ~check_readonly ~on_submit ()
  in
  Alcotest.(check int) "precog scoped pass 204" 204 (Http.Response.status r3);
  Alcotest.(check (option string))
    "precog scoped pass Precognition-Success" (Some "true")
    (header_val r3 "Precognition-Success");
  Alcotest.(check int) "precog scoped pass 0 side effects" 0 !side_effects;

  (* 4. Precognitive readonly uniqueness failure -> 422, 0 side effects *)
  let req_taken =
    Http.Request.make ~meth:Camavel_shared.Route.Method.POST ~target:"/posts"
      ~headers:
        [
          ("Content-Type", "application/json");
          ("Precognition", "true");
          ("Precognition-Validate-Only", "slug");
        ]
      ~body:{|{"title":"Hello","slug":"taken-slug","body":"Content"}|} ()
  in
  let r4 =
    Fr.precognition_or_run_raw ~req:req_taken ~validate:validate_raw_post
      ~check_readonly ~on_submit ()
  in
  Alcotest.(check int) "precog readonly fail 422" 422 (Http.Response.status r4);
  Alcotest.(check int) "precog readonly fail 0 side effects" 0 !side_effects;

  (* 5. Standard submit invokes on_submit once *)
  let req_submit =
    Http.Request.make ~meth:Camavel_shared.Route.Method.POST ~target:"/posts"
      ~headers:[ ("Content-Type", "application/json") ]
      ~body:{|{"title":"Hello","slug":"hello-world","body":"Content"}|} ()
  in
  let r5 =
    Fr.precognition_or_run_raw ~req:req_submit ~validate:validate_raw_post
      ~check_readonly ~on_submit ()
  in
  Alcotest.(check int) "standard submit 201" 201 (Http.Response.status r5);
  Alcotest.(check int) "standard submit 1 side effect" 1 !side_effects;

  (* 6. Contract-typed precognition_or_run_contract preserves Patch.t and int64_bigint *)
  let contract_side_effects = ref 0 in
  let validate_contract_post (p : precog_post_raw) =
    let open V.Syntax in
    let+ title = V.trimmed_non_empty ~field:"title" (Some p.title)
    and+ slug = V.slug ~field:"slug" p.slug in
    (title, slug, p.seq, p.subtitle)
  in
  let contract_payload =
    {|{"title":"Hi","slug":"valid-slug","seq":{"$bigint":"9007199254740993"},"subtitle":null}|}
  in
  let req_c_precog =
    Http.Request.make ~meth:Camavel_shared.Route.Method.PATCH ~target:"/posts/1"
      ~headers:
        [ ("Content-Type", "application/json"); ("Precognition", "true") ]
      ~body:contract_payload ()
  in
  let rc1 =
    Fr.precognition_or_run_contract ~req:req_c_precog
      ~contract:precog_post_contract ~validate:validate_contract_post
      ~on_submit:(fun _ ->
        incr contract_side_effects;
        Http.Response.empty Http.Status.ok)
      ()
  in
  Alcotest.(check int) "contract precog 204" 204 (Http.Response.status rc1);
  Alcotest.(check int) "contract precog 0 writes" 0 !contract_side_effects;
  let req_c_submit =
    Http.Request.make ~meth:Camavel_shared.Route.Method.PATCH ~target:"/posts/1"
      ~headers:[ ("Content-Type", "application/json") ]
      ~body:contract_payload ()
  in
  let rc2 =
    Fr.precognition_or_run_contract ~req:req_c_submit
      ~contract:precog_post_contract ~validate:validate_contract_post
      ~on_submit:(fun (_t, _s, seq, sub) ->
        Alcotest.(check int64) "bigint preserved" 9_007_199_254_740_993L seq;
        Alcotest.(check bool)
          "patch Clear preserved" true
          (sub = Camavel_shared.Patch.Clear);
        incr contract_side_effects;
        Http.Response.empty Http.Status.ok)
      ()
  in
  Alcotest.(check int) "contract submit 200" 200 (Http.Response.status rc2);
  Alcotest.(check int) "contract submit 1 write" 1 !contract_side_effects

let test_remaining_validators () =
  let module V = Camavel.Validation in
  let ok_string label v expected =
    Alcotest.(check (result string string))
      label (Ok expected)
      (Result.map_error (fun _ -> "error") v)
  in
  ok_string "required_string trims"
    (V.required_string ~field:"name" (Some "  Ada "))
    "Ada";
  (match V.required_string ~field:"name" (Some "  ") with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "required_string accepted whitespace");
  (match V.required_string ~field:"name" ~trim:false (Some " x ") with
  | Ok " x " -> ()
  | _ -> Alcotest.fail "required_string trim=false");
  (match V.optional_string (Some "  ") with
  | Ok None -> ()
  | _ -> Alcotest.fail "optional_string blank");
  (match V.optional_string ~trim:false (Some " x ") with
  | Ok (Some " x ") -> ()
  | _ -> Alcotest.fail "optional_string trim=false");
  List.iter
    (fun (input, expected) ->
      match V.email ~field:"email" input with
      | Ok v -> Alcotest.(check string) ("email " ^ input) expected v
      | Error _ -> Alcotest.fail ("email rejected: " ^ input))
    [
      ("ADA@Example.TEST", "ada@example.test");
      ("a.b+c@sub.example.test", "a.b+c@sub.example.test");
    ];
  List.iter
    (fun bad ->
      match V.email ~field:"email" bad with
      | Error _ -> ()
      | Ok _ -> Alcotest.fail ("email accepted: " ^ bad))
    [ ""; "a@"; "@b"; "a..b@example.test"; "a@-bad.test"; "a b@example.test" ];
  List.iter
    (fun (input, expected) ->
      match V.slug ~field:"slug" input with
      | Ok v -> Alcotest.(check string) ("slug " ^ input) expected v
      | Error _ -> Alcotest.fail ("slug rejected: " ^ input))
    [ (" hello-world ", "hello-world"); ("a1-b2", "a1-b2") ];
  List.iter
    (fun bad ->
      match V.slug ~field:"slug" bad with
      | Error _ -> ()
      | Ok _ -> Alcotest.fail ("slug accepted: " ^ bad))
    [ ""; "-bad"; "bad-"; "a--b"; "UPPER" ];
  (match V.one_of ~field:"kind" [ ("a", 1); ("b", 2) ] "b" with
  | Ok 2 -> ()
  | _ -> Alcotest.fail "one_of mismatch");
  (match V.one_of ~field:"kind" [ ("a", 1) ] "z" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "one_of accepted unknown");
  (match V.int_range ~field:"n" ~min:2 ~max:4 "3" with
  | Ok 3 -> ()
  | _ -> Alcotest.fail "int_range valid");
  (match V.int_range ~field:"n" ~min:2 ~max:4 "5" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "int_range out of bounds");
  (match V.int32_positive ~field:"count" "42" with
  | Ok _ -> ()
  | Error _ -> Alcotest.fail "int32_positive rejected 42");
  (match V.int32_positive ~field:"count" "0" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "int32_positive accepted zero");
  (match V.float_positive ~field:"price" " 1.25 " with
  | Ok 1.25 -> ()
  | _ -> Alcotest.fail "float_positive valid");
  (match V.float_positive ~field:"price" "NaN" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "float_positive accepted NaN");
  List.iter
    (fun (raw, expected) ->
      match V.bool_string ~field:"flag" raw with
      | Ok v -> Alcotest.(check bool) ("bool " ^ raw) expected v
      | Error _ -> Alcotest.fail ("bool rejected: " ^ raw))
    [
      ("true", true);
      ("1", true);
      ("yes", true);
      ("on", true);
      ("false", false);
      ("0", false);
      ("no", false);
      ("off", false);
    ];
  (match V.bool_string ~field:"flag" "maybe" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "bool accepted maybe");
  (match
     V.confirmed ~field:"password" ~confirmation_field:"password_confirmation"
       "secret" (Some "other")
   with
  | Error errs ->
      Alcotest.(check bool)
        "confirmation error key" true
        (Camavel_http.Field_errors.get "password_confirmation" errs <> [])
  | Ok _ -> Alcotest.fail "confirmed accepted mismatch");
  (match
     V.optional_trimmed ~field:"name"
       (fun ~field s -> V.required_string ~field (Some s))
       (Some "   ")
   with
  | Ok None -> ()
  | _ -> Alcotest.fail "optional_trimmed blank");
  (match V.nested ~prefix:"user" (V.required ~field:"name" None) with
  | Error errs ->
      Alcotest.(check bool)
        "nested prefix" true
        (Camavel_http.Field_errors.get "user.name" errs <> [])
  | Ok _ -> Alcotest.fail "nested accepted None");
  match
    V.all_indexed ~prefix:"items"
      (V.required_string ~field:"name")
      [ Some "a"; None ]
  with
  | Error errs ->
      Alcotest.(check bool)
        "all_indexed prefix" true
        (Camavel_http.Field_errors.get "items.1.name" errs <> [])
  | Ok _ -> Alcotest.fail "all_indexed accepted None"

let () =
  Alcotest.run "test_validation"
    [
      ( "Syntax_accumulation",
        [
          Alcotest.test_case
            "multi-field, nested, all_indexed, and multi-rule accumulation"
            `Quick test_syntax_multi_field_accumulation;
          Alcotest.test_case
            "QCheck2 500-case Field_errors merge and Yojson round-trip" `Quick
            test_qcheck_error_merge_and_yojson;
        ] );
      ( "Field_validators",
        [
          Alcotest.test_case
            "UTF-8 scalar counting and all composable field validators" `Quick
            test_utf8_and_composable_validators;
          Alcotest.test_case "remaining scalar validators" `Quick
            test_remaining_validators;
        ] );
      ( "Form_request",
        [
          Alcotest.test_case
            "JSON/form decoding and Inertia/HTMX/API 422 & 409 negotiation"
            `Quick test_form_request_decode_and_negotiation;
          Alcotest.test_case
            "Precognition raw and contract isolation (zero side effects)" `Quick
            test_form_request_precognition_isolation;
          Alcotest.test_case "invalid Raw_input types and decode failures"
            `Quick test_form_request_invalid_raw_and_validation;
        ] );
    ]
