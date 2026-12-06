(* MIT License. Unit tests for abstract Starter_app.Domain smart constructors and Patch application. *)

module D = Starter_app.Domain
module Patch = Camavel_shared.Patch
module Fe = Camavel_http.Field_errors
module Ids = Starter_shared.Ids

let repeat_str s n =
  let buf = Buffer.create (String.length s * n) in
  for _ = 1 to n do
    Buffer.add_string buf s
  done;
  Buffer.contents buf

let test_email_and_team_slug () =
  let email = Result.get_ok (D.Email.parse "  Ada@Example.COM ") in
  Alcotest.(check string)
    "normalized email" "ada@example.com" (D.Email.to_string email);
  Alcotest.(check string)
    "domain_part" "example.com"
    (D.Email.domain_part email);
  Alcotest.(check string)
    "email pp" "ada@example.com"
    (Format.asprintf "%a" D.Email.pp email);
  Alcotest.(check bool)
    "email rejects invalid" true
    (Result.is_error (D.Email.parse "not-an-email"));
  Alcotest.(check bool)
    "email validate None errors" true
    (Result.is_error (D.Email.validate None));

  let slug = Result.get_ok (D.Team_slug.parse "  acme-corp  ") in
  Alcotest.(check string) "team_slug" "acme-corp" (D.Team_slug.to_string slug);
  let shared = D.Team_slug.to_shared_id slug in
  Alcotest.(check bool)
    "of_shared_id roundtrip" true
    (match D.Team_slug.of_shared_id shared with
    | Ok s2 -> D.Team_slug.equal slug s2
    | Error _ -> false);
  List.iter
    (fun reserved ->
      Alcotest.(check bool)
        ("rejects reserved team_slug " ^ reserved)
        true
        (Result.is_error (D.Team_slug.parse reserved)))
    [ "admin"; "api"; "auth"; "_dev"; "a" ]

let test_password_plain_redaction_and_bounds () =
  let raw = "  pass phrase with spaces \xF0\x9F\x94\x91  " in
  let pwd = Result.get_ok (D.Password_plain.parse raw) in
  Alcotest.(check string)
    "expose_for_hashing preserves leading/trailing spaces verbatim" raw
    (D.Password_plain.expose_for_hashing pwd);
  Alcotest.(check string)
    "pp always prints <REDACTED>" "<REDACTED>"
    (Format.asprintf "%a" D.Password_plain.pp pwd);
  Alcotest.(check int)
    "min_bytes matches Camavel.Auth.Password.min_password_bytes"
    Camavel.Auth.Password.min_password_bytes D.Password_plain.min_bytes;
  Alcotest.(check bool)
    "rejects < 12 bytes" true
    (Result.is_error (D.Password_plain.parse "12345678901"));
  Alcotest.(check bool)
    "accepts 12 bytes" true
    (Result.is_ok (D.Password_plain.parse "123456789012"));
  Alcotest.(check bool)
    "rejects NUL byte" true
    (Result.is_error (D.Password_plain.parse "abcdef\x00ghijkl"));
  Alcotest.(check bool)
    "rejects invalid UTF-8" true
    (Result.is_error (D.Password_plain.parse "abcdefghijkl\xFF"));
  Alcotest.(check bool)
    "rejects > 128 bytes" true
    (Result.is_error (D.Password_plain.parse (String.make 129 'a')));
  Alcotest.(check bool)
    "validate_confirmed matches and accumulates errors" true
    (Result.is_ok
       (D.Password_plain.validate_confirmed ~password:(Some "secret123456")
          ~confirmation:(Some "secret123456") ())
    &&
    match
      D.Password_plain.validate_confirmed ~password:(Some "short")
        ~confirmation:(Some "other") ()
    with
    | Error fe ->
        Fe.for_field "password" fe <> []
        && Fe.for_field "password_confirmation" fe <> []
    | Ok _ -> false)

let test_post_smart_constructors_and_apply_patch () =
  let emoji_180 = repeat_str "\xF0\x9F\x9A\x80" 180 in
  let emoji_181 = repeat_str "\xF0\x9F\x9A\x80" 181 in
  Alcotest.(check bool)
    "Post_subtitle accepts 180 multi-byte scalars" true
    (Result.is_ok (D.Posts.Post_subtitle.parse emoji_180));
  Alcotest.(check bool)
    "Post_subtitle rejects 181 scalars" true
    (Result.is_error (D.Posts.Post_subtitle.parse emoji_181));
  Alcotest.(check bool)
    "Post_subtitle rejects empty Set" true
    (match D.Posts.Post_subtitle.parse "   " with
    | Error msg -> String.length msg > 0
    | Ok _ -> false);
  Alcotest.(check bool)
    "Post_subtitle.validate_patch Clear -> Ok Clear" true
    (D.Posts.Post_subtitle.validate_patch Patch.Clear = Ok Patch.Clear);

  let id =
    Result.get_ok (Ids.Post_id.of_string "01950000-0000-7000-8000-000000000601")
  in
  let author_id =
    Result.get_ok (Ids.User_id.of_string "01950000-0000-7000-8000-000000000501")
  in
  let v1 = Result.get_ok (Ids.Int32_count.of_int 1) in
  let v2 = Result.get_ok (Ids.Int32_count.of_int 2) in
  let post : D.Posts.post =
    {
      id;
      team_slug = Result.get_ok (D.Team_slug.parse "acme");
      author_id;
      slug = Result.get_ok (D.Posts.Post_slug.parse "hello-ocaml");
      title = Result.get_ok (D.Posts.Post_title.parse "Hello");
      subtitle = Some (Result.get_ok (D.Posts.Post_subtitle.parse "Sub 1"));
      body = Result.get_ok (D.Posts.Post_body.parse "Body text.");
      status = D.Posts.Post_status.Draft;
      version = v1;
      updated_at = "2026-12-05T10:00:00Z";
    }
  in
  (* Pure apply_patch: Keep title, Clear subtitle, match version -> v2 *)
  let p_clear : D.Posts.validated_patch =
    {
      title = Patch.Keep;
      slug = Patch.Keep;
      subtitle = Patch.Clear;
      body = Patch.Keep;
      expected_version = v1;
    }
  in
  let updated = Result.get_ok (D.Posts.apply_patch post p_clear) in
  Alcotest.(check bool)
    "subtitle cleared" true
    (Option.is_none updated.subtitle);
  Alcotest.(check int32)
    "version incremented to 2" 2l
    (Ids.Int32_count.to_int32 updated.version);
  Alcotest.(check string)
    "title kept" "Hello"
    (D.Posts.Post_title.to_string updated.title);
  (* Stale version fails *)
  Alcotest.(check bool)
    "stale version returns Version_conflict" true
    (D.Posts.apply_patch updated p_clear = Error `Version_conflict);
  (* Clearing required field fails *)
  let p_bad_clear : D.Posts.validated_patch =
    { p_clear with title = Patch.Clear; expected_version = v2 }
  in
  Alcotest.(check bool)
    "clearing required title returns Cannot_clear_required" true
    (D.Posts.apply_patch updated p_bad_clear = Error `Cannot_clear_required)

let () =
  Alcotest.run "test_domain_types"
    [
      ( "domain_types",
        [
          Alcotest.test_case "Email and Team_slug invariants" `Quick
            test_email_and_team_slug;
          Alcotest.test_case "Password_plain redaction and NIST bounds" `Quick
            test_password_plain_redaction_and_bounds;
          Alcotest.test_case "Posts smart constructors and pure apply_patch"
            `Quick test_post_smart_constructors_and_apply_patch;
        ] );
    ]
