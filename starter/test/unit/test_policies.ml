(* MIT License. Pure offline unit and QCheck2 tests for Post_policy and Attachment_policy without Eio or DB handles. *)

module Gate = Camavel.Gate
module Session = Camavel_http.Session
module Ids = Starter_shared.Ids
module D = Starter_app.Domain
module Post_policy = Starter_app.Policies.Post_policy
module Attachment_policy = Starter_app.Policies.Attachment_policy

let ok_exn = function Ok v -> v | Error msg -> Alcotest.fail msg
let uid s = ok_exn (Ids.User_id.of_string s)
let pid s = ok_exn (Ids.Post_id.of_string s)
let aid s = ok_exn (Ids.Attachment_id.of_string s)
let shared_team s = ok_exn (Ids.Team_slug.of_string s)
let domain_team s = ok_exn (D.Team_slug.parse s)

let make_principal ~id ~email ~verified : Session.Principal.t =
  {
    user_id = uid id;
    email;
    email_verified_at = (if verified then Some "2026-12-05T10:00:00Z" else None);
  }

let make_post ~author_id ~team ~published : D.Posts.post =
  {
    id = pid "01950000-0000-7000-8000-000000000101";
    team_slug = domain_team team;
    author_id = uid author_id;
    slug = ok_exn (D.Posts.Post_slug.parse "hello-camavel");
    title = ok_exn (D.Posts.Post_title.parse "Hello Camavel");
    subtitle = None;
    body = ok_exn (D.Posts.Post_body.parse "Pure offline policy tests.");
    status =
      (if published then D.Posts.Post_status.Published "2026-12-05T11:00:00Z"
       else D.Posts.Post_status.Draft);
    version = Ids.Int32_count.one;
    updated_at = "2026-12-05T11:00:00Z";
  }

let test_post_policy_matrix () =
  let author_unver =
    make_principal ~id:"u-author" ~email:"author@example.com" ~verified:false
  in
  let author_ver =
    make_principal ~id:"u-author" ~email:"author@example.com" ~verified:true
  in
  let other_ver =
    make_principal ~id:"u-other" ~email:"other@example.com" ~verified:true
  in
  let vp_author =
    Option.get (Session.Verified_principal.of_principal author_ver)
  in
  let vp_other =
    Option.get (Session.Verified_principal.of_principal other_ver)
  in
  let team_acme = shared_team "acme" in
  let team_beta = shared_team "beta" in
  let draft = make_post ~author_id:"u-author" ~team:"acme" ~published:false in
  let pub = make_post ~author_id:"u-author" ~team:"acme" ~published:true in

  (* view *)
  Alcotest.(check bool)
    "anon can view published post in active team" true
    (Gate.is_allowed
       (Post_policy.view ~principal:None ~active_team:team_acme pub));
  Alcotest.(check bool)
    "anon cannot view draft post" true
    (Gate.is_denied
       (Post_policy.view ~principal:None ~active_team:team_acme draft));
  Alcotest.(check bool)
    "author can view own draft in active team" true
    (Gate.is_allowed
       (Post_policy.view ~principal:(Some author_unver) ~active_team:team_acme
          draft));
  Alcotest.(check bool)
    "other user cannot view author's draft" true
    (Gate.is_denied
       (Post_policy.view ~principal:(Some other_ver) ~active_team:team_acme
          draft));
  Alcotest.(check bool)
    "cross-team access denied even for author on published post" true
    (Gate.is_denied
       (Post_policy.view ~principal:(Some author_ver) ~active_team:team_beta pub));

  (* create *)
  Alcotest.(check bool)
    "create in active team allowed" true
    (Gate.is_allowed
       (Post_policy.create ~principal:author_unver ~active_team:team_acme
          ~target_team:team_acme));
  Alcotest.(check bool)
    "create in foreign team denied" true
    (Gate.is_denied
       (Post_policy.create ~principal:author_unver ~active_team:team_acme
          ~target_team:team_beta));

  (* update & can_edit *)
  Alcotest.(check bool)
    "author can update in active team" true
    (Gate.is_allowed
       (Post_policy.update ~principal:author_unver ~active_team:team_acme draft)
    && Post_policy.can_edit ~active_team:team_acme author_unver draft);
  Alcotest.(check bool)
    "author denied update across foreign team" true
    (Gate.is_denied
       (Post_policy.update ~principal:author_ver ~active_team:team_beta draft)
    && not (Post_policy.can_edit ~active_team:team_beta author_ver draft));
  Alcotest.(check bool)
    "other user cannot update" true
    (Gate.is_denied
       (Post_policy.update ~principal:other_ver ~active_team:team_acme draft)
    && not (Post_policy.can_edit ~active_team:team_acme other_ver draft));

  (* publish *)
  Alcotest.(check bool)
    "verified author can publish in active team" true
    (Gate.is_allowed
       (Post_policy.publish ~verified:vp_author ~active_team:team_acme draft));
  Alcotest.(check bool)
    "verified author cannot publish across foreign team" true
    (Gate.is_denied
       (Post_policy.publish ~verified:vp_author ~active_team:team_beta draft));
  Alcotest.(check bool)
    "verified non-author cannot publish" true
    (Gate.is_denied
       (Post_policy.publish ~verified:vp_other ~active_team:team_acme draft));

  (* delete *)
  Alcotest.(check bool)
    "unverified author can delete draft in active team" true
    (Gate.is_allowed
       (Post_policy.delete ~principal:author_unver ~active_team:team_acme draft));
  Alcotest.(check bool)
    "verified author cannot delete across foreign team" true
    (Gate.is_denied
       (Post_policy.delete ~principal:author_ver ~active_team:team_beta draft)
    && Gate.is_denied
         (Post_policy.delete ~principal:author_ver ~active_team:team_beta pub));
  Alcotest.(check bool)
    "unverified author cannot delete published post" true
    (Gate.is_denied
       (Post_policy.delete ~principal:author_unver ~active_team:team_acme pub));
  Alcotest.(check bool)
    "verified author can delete published post in active team" true
    (Gate.is_allowed
       (Post_policy.delete ~principal:author_ver ~active_team:team_acme pub));
  Alcotest.(check bool)
    "verified non-author cannot delete draft or published" true
    (Gate.is_denied
       (Post_policy.delete ~principal:other_ver ~active_team:team_acme draft)
    && Gate.is_denied
         (Post_policy.delete ~principal:other_ver ~active_team:team_acme pub))

let test_attachment_policy_matrix () =
  Alcotest.(check string)
    "Private to_string" "private"
    (Attachment_policy.visibility_to_string Attachment_policy.Private);
  Alcotest.(check string)
    "Team to_string" "team"
    (Attachment_policy.visibility_to_string Attachment_policy.Team);
  Alcotest.(check bool)
    "visibility_of_string private/team" true
    (Attachment_policy.visibility_of_string "PRIVATE" = Ok Private
    && Attachment_policy.visibility_of_string " team " = Ok Team
    && Result.is_error (Attachment_policy.visibility_of_string "public"));

  let author =
    make_principal ~id:"u-author" ~email:"a@example.com" ~verified:true
  in
  let uploader =
    make_principal ~id:"u-uploader" ~email:"u@example.com" ~verified:true
  in
  let teammate =
    make_principal ~id:"u-teammate" ~email:"t@example.com" ~verified:true
  in
  let team_acme = shared_team "acme" in
  let team_beta = shared_team "beta" in
  let draft = make_post ~author_id:"u-author" ~team:"acme" ~published:false in
  let pub = make_post ~author_id:"u-author" ~team:"acme" ~published:true in

  (* upload *)
  Alcotest.(check bool)
    "author can upload in active team" true
    (Gate.is_allowed
       (Attachment_policy.upload ~principal:author ~active_team:team_acme draft));
  Alcotest.(check bool)
    "author denied upload across foreign team" true
    (Gate.is_denied
       (Attachment_policy.upload ~principal:author ~active_team:team_beta draft));
  Alcotest.(check bool)
    "non-author cannot upload" true
    (Gate.is_denied
       (Attachment_policy.upload ~principal:teammate ~active_team:team_acme
          draft));

  (* view_list *)
  Alcotest.(check bool)
    "anon cannot list attachments" true
    (Gate.is_denied
       (Attachment_policy.view_list ~principal:None ~active_team:team_acme pub));
  Alcotest.(check bool)
    "author can list attachments on own draft in active team" true
    (Gate.is_allowed
       (Attachment_policy.view_list ~principal:(Some author)
          ~active_team:team_acme draft));
  Alcotest.(check bool)
    "teammate cannot list attachments on another author's draft" true
    (Gate.is_denied
       (Attachment_policy.view_list ~principal:(Some teammate)
          ~active_team:team_acme draft));
  Alcotest.(check bool)
    "teammate can list attachments on published post in same team" true
    (Gate.is_allowed
       (Attachment_policy.view_list ~principal:(Some teammate)
          ~active_team:team_acme pub));
  Alcotest.(check bool)
    "teammate denied list on cross-team published post" true
    (Gate.is_denied
       (Attachment_policy.view_list ~principal:(Some teammate)
          ~active_team:team_beta pub));

  let make_subject ~published ~visibility : Attachment_policy.subject =
    {
      attachment_id = aid "att-1";
      post_id = draft.id;
      post_author_id = uid "u-author";
      post_team_slug = team_acme;
      post_is_published = published;
      uploaded_by = Some (uid "u-uploader");
      visibility;
    }
  in
  let priv_pub = make_subject ~published:true ~visibility:Private in
  let team_draft = make_subject ~published:false ~visibility:Team in
  let team_pub = make_subject ~published:true ~visibility:Team in

  (* Private download *)
  Alcotest.(check bool)
    "anon denied private download" true
    (Gate.is_denied
       (Attachment_policy.download ~principal:None ~active_team:team_acme
          priv_pub));
  Alcotest.(check bool)
    "author and uploader allowed private download" true
    (Gate.is_allowed
       (Attachment_policy.download ~principal:(Some author)
          ~active_team:team_acme priv_pub)
    && Gate.is_allowed
         (Attachment_policy.download ~principal:(Some uploader)
            ~active_team:team_acme priv_pub));
  Alcotest.(check bool)
    "teammate denied private download" true
    (Gate.is_denied
       (Attachment_policy.download ~principal:(Some teammate)
          ~active_team:team_acme priv_pub));

  (* Team download *)
  Alcotest.(check bool)
    "anon denied team download" true
    (Gate.is_denied
       (Attachment_policy.download ~principal:None ~active_team:team_acme
          team_pub));
  Alcotest.(check bool)
    "teammate allowed team download on published post in same team" true
    (Gate.is_allowed
       (Attachment_policy.download ~principal:(Some teammate)
          ~active_team:team_acme team_pub));
  Alcotest.(check bool)
    "teammate denied team download on cross-team published post" true
    (Gate.is_denied
       (Attachment_policy.download ~principal:(Some teammate)
          ~active_team:team_beta team_pub));
  Alcotest.(check bool)
    "teammate denied team download on draft post" true
    (Gate.is_denied
       (Attachment_policy.download ~principal:(Some teammate)
          ~active_team:team_acme team_draft));
  Alcotest.(check bool)
    "author and uploader allowed team download on draft post in same team" true
    (Gate.is_allowed
       (Attachment_policy.download ~principal:(Some author)
          ~active_team:team_acme team_draft)
    && Gate.is_allowed
         (Attachment_policy.download ~principal:(Some uploader)
            ~active_team:team_acme team_draft));

  (* delete *)
  Alcotest.(check bool)
    "author and uploader can delete attachment in active team; teammate and \
     cross-team denied"
    true
    (Gate.is_allowed
       (Attachment_policy.delete ~principal:author ~active_team:team_acme
          priv_pub)
    && Gate.is_allowed
         (Attachment_policy.delete ~principal:uploader ~active_team:team_acme
            priv_pub)
    && Gate.is_denied
         (Attachment_policy.delete ~principal:teammate ~active_team:team_acme
            priv_pub)
    && Gate.is_denied
         (Attachment_policy.delete ~principal:author ~active_team:team_beta
            priv_pub))

let test_qcheck_500_policy_combinations () =
  let users = [| "u-1"; "u-2"; "u-3" |] in
  let teams = [| "acme"; "beta"; "gamma" |] in
  let gen_case =
    QCheck2.Gen.(
      let* caller_opt = option (pair (int_range 0 2) bool) in
      let* author_idx = int_range 0 2 in
      let* uploader_opt = option (int_range 0 2) in
      let* post_team_idx = int_range 0 2 in
      let* active_team_idx = int_range 0 2 in
      let* is_published = bool in
      let* is_private = bool in
      return
        ( caller_opt,
          author_idx,
          uploader_opt,
          post_team_idx,
          active_team_idx,
          is_published,
          is_private ))
  in
  let prop =
    QCheck2.Test.make ~count:500
      ~name:"500 offline QCheck2 Post_policy and Attachment_policy invariants"
      gen_case
      (fun
        ( caller_opt,
          author_idx,
          uploader_opt,
          post_team_idx,
          active_team_idx,
          is_published,
          is_private )
      ->
        let author_id = users.(author_idx) in
        let post_team = teams.(post_team_idx) in
        let active_team = shared_team teams.(active_team_idx) in
        let post =
          make_post ~author_id ~team:post_team ~published:is_published
        in
        let principal =
          Option.map
            (fun (idx, verified) ->
              make_principal ~id:users.(idx) ~email:"u@example.com" ~verified)
            caller_opt
        in
        let same_team = post_team_idx = active_team_idx in
        let is_author =
          match caller_opt with
          | Some (idx, _) -> idx = author_idx
          | None -> false
        in
        let is_uploader =
          match (caller_opt, uploader_opt) with
          | Some (c, _), Some u -> c = u
          | _ -> false
        in
        let expected_post_view = same_team && (is_published || is_author) in
        let post_view_ok =
          Gate.is_allowed (Post_policy.view ~principal ~active_team post)
          = expected_post_view
        in
        let subj : Attachment_policy.subject =
          {
            attachment_id = aid "att-qc";
            post_id = post.id;
            post_author_id = uid author_id;
            post_team_slug = shared_team post_team;
            post_is_published = is_published;
            uploaded_by = Option.map (fun idx -> uid users.(idx)) uploader_opt;
            visibility = (if is_private then Private else Team);
          }
        in
        let expected_att_dl =
          match caller_opt with
          | None -> false
          | Some _ ->
              if not same_team then false
              else if is_private then is_author || is_uploader
              else is_published || is_author || is_uploader
        in
        let att_dl_ok =
          Gate.is_allowed
            (Attachment_policy.download ~principal ~active_team subj)
          = expected_att_dl
        in
        let expected_att_list =
          match caller_opt with
          | None -> false
          | Some _ -> same_team && (is_published || is_author)
        in
        let att_list_ok =
          Gate.is_allowed
            (Attachment_policy.view_list ~principal ~active_team post)
          = expected_att_list
        in
        let mut_ok =
          match principal with
          | None -> true
          | Some p ->
              let is_verified = Option.is_some p.email_verified_at in
              let publish_ok =
                match Session.Verified_principal.of_principal p with
                | None -> true
                | Some vp ->
                    Gate.is_allowed
                      (Post_policy.publish ~verified:vp ~active_team post)
                    = (same_team && is_author)
              in
              Gate.is_allowed
                (Post_policy.update ~principal:p ~active_team post)
              = (same_team && is_author)
              && publish_ok
              && Gate.is_allowed
                   (Post_policy.delete ~principal:p ~active_team post)
                 = (same_team && is_author
                   && ((not is_published) || is_verified))
              && Gate.is_allowed
                   (Attachment_policy.upload ~principal:p ~active_team post)
                 = (same_team && is_author)
              && Gate.is_allowed
                   (Attachment_policy.delete ~principal:p ~active_team subj)
                 = (same_team && (is_author || is_uploader))
        in
        post_view_ok && att_dl_ok && att_list_ok && mut_ok)
  in
  QCheck2.Test.check_exn prop

let () =
  Alcotest.run "test_policies"
    [
      ( "Post_policy",
        [
          Alcotest.test_case "deterministic policy matrix" `Quick
            test_post_policy_matrix;
        ] );
      ( "Attachment_policy",
        [
          Alcotest.test_case "deterministic Private/Team matrix" `Quick
            test_attachment_policy_matrix;
        ] );
      ( "Policy_properties",
        [
          Alcotest.test_case
            "QCheck2 500 random principal/team/visibility cases" `Quick
            test_qcheck_500_policy_combinations;
        ] );
    ]
