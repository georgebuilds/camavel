(* MIT License. Dual-dialect SQLite 3 and PostgreSQL 16 Helpdesk pilot feature suite. *)

module Http = Camavel_http
module Inertia = Camavel_inertia
module Client = Camavel_test.Test_client
module Auth_harness = Camavel_test.Auth_harness
module Patch = Camavel_shared.Patch
module Ids = Camavel_shared.Ids
module Tickets_contract = Helpdesk_shared.Tickets_contract
module Web_paths = Helpdesk_shared.Web_paths
module Api_paths = Helpdesk_shared.Api_paths

let migrations_dir () =
  let candidates =
    [
      "../../database/migrations";
      "../database/migrations";
      "database/migrations";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some d -> d
  | None -> failwith "Could not locate database/migrations"

let count_jobs pool =
  let req =
    Caqti_request.Infix.(
      (Caqti_type.unit ->! Caqti_type.int64) @@ "SELECT COUNT(*) FROM jobs")
  in
  Camavel_db.Query.On_pool.find ~name:"helpdesk_test.count_jobs" pool req ()

let make_env ~sw ~stdenv ~pool ~storage_root =
  let cfg =
    Camavel.Config.make_test ~asset_version:"helpdesk-test-v1"
      ~storage_local_root:storage_root ()
  in
  let executor_pool =
    Eio.Executor_pool.create ~sw ~domain_count:1 stdenv#domain_mgr
  in
  let sessions = Http.Session.Store.in_memory () in
  Camavel.Env.make ~config:cfg ~clock:stdenv#clock ~fs:stdenv#fs
    ~net:(stdenv#net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
    ~executor_pool ~db:pool ~sessions ()

let make_handler env =
  Helpdesk_app.Application.make_handler
    ~inertia_assets:
      (Inertia.Vite.test_stub ~asset_version:"helpdesk-test-v1" ())
    env

let principal_of_user (u : Helpdesk_app.Models.Accounts.user) :
    Http.Session.Principal.t =
  { user_id = u.id; email = u.email; email_verified_at = u.email_verified_at }

let build_multipart ~boundary ~filename ~content_type ~payload =
  Printf.sprintf
    "--%s\r\n\
     Content-Disposition: form-data; name=\"file\"; filename=\"%s\"\r\n\
     Content-Type: %s\r\n\
     \r\n\
     %s\r\n\
     --%s--\r\n"
    boundary filename content_type payload boundary

let valid_png_bytes =
  "\x89PNG\r\n\
   \x1a\n\
   \x00\x00\x00\rIHDR\x00\x00\x00\x01\x00\x00\x00\x01\x08\x02\x00\x00\x00\x90wS\xde\x00\x00\x00\x0cIDATx\x9cc\xf8\xcf\xc0\x00\x00\x03\x01\x01\x00\x18\xdd\x8d\xb0\x00\x00\x00\x00IEND\xaeB`\x82"

let with_temp_storage f =
  let dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "helpdesk-test-storage-%d-%06x" (Unix.getpid ())
         (Random.bits () land 0xffffff))
  in
  Unix.mkdir dir 0o700;
  Fun.protect
    ~finally:(fun () -> ignore (Sys.command ("rm -rf " ^ Filename.quote dir)))
    (fun () -> f dir)

let test_helpdesk_end_to_end _dialect pool =
  with_temp_storage @@ fun storage_root ->
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  Helpdesk_test_support.Factories.reset_sequences ();
  let env = make_env ~sw ~stdenv ~pool ~storage_root in
  let handler = make_handler env in

  let lead_a =
    Helpdesk_test_support.Factories.User_factory.create
      ~email:"lead-a@alpha.test" pool
  in
  let agent_a1 =
    Helpdesk_test_support.Factories.User_factory.create ~email:"a1@alpha.test"
      pool
  in
  let agent_a2 =
    Helpdesk_test_support.Factories.User_factory.create ~email:"a2@alpha.test"
      pool
  in
  let lead_b =
    Helpdesk_test_support.Factories.User_factory.create
      ~email:"lead-b@beta.test" pool
  in

  let team_a_id =
    Helpdesk_app.Models.Helpdesk.new_team_id ~clock:env.clock ()
  in
  let team_b_id =
    Helpdesk_app.Models.Helpdesk.new_team_id ~clock:env.clock ()
  in
  ignore
    (Camavel_db.Tx.transaction pool (fun tx ->
         let ta =
           Helpdesk_app.Models.Helpdesk.create_team_tx tx ~id:team_a_id
             ~slug:"alpha" ~name:"Team Alpha"
         in
         let tb =
           Helpdesk_app.Models.Helpdesk.create_team_tx tx ~id:team_b_id
             ~slug:"beta" ~name:"Team Beta"
         in
         Helpdesk_app.Models.Helpdesk.add_membership_tx tx ~team_id:ta.id
           ~user_id:lead_a.id ~role:Tickets_contract.Lead;
         Helpdesk_app.Models.Helpdesk.add_membership_tx tx ~team_id:ta.id
           ~user_id:agent_a1.id ~role:Tickets_contract.Agent;
         Helpdesk_app.Models.Helpdesk.add_membership_tx tx ~team_id:ta.id
           ~user_id:agent_a2.id ~role:Tickets_contract.Agent;
         Helpdesk_app.Models.Helpdesk.add_membership_tx tx ~team_id:tb.id
           ~user_id:lead_b.id ~role:Tickets_contract.Lead;
         Ok ()));

  let anon = Client.make ~sw handler in
  let lead_a_client =
    Client.make ~sw handler
    |> Auth_harness.acting_as ~store:env.sessions ~clock:env.clock
         (principal_of_user lead_a)
  in
  let agent_a2_client =
    Client.make ~sw handler
    |> Auth_harness.acting_as ~store:env.sessions ~clock:env.clock
         (principal_of_user agent_a2)
  in
  let lead_b_client =
    Client.make ~sw handler
    |> Auth_harness.acting_as ~store:env.sessions ~clock:env.clock
         (principal_of_user lead_b)
  in

  (* 1. Unauthenticated access redirects web /tickets and returns 401 on /api/tickets *)
  let r_unauth_web = Client.get_route anon Web_paths.tickets_index () in
  Client.assert_status 302 r_unauth_web;
  Client.assert_header "Location" "/login" r_unauth_web;
  Client.assert_status 401
    (Client.get_route anon Api_paths.api_tickets_index ());

  (* 2. Applicative Store_ticket validation accumulates multiple field errors *)
  let r_bad_create =
    Client.post_inertia lead_a_client ~error_bag:"ticketCreate" "/tickets"
      (`Assoc
         [
           ("subject", `String "ab");
           ("description", `String "   ");
           ("priority", `String "critical-invalid");
           ("sla_due_at", `String "not-a-timestamp");
         ])
  in
  Client.assert_status 302 r_bad_create;
  let r_bad_page =
    Client.follow_redirect lead_a_client ~as_inertia:true r_bad_create
  in
  Client.assert_status 200 r_bad_page;
  Client.assert_inertia_error ~bag:"ticketCreate" ~field:"subject"
    ~substring:"4" r_bad_page;
  Client.assert_inertia_error ~bag:"ticketCreate" ~field:"description"
    ~substring:"required" r_bad_page;
  Client.assert_inertia_error ~bag:"ticketCreate" ~field:"priority"
    ~substring:"Priority" r_bad_page;
  Client.assert_inertia_error ~bag:"ticketCreate" ~field:"sla_due_at"
    ~substring:"RFC 3339" r_bad_page;

  (* 3. Valid ticket creation redirects to Tickets/Show with 64-bit escalation_seq *)
  let r_store =
    Client.post_inertia lead_a_client ~error_bag:"ticketCreate" "/tickets"
      (`Assoc
         [
           ("subject", `String "EU edge TLS handshake timeout");
           ("description", `String "502 errors during TLS session resumption.");
           ("priority", `String "high");
           ("sla_due_at", `String "2026-12-31T23:59:59Z");
         ])
  in
  Client.assert_status 302 r_store;
  let show_path =
    match
      List.find_map
        (fun (k, v) ->
          if String.equal (String.lowercase_ascii k) "location" then Some v
          else None)
        r_store.headers
    with
    | Some l -> l
    | None -> Alcotest.fail "Missing Location redirect after ticket store"
  in
  let ticket_id_str = String.sub show_path 9 (String.length show_path - 9) in
  let ticket_id =
    Result.get_ok (Tickets_contract.Ticket_id.of_string ticket_id_str)
  in
  let r_show = Client.get_inertia lead_a_client show_path in
  Client.assert_status 200 r_show;
  let show_page = Client.assert_inertia_component "Tickets/Show" r_show in
  let esc_json =
    Yojson.Safe.Util.(
      member "ticket" show_page.props |> member "escalation_seq")
  in
  Alcotest.(check string)
    "escalation_seq preserves 64-bit integer above 2^53-1" "9007199254740993"
    Yojson.Safe.Util.(member "$bigint" esc_json |> to_string);

  (* 4. 3-state Patch.t triage: Set assignee_id + resolution_summary + status, Keep priority *)
  Alcotest.(check int64) "0 jobs before assignment" 0L (count_jobs pool);
  let r_assign =
    Client.patch_json lead_a_client
      (Printf.sprintf "/api/tickets/%s" ticket_id_str)
      (`Assoc
         [
           ("status", `String "triaged");
           ("assignee_id", `String (Ids.User_id.to_string agent_a1.id));
           ("resolution_summary", `String "Investigating TLS ticket cache.");
           ("version", `Int 1);
         ])
  in
  Client.assert_status 200 r_assign;
  let assign_json = Yojson.Safe.from_string r_assign.body in
  Alcotest.(check int)
    "version incremented to 2" 2
    Yojson.Safe.Util.(member "version" assign_json |> to_int);
  Alcotest.(check string)
    "priority kept as high" "high"
    Yojson.Safe.Util.(
      member "priority" assign_json |> member "kind" |> to_string);
  Alcotest.(check string)
    "assignee set to a1" "a1@alpha.test"
    Yojson.Safe.Util.(
      member "assignee" assign_json |> member "email" |> to_string);
  Alcotest.(check int64)
    "Ticket_assigned_mail enqueued transactionally" 1L (count_jobs pool);

  (* 5. Pure Ticket_policy: agent_a2 cannot triage ticket assigned to agent_a1 (403),
        and lead_b from Team Beta cannot view or triage Team Alpha ticket (403) *)
  let r_other_agent_403 =
    Client.patch_json agent_a2_client
      (Printf.sprintf "/api/tickets/%s" ticket_id_str)
      (`Assoc [ ("status", `String "resolved"); ("version", `Int 2) ])
  in
  Client.assert_status 403 r_other_agent_403;
  let r_cross_team_view_403 =
    Client.get lead_b_client (Printf.sprintf "/api/tickets/%s" ticket_id_str)
  in
  Client.assert_status 403 r_cross_team_view_403;
  let r_cross_team_triage_403 =
    Client.patch_json lead_b_client
      (Printf.sprintf "/api/tickets/%s" ticket_id_str)
      (`Assoc [ ("status", `String "resolved"); ("version", `Int 2) ])
  in
  Client.assert_status 403 r_cross_team_triage_403;

  (* 6. Stale optimistic version returns 409 Conflict *)
  let r_stale_409 =
    Client.patch_json lead_a_client
      (Printf.sprintf "/api/tickets/%s" ticket_id_str)
      (`Assoc [ ("status", `String "resolved"); ("version", `Int 1) ])
  in
  Client.assert_status 409 r_stale_409;

  (* 7. 3-state Patch.t Clear: explicit null clears assignee_id and resolution_summary while keeping status *)
  let r_clear =
    Client.patch_json lead_a_client
      (Printf.sprintf "/api/tickets/%s" ticket_id_str)
      (`Assoc
         [
           ("assignee_id", `Null);
           ("resolution_summary", `Null);
           ("version", `Int 2);
         ])
  in
  Client.assert_status 200 r_clear;
  let cleared_json = Yojson.Safe.from_string r_clear.body in
  Alcotest.(check int)
    "version incremented to 3" 3
    Yojson.Safe.Util.(member "version" cleared_json |> to_int);
  Alcotest.(check string)
    "status kept as triaged" "triaged"
    Yojson.Safe.Util.(
      member "status" cleared_json |> member "kind" |> to_string);
  Alcotest.(check bool)
    "assignee cleared to null" true
    (Yojson.Safe.Util.member "assignee" cleared_json = `Null);
  Alcotest.(check bool)
    "resolution_summary cleared to null" true
    (Yojson.Safe.Util.member "resolution_summary" cleared_json = `Null);

  (* 8. Transactional Ticket_assigned_mail rollback safety: rolled-back tx enqueues 0 new jobs *)
  let jobs_before_rollback = count_jobs pool in
  let ctx : Helpdesk_app.Http.Context.t =
    {
      env;
      inertia =
        Inertia.Config.make
          ~asset_version:(fun () -> "helpdesk-test-v1")
          ~shared_props:(fun _ _ -> [])
          (Inertia.Vite.test_stub ~asset_version:"helpdesk-test-v1" ());
      default_team_slug =
        Result.get_ok (Helpdesk_shared.Ids.Team_slug.of_string "alpha");
      posts_per_page = 20;
      auth =
        Camavel.Auth.create ~env
          ~repo:Helpdesk_app.Models.Accounts.auth_repository ();
      notify_password_reset = (fun ~tx:_ ~user_id:_ ~email:_ ~reset_url:_ -> ());
    }
  in
  let rolled_back =
    try
      ignore
        (Helpdesk_app.Http.Controllers.Tickets.perform_triage
           ~on_after_triage:(fun _tx -> failwith "simulated rollback")
           ~ctx ~principal:(principal_of_user lead_a) ~ticket_id
           {
             priority = Patch.Keep;
             status = Patch.Keep;
             assignee_id = Patch.Set agent_a2.id;
             resolution_summary = Patch.Keep;
             version = Result.get_ok (Ids.Int32_count.of_int 3);
           });
      false
    with Failure _ -> true
  in
  Alcotest.(check bool) "triage rollback triggered" true rolled_back;
  Alcotest.(check int64)
    "rolled-back transaction did not enqueue mail job" jobs_before_rollback
    (count_jobs pool);

  (* 9. Streaming attachment upload (<= 5 MiB, MIME sniffer, nosniff download) + spoofed MIME rejection + cross-team 403 *)
  let boundary = "----HelpdeskPilotBoundary" in
  let valid_body =
    build_multipart ~boundary ~filename:"packet-capture.png"
      ~content_type:"image/png" ~payload:valid_png_bytes
  in
  let r_upload =
    Client.request lead_a_client ~with_csrf:true
      ~headers:
        [
          ("Accept", "application/json");
          ("Content-Type", "multipart/form-data; boundary=" ^ boundary);
        ]
      ~body:valid_body Camavel_shared.Route.Method.POST
      (Printf.sprintf "/api/tickets/%s/attachments" ticket_id_str)
  in
  Client.assert_status 201 r_upload;
  let att_json = Yojson.Safe.from_string r_upload.body in
  let download_url =
    Yojson.Safe.Util.(member "download_url" att_json |> to_string)
  in
  let r_dl = Client.get lead_a_client download_url in
  Client.assert_status 200 r_dl;
  Client.assert_header "X-Content-Type-Options" "nosniff" r_dl;
  Alcotest.(check string)
    "downloaded attachment bytes match" valid_png_bytes r_dl.body;

  (* Cross-team attachment download returns 403 *)
  let r_dl_403 = Client.get lead_b_client download_url in
  Client.assert_status 403 r_dl_403;

  (* Spoofed executable disguised as PNG is rejected by MIME sniffer *)
  let spoof_body =
    build_multipart ~boundary ~filename:"fake.png" ~content_type:"image/png"
      ~payload:"\x7fELF\x02\x01\x01\x00\x00\x00\x00\x00\x00\x00\x00\x00"
  in
  let r_spoof =
    Client.request lead_a_client ~with_csrf:true
      ~headers:
        [
          ("Accept", "application/json");
          ("Content-Type", "multipart/form-data; boundary=" ^ boundary);
        ]
      ~body:spoof_body Camavel_shared.Route.Method.POST
      (Printf.sprintf "/api/tickets/%s/attachments" ticket_id_str)
  in
  Client.assert_status 422 r_spoof;

  (* 10. Query_counter N+1 bound: seed 15 tickets across agents, GET /tickets executes <= 4 SQL queries *)
  ignore
    (Camavel_db.Tx.transaction pool (fun tx ->
         for i = 1 to 15 do
           let tid =
             Helpdesk_app.Models.Helpdesk.new_ticket_id ~clock:env.clock ()
           in
           let assignee_id =
             if i mod 2 = 0 then Some agent_a1.id else Some agent_a2.id
           in
           ignore
             (Helpdesk_app.Models.Helpdesk.create_ticket_tx tx ~id:tid
                ~team_id:team_a_id ~reporter_id:lead_a.id ?assignee_id
                {
                  subject = Printf.sprintf "Batch ticket #%02d" i;
                  description = "Verifying bounded query count on index.";
                  priority = Tickets_contract.Normal;
                  sla_due_at = "2026-12-31T23:59:59Z";
                })
         done;
         Ok ()));

  let r_index, summary =
    Camavel_test.Query_counter.with_counter (fun () ->
        Camavel_test.Query_counter.with_max_queries ~label:"helpdesk_index"
          ~max:4 (fun () -> Client.get_inertia lead_a_client "/tickets"))
  in
  Client.assert_status 200 r_index;
  let idx_page = Client.assert_inertia_component "Tickets/Index" r_index in
  let listed = Yojson.Safe.Util.(member "tickets" idx_page.props |> to_list) in
  Alcotest.(check bool)
    "at least 16 tickets returned" true
    (List.length listed >= 16);
  Alcotest.(check bool)
    (Printf.sprintf "GET /tickets executed %d queries (<= 4)"
       summary.total_count)
    true (summary.total_count <= 4);
  Printf.printf "HELPDESK_MAX_INDEX_QUERIES=%d\n%!" summary.total_count

let test_ticket_policy_unit () =
  let team_a =
    Result.get_ok
      (Tickets_contract.Support_team_id.of_string
         "01939b54-7c20-7000-8000-000000000020")
  in
  let team_b =
    Result.get_ok
      (Tickets_contract.Support_team_id.of_string
         "01939b54-7c20-7000-8000-000000000021")
  in
  let u1 =
    Result.get_ok (Ids.User_id.of_string "01939b54-7c20-7000-8000-000000000010")
  in
  let u2 =
    Result.get_ok (Ids.User_id.of_string "01939b54-7c20-7000-8000-000000000011")
  in
  let dto : Tickets_contract.ticket_dto =
    {
      id =
        Result.get_ok
          (Tickets_contract.Ticket_id.of_string
             "01939b54-7c20-7000-8000-000000000101");
      team_id = team_a;
      team_slug = "alpha";
      subject = "Policy check";
      description = "Body";
      priority = Normal;
      status = Open;
      assignee = Some { id = u1; email = "u1@alpha.test"; role = Agent };
      resolution_summary = None;
      escalation_seq = 9007199254740993L;
      version = Ids.Int32_count.one;
      sla_due_at = "2026-12-31T23:59:59Z";
    }
  in
  Alcotest.(check bool)
    "non-member view denied" false
    (Camavel.Gate.is_allowed
       (Helpdesk_app.Policies.Ticket_policy.view None dto));
  Alcotest.(check bool)
    "cross-team view denied" false
    (Camavel.Gate.is_allowed
       (Helpdesk_app.Policies.Ticket_policy.view
          (Some { user_id = u2; team_id = team_b; role = Lead })
          dto));
  Alcotest.(check bool)
    "same-team lead triage allowed" true
    (Camavel.Gate.is_allowed
       (Helpdesk_app.Policies.Ticket_policy.triage
          (Some { user_id = u2; team_id = team_a; role = Lead })
          dto));
  Alcotest.(check bool)
    "same-team non-assignee agent triage denied" false
    (Camavel.Gate.is_allowed
       (Helpdesk_app.Policies.Ticket_policy.triage
          (Some { user_id = u2; team_id = team_a; role = Agent })
          dto))

let () =
  let mdir = migrations_dir () in
  Alcotest.run "helpdesk_pilot"
    [
      ( "policy_unit",
        [
          Alcotest.test_case "Ticket_policy pure decisions" `Quick
            test_ticket_policy_unit;
        ] );
      ( "feature",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "Helpdesk CRUD, 3-state Patch.t, policy 403, attachments, mail \
           rollback, N+1 bound"
          test_helpdesk_end_to_end );
    ]
