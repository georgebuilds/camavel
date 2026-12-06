type seeded_summary = { users_ensured : int; posts_ensured : int }

let must_ok label = function
  | Ok v -> v
  | Error msg -> failwith (Printf.sprintf "Database_seeder.%s: %s" label msg)

let seed_users =
  [
    ( "10000000-0000-4000-8000-000000000001",
      "alice@camavel.local",
      "$argon2id$v=19$m=1024,t=1,p=1$Y2FtYXZlbHNhbHQxMjM0NTY$seeded_dev_hash_alice",
      Some "2026-01-01T00:00:00Z" );
    ( "10000000-0000-4000-8000-000000000002",
      "bob@camavel.local",
      "$argon2id$v=19$m=1024,t=1,p=1$Y2FtYXZlbHNhbHQxMjM0NTY$seeded_dev_hash_bob",
      Some "2026-01-02T00:00:00Z" );
  ]

let seed_posts =
  [
    ( "20000000-0000-4000-8000-000000000001",
      "acme",
      "10000000-0000-4000-8000-000000000001",
      "welcome-to-camavel",
      "Welcome to Camavel",
      Some "Direct-style OCaml web apps",
      "Hello from the Camavel starter application.",
      `Published "2026-01-03T12:00:00Z" );
    ( "20000000-0000-4000-8000-000000000002",
      "acme",
      "10000000-0000-4000-8000-000000000002",
      "typed-transactions-guide",
      "Typed Transactions Guide",
      Some "Cancellation-safe SQL on PostgreSQL and SQLite",
      "Every write executes inside a scoped transaction.",
      `Draft );
  ]

let run pool =
  try
    Camavel_db.Tx.transaction pool (fun tx ->
        let users_ensured = ref 0 in
        List.iter
          (fun (id_s, email, password_hash, email_verified_at) ->
            let id =
              must_ok "user_id" (Starter_shared.Ids.User_id.of_string id_s)
            in
            match Models.Accounts.find_by_email_tx tx email with
            | Some _ -> incr users_ensured
            | None -> (
                match
                  Models.Accounts.create_user tx ~id ~email ~password_hash
                    ~email_verified_at
                with
                | Ok _ | Error `Email_taken -> incr users_ensured))
          seed_users;
        let posts_ensured = ref 0 in
        List.iter
          (fun (id_s, team_s, author_s, slug, title, subtitle, body, status) ->
            let id =
              must_ok "post_id" (Starter_shared.Ids.Post_id.of_string id_s)
            in
            let team_slug_shared =
              must_ok "team_slug"
                (Starter_shared.Ids.Team_slug.of_string team_s)
            in
            let team_slug =
              must_ok "domain_team_slug" (Domain.Team_slug.parse team_s)
            in
            let author_id =
              must_ok "author_id"
                (Starter_shared.Ids.User_id.of_string author_s)
            in
            match
              Models.Publishing.find_by_team_and_slug_tx tx
                ~team_slug:team_slug_shared ~slug
            with
            | Some _ -> incr posts_ensured
            | None -> (
                let now_iso, publish_now =
                  match status with
                  | `Draft -> ("2026-01-03T12:00:00Z", false)
                  | `Published ts -> (ts, true)
                in
                let input : Domain.Posts.create_input =
                  {
                    title =
                      must_ok "title" (Domain.Posts.Post_title.parse title);
                    slug = must_ok "slug" (Domain.Posts.Post_slug.parse slug);
                    subtitle =
                      Option.map
                        (fun s ->
                          must_ok "subtitle"
                            (Domain.Posts.Post_subtitle.parse s))
                        subtitle;
                    body = must_ok "body" (Domain.Posts.Post_body.parse body);
                    publish_now;
                  }
                in
                match
                  Models.Publishing.create_post_tx tx ~now_iso ~id ~team_slug
                    ~author_id input
                with
                | Ok _ | Error _ -> incr posts_ensured))
          seed_posts;
        Ok { users_ensured = !users_ensured; posts_ensured = !posts_ensured })
  with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | exn -> Error (Printexc.to_string exn)
