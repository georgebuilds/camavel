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
            let team_slug =
              must_ok "team_slug"
                (Starter_shared.Ids.Team_slug.of_string team_s)
            in
            let author_id =
              must_ok "author_id"
                (Starter_shared.Ids.User_id.of_string author_s)
            in
            match
              Models.Publishing.find_by_team_and_slug_tx tx ~team_slug ~slug
            with
            | Some _ -> incr posts_ensured
            | None -> (
                match
                  Models.Publishing.create_post_tx tx ~id ~team_slug ~author_id
                    ~slug ~title ~subtitle ~body ~status
                with
                | Ok _ | Error `Duplicate_slug -> incr posts_ensured))
          seed_posts;
        Ok { users_ensured = !users_ensured; posts_ensured = !posts_ensured })
  with exn -> Error (Printexc.to_string exn)
