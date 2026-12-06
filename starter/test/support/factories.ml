let user_seq = Atomic.make 0
let post_seq = Atomic.make 0

let reset_sequences () =
  Atomic.set user_seq 0;
  Atomic.set post_seq 0

let must_ok label = function
  | Ok v -> v
  | Error msg -> failwith (Printf.sprintf "Factories.%s: %s" label msg)

let make_uuid ~prefix n = Printf.sprintf "%08x-0000-4000-8000-%012x" prefix n

module User_factory = struct
  let create ?id ?email
      ?(password_hash =
        "$argon2id$v=19$m=1024,t=1,p=1$Y2FtYXZlbHNhbHQxMjM0NTY$factory_hash")
      ?(verified = true) pool =
    let n = Atomic.fetch_and_add user_seq 1 + 1 in
    let id =
      match id with
      | Some x -> x
      | None ->
          must_ok "user_id"
            (Starter_shared.Ids.User_id.of_string
               (make_uuid ~prefix:0x11000000 n))
    in
    let email =
      match email with
      | Some e -> e
      | None -> Printf.sprintf "user-%d@camavel.test" n
    in
    let email_verified_at =
      if verified then Some "2026-01-01T00:00:00Z" else None
    in
    match
      Camavel_db.Tx.transaction pool (fun tx ->
          Starter_app.Models.Accounts.create_user tx ~id ~email ~password_hash
            ~email_verified_at)
    with
    | Ok user -> user
    | Error `Email_taken ->
        failwith
          (Printf.sprintf "Factories.User_factory.create: email %S taken" email)
end

module Post_factory = struct
  let create ?id ?team_slug ?author_id ?slug ?title ?(subtitle = None)
      ?(body = "Factory generated body content.") ?(status = `Draft) pool =
    let n = Atomic.fetch_and_add post_seq 1 + 1 in
    let id =
      match id with
      | Some x -> x
      | None ->
          must_ok "post_id"
            (Starter_shared.Ids.Post_id.of_string
               (make_uuid ~prefix:0x22000000 n))
    in
    let team_slug =
      match team_slug with
      | Some t -> t
      | None ->
          must_ok "team_slug" (Starter_shared.Ids.Team_slug.of_string "acme")
    in
    let author_id =
      match author_id with Some a -> a | None -> (User_factory.create pool).id
    in
    let slug =
      match slug with Some s -> s | None -> Printf.sprintf "post-%d" n
    in
    let title =
      match title with Some t -> t | None -> Printf.sprintf "Post #%d" n
    in
    let team_slug_domain =
      must_ok "domain_team_slug"
        (Starter_app.Domain.Team_slug.of_shared_id team_slug)
    in
    let now_iso, publish_now =
      match status with
      | `Draft -> ("2026-01-10T00:00:00Z", false)
      | `Published ts -> (ts, true)
    in
    let input : Starter_app.Domain.Posts.create_input =
      {
        title =
          must_ok "title" (Starter_app.Domain.Posts.Post_title.parse title);
        slug = must_ok "slug" (Starter_app.Domain.Posts.Post_slug.parse slug);
        subtitle =
          Option.map
            (fun s ->
              must_ok "subtitle"
                (Starter_app.Domain.Posts.Post_subtitle.parse s))
            subtitle;
        body = must_ok "body" (Starter_app.Domain.Posts.Post_body.parse body);
        publish_now;
      }
    in
    match
      Camavel_db.Tx.transaction pool (fun tx ->
          Starter_app.Models.Publishing.create_post_tx tx ~now_iso ~id
            ~team_slug:team_slug_domain ~author_id input)
    with
    | Ok post -> post
    | Error _ ->
        failwith
          (Printf.sprintf "Factories.Post_factory.create: duplicate slug %S"
             slug)
end
