module Http = Framework.Http
module Inertia = Framework.Inertia
module Session = Framework.Session
module Db = Framework.Db

type context = {
  env : Env.t;
  session : Session.t;
}

let controller_banner = "posts.controller.v1"
let spike_gen = "1"

let with_dev_headers resp =
  resp
  |> Http.Response.with_header "X-Spike-Gen" spike_gen
  |> Http.Response.with_header "X-Controller-Banner" controller_banner

let maybe_simulate_work (ctx : context) (req : Http.Request.t) =
  match List.assoc_opt "work_ms" (Http.Request.query req) with
  | Some (raw :: _) -> (
      match int_of_string_opt (String.trim raw) with
      | Some ms when ms > 0 ->
          let clamped = min 250 ms in
          Eio.Time.sleep ctx.env.clock (float_of_int clamped /. 1000.0)
      | _ -> ())
  | _ -> ()

let edit_url post_id =
  Shared.Route.url Shared.Web_paths.posts_edit post_id

let show_summary post_id =
  let raw_id = Shared.Ids.Post_id.to_string post_id in
  Printf.sprintf "[%s] post=%s edit=%s" controller_banner raw_id (edit_url post_id)

let posts_index_page : Shared.Posts_contract.posts_index_props Inertia.Page.spec =
  { component = "Posts/Index"; props = Shared.Posts_contract.posts_index_props }

let posts_edit_page : Shared.Posts_contract.posts_edit_props Inertia.Page.spec =
  { component = "Posts/Edit"; props = Shared.Posts_contract.posts_edit_props }

let auth_shared (principal : Session.Principal.t) =
  let user_json =
    `Assoc
      [
        ("id", `String (Shared.Ids.User_id.to_string principal.user_id));
        ("email", `String principal.email);
      ]
  in
  [ ("auth", `Assoc [ ("user", user_json) ]) ]

let index (ctx : context) (principal : Session.Principal.t) () (req : Http.Request.t) =
  maybe_simulate_work ctx req;
  let posts = Models.Publishing.list_posts ctx.env.db |> List.map Domain.Posts.to_dto in
  let total_count =
    match Shared.Ids.Int32_count.of_int32 (Int32.of_int (List.length posts)) with
    | Ok c -> c
    | Error _ -> Shared.Ids.Int32_count.zero
  in
  let props : Shared.Posts_contract.posts_index_props = { posts; total_count } in
  Inertia.render ~config:ctx.env.inertia ~session:ctx.session ~req ~title:"Posts"
    ~shared:(auth_shared principal) posts_index_page props
  |> with_dev_headers

let edit (ctx : context) (principal : Session.Principal.t) (post_id : Shared.Ids.Post_id.t)
    (req : Http.Request.t) =
  maybe_simulate_work ctx req;
  match Models.Publishing.find_post ctx.env.db post_id with
  | None -> Http.Response.text Http.Status.not_found "Post not found" |> with_dev_headers
  | Some post ->
      if not (Policies.Post_policy.can_edit principal post) then
        Http.Response.text Http.Status.forbidden "Forbidden" |> with_dev_headers
      else
        let dto = Domain.Posts.to_dto post in
        let is_ssr_view =
          match List.assoc_opt "view" (Http.Request.query req) with
          | Some ("ssr" :: _) -> true
          | _ -> false
        in
        if is_ssr_view then
          let vm : Views.Posts_comb.vm =
            {
              post = dto;
              principal;
              csrf_token = Session.csrf_secret ctx.session;
              title_value = dto.title;
              body_value = dto.body;
              subtitle_input = Views.Posts_comb.Keep dto.subtitle;
              errors = Domain.Validation.Field_errors.empty;
              flash_message = None;
            }
          in
          Http.Response.html Http.Status.ok (Views.Posts_comb.render_page vm)
          |> with_dev_headers
        else
          let props : Shared.Posts_contract.posts_edit_props =
            {
              post = dto;
              update_url = Shared.Route.url Shared.Web_paths.posts_update post_id;
            }
          in
          Inertia.render ~config:ctx.env.inertia ~session:ctx.session ~req
            ~title:("Edit: " ^ dto.title) ~shared:(auth_shared principal)
            posts_edit_page props
          |> with_dev_headers

let update (ctx : context) (principal : Session.Principal.t) (post_id : Shared.Ids.Post_id.t)
    (req : Http.Request.t) =
  let fallback = Shared.Route.url Shared.Web_paths.posts_edit post_id in
  match Http.Request.read_body ~max_bytes:65_536 req with
  | Error (`Payload_too_large _) -> Http.Response.empty Http.Status.payload_too_large
  | Ok raw_body -> (
      let json_res =
        try Ok (Yojson.Safe.from_string raw_body)
        with Yojson.Json_error msg -> Error msg
      in
      match json_res with
      | Error msg ->
          let errs = Domain.Validation.Field_errors.(add "_body" msg empty) in
          Inertia.redirect_with_errors ~session:ctx.session ~req ~fallback errs
      | Ok json -> (
          match Requests.Update_post.decode_and_validate json with
          | Error errs ->
              Inertia.redirect_with_errors ~session:ctx.session ~req ~fallback errs
          | Ok validated_patch -> (
              let tx_res =
                Db.transaction ctx.env.db (fun tx ->
                  match Models.Publishing.find_post_tx tx post_id with
                  | None -> Error `Not_found
                  | Some current ->
                      if not (Policies.Post_policy.can_edit principal current) then
                        Error `Forbidden
                      else
                        match Domain.Posts.apply_patch current validated_patch with
                        | Error `Cannot_clear_required -> Error `Cannot_clear_required
                        | Error `Version_conflict -> Error `Version_conflict
                        | Ok updated_domain -> (
                            match
                              Models.Publishing.update_post_tx tx ~post_id
                                ~expected_version:validated_patch.expected_version
                                ~title:(Domain.Posts.Post_title.to_string updated_domain.title)
                                ~subtitle:
                                  (Option.map Domain.Posts.Post_subtitle.to_string
                                     updated_domain.subtitle)
                                ~body:(Domain.Posts.Post_body.to_string updated_domain.body)
                            with
                            | Error e -> Error (e :> [ `Not_found | `Forbidden | `Cannot_clear_required | `Version_conflict | `Duplicate_slug ])
                            | Ok persisted ->
                                let _job_id =
                                  Framework.Jobs.enqueue tx Jobs.Notify_post_published.spec
                                    {
                                      Jobs.Notify_post_published.post_id = persisted.id;
                                      author_id = principal.user_id;
                                      version = Shared.Ids.Int32_count.to_int32 persisted.version;
                                    }
                                in
                                Ok persisted))
              in
              match tx_res with
              | Ok _persisted ->
                  Session.put_flash ctx.session ~key:"success" (`String "Post updated.");
                  Inertia.redirect ~req ~location:fallback
              | Error `Not_found -> Http.Response.text Http.Status.not_found "Post not found"
              | Error `Forbidden -> Http.Response.text Http.Status.forbidden "Forbidden"
              | Error `Cannot_clear_required ->
                  let errs =
                    Domain.Validation.Field_errors.(
                      add "title" "Required field cannot be cleared." empty)
                  in
                  Inertia.redirect_with_errors ~session:ctx.session ~req ~fallback errs
              | Error `Version_conflict ->
                  let errs =
                    Domain.Validation.Field_errors.(
                      add "version" "Post was modified concurrently. Please reload." empty)
                  in
                  Inertia.redirect_with_errors ~session:ctx.session ~req ~fallback errs
              | Error `Duplicate_slug ->
                  let errs =
                    Domain.Validation.Field_errors.(
                      add "slug" "A post with that slug already exists in this team." empty)
                  in
                  Inertia.redirect_with_errors ~session:ctx.session ~req ~fallback errs)))

let show_api (ctx : context) (principal : Session.Principal.t) (post_id : Shared.Ids.Post_id.t)
    (req : Http.Request.t) =
  maybe_simulate_work ctx req;
  match Models.Publishing.find_post ctx.env.db post_id with
  | None ->
      Http.Response.json Http.Status.not_found (`Assoc [ ("error", `String "not_found") ])
      |> with_dev_headers
  | Some post ->
      if not (Policies.Post_policy.can_edit principal post) then
        Http.Response.json Http.Status.forbidden (`Assoc [ ("error", `String "forbidden") ])
        |> with_dev_headers
      else
        let dto = Domain.Posts.to_dto post in
        let json = Framework.Contract_yojson.encode Shared.Posts_contract.post_dto dto in
        Http.Response.json Http.Status.ok json |> with_dev_headers

let login_show (_ctx : context) () (_req : Http.Request.t) =
  Http.Response.html Http.Status.ok
    "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\"><title>Sign in</title></head><body><h1>Sign in</h1><p>Please sign in to manage posts.</p></body></html>"

let upload_bench (_ctx : context) () (req : Http.Request.t) =
  let max_bytes = 20 * 1024 * 1024 in
  match Http.Request.header req "Content-Type" with
  | None -> Http.Response.text Http.Status.bad_request "Missing Content-Type"
  | Some ct_raw -> (
      match Multipart_form.Content_type.of_string (ct_raw ^ "\r\n") with
      | Error (`Msg msg) -> Http.Response.text Http.Status.bad_request msg
      | Ok ct ->
          let src = Http.Request.body_stream ~max_bytes req in
          let req_sw = Http.Request.sw req in
          let sha_ctx = ref (Digestif.SHA256.init ()) in
          let total_bytes = ref 0 in
          let th, parts =
            Multipart_form_eio.stream ~sw:req_sw ~identify:(fun _ -> 0) src ct
          in
          let rec drain_parts () =
            match Eio.Stream.take parts with
            | None -> ()
            | Some (_id, _hdr, content_stream) ->
                let rec drain_part () =
                  match Eio.Stream.take content_stream with
                  | None -> ()
                  | Some chunk ->
                      sha_ctx := Digestif.SHA256.feed_string !sha_ctx chunk;
                      total_bytes := !total_bytes + String.length chunk;
                      drain_part ()
                in
                drain_part ();
                drain_parts ()
          in
          Eio.Fiber.both drain_parts (fun () ->
            match Eio.Promise.await_exn th with
            | Ok _ -> ()
            | Error (`Msg msg) -> failwith msg);
          let digest = Digestif.SHA256.(get !sha_ctx |> to_hex) in
          Http.Response.json Http.Status.ok
            (`Assoc [ ("sha256", `String digest); ("bytes", `Int !total_bytes) ]))

let healthz (ctx : context) () (req : Http.Request.t) =
  maybe_simulate_work ctx req;
  Http.Response.text Http.Status.ok "ok" |> with_dev_headers
