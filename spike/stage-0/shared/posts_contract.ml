type post_status_dto =
  | Draft
  | Published of { published_at : string }

type post_dto = {
  id : Ids.Post_id.t;
  team_slug : Ids.Team_slug.t;
  slug : string;
  title : string;
  subtitle : string option;
  body : string;
  status : post_status_dto;
  version : Ids.Int32_count.t;
  revision_seq : int64;
  updated_at : string;
}

module Post_dto = struct
  type t = post_dto
end

type posts_index_props = {
  posts : post_dto list;
  total_count : Ids.Int32_count.t;
}

type posts_edit_props = {
  post : post_dto;
  update_url : string;
}

type update_post_input = {
  title : string Patch.t;
  subtitle : string Patch.t;
  body : string Patch.t;
  version : Ids.Int32_count.t;
}

let post_status_dto =
  Contract.variant ~name:"PostStatusDto" ~discriminator:"kind"
    [
      Contract.case ~tag:"draft" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Draft)
        ~project:(function Draft -> Some () | Published _ -> None);
      Contract.case ~tag:"published"
        ~fields:
          (Contract.Obj.make (fun published_at -> published_at)
          |> Contract.Obj.field "published_at" Contract.rfc3339_utc (fun p -> p))
        ~inject:(fun published_at -> Published { published_at })
        ~project:(function Draft -> None | Published { published_at } -> Some published_at);
    ]

let post_dto =
  Contract.object_ ~name:"PostDto"
    (Contract.Obj.make
       (fun id team_slug slug title subtitle body status version revision_seq updated_at ->
         {
           id;
           team_slug;
           slug;
           title;
           subtitle;
           body;
           status;
           version;
           revision_seq;
           updated_at;
         })
    |> Contract.Obj.field "id" (Contract.id (module Ids.Post_id)) (fun (p : post_dto) -> p.id)
    |> Contract.Obj.field "team_slug" (Contract.id (module Ids.Team_slug)) (fun (p : post_dto) -> p.team_slug)
    |> Contract.Obj.field "slug" Contract.string (fun (p : post_dto) -> p.slug)
    |> Contract.Obj.field "title" Contract.string (fun (p : post_dto) -> p.title)
    |> Contract.Obj.field "subtitle" (Contract.option Contract.string) (fun (p : post_dto) -> p.subtitle)
    |> Contract.Obj.field "body" Contract.string (fun (p : post_dto) -> p.body)
    |> Contract.Obj.field "status" post_status_dto (fun (p : post_dto) -> p.status)
    |> Contract.Obj.field "version" Contract.int32_count (fun (p : post_dto) -> p.version)
    |> Contract.Obj.field "revision_seq" Contract.int64_bigint (fun (p : post_dto) -> p.revision_seq)
    |> Contract.Obj.field "updated_at" Contract.rfc3339_utc (fun (p : post_dto) -> p.updated_at))

let posts_index_props =
  Contract.object_ ~name:"PostsIndexProps"
    (Contract.Obj.make (fun posts total_count -> { posts; total_count })
    |> Contract.Obj.field "posts" (Contract.list post_dto) (fun (p : posts_index_props) -> p.posts)
    |> Contract.Obj.field "total_count" Contract.int32_count (fun (p : posts_index_props) -> p.total_count))

let posts_edit_props =
  Contract.object_ ~name:"PostsEditProps"
    (Contract.Obj.make (fun post update_url -> { post; update_url })
    |> Contract.Obj.field "post" post_dto (fun (p : posts_edit_props) -> p.post)
    |> Contract.Obj.field "update_url" Contract.string (fun (p : posts_edit_props) -> p.update_url))

let update_post_input =
  Contract.object_ ~name:"UpdatePostInput"
    (Contract.Obj.make (fun title subtitle body version ->
         { title; subtitle; body; version })
    |> Contract.Obj.patch_field "title" Contract.string (fun (i : update_post_input) -> i.title)
    |> Contract.Obj.patch_field "subtitle" Contract.string (fun (i : update_post_input) -> i.subtitle)
    |> Contract.Obj.patch_field "body" Contract.string (fun (i : update_post_input) -> i.body)
    |> Contract.Obj.field "version" Contract.int32_count (fun (i : update_post_input) -> i.version))
