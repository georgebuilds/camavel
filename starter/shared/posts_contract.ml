module Contract = Camavel_shared.Contract
module Patch = Camavel_shared.Patch

module Hex_color = struct
  type t = string

  let is_hex_digit = function
    | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true
    | _ -> false

  let of_string raw =
    if String.length raw <> 7 || raw.[0] <> '#' then
      Error "Expected #RRGGBB hexadecimal color"
    else
      let ok = ref true in
      for i = 1 to 6 do
        if not (is_hex_digit raw.[i]) then ok := false
      done;
      if !ok then Ok (String.lowercase_ascii raw)
      else Error "Expected #RRGGBB hexadecimal color"

  let to_string t = t
  let equal = String.equal
end

type post_status_dto = Draft | Published of { published_at : string }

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

type attachment_visibility_dto = Private | Team

type attachment_dto = {
  id : Ids.Attachment_id.t;
  post_id : Ids.Post_id.t;
  original_filename : string;
  mime_type : string;
  byte_size : int64;
  sha256_hex : string;
  visibility : attachment_visibility_dto;
  uploaded_by : Ids.User_id.t option;
  download_url : string;
  delete_url : string;
  created_at : string;
}

type posts_index_props = {
  posts : post_dto list;
  total_count : Ids.Int32_count.t;
  create_url : string;
  html_companion_url : string;
}

type posts_create_props = { team_slug : Ids.Team_slug.t; store_url : string }

type posts_edit_props = {
  post : post_dto;
  attachments : attachment_dto list;
  update_url : string;
  upload_attachment_url : string;
}

type post_attachments_list_dto = {
  post_id : Ids.Post_id.t;
  attachments : attachment_dto list;
}

type create_post_input = {
  title : string;
  slug : string;
  subtitle : string option;
  body : string;
  publish_now : bool;
}

type update_post_input = {
  title : string Patch.t;
  slug : string Patch.t;
  subtitle : string Patch.t;
  body : string Patch.t;
  version : Ids.Int32_count.t;
}

let hex_color =
  Contract.custom ~name:"HexColor"
    ~ts_declaration:
      "export type HexColor = string & { readonly __brand: \"HexColor\" };"
    ~fixture:"hex_color.json"
    ~to_wire:(fun c -> Contract.Wire.String (Hex_color.to_string c))
    ~of_wire:(function
      | Contract.Wire.String s -> Hex_color.of_string s
      | _ -> Error "Expected string for HexColor")
    ~equal:Hex_color.equal

let post_status_dto =
  Contract.variant ~name:"PostStatusDto" ~discriminator:"kind"
    [
      Contract.case ~tag:"draft" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Draft)
        ~project:(function Draft -> Some () | Published _ -> None);
      Contract.case ~tag:"published"
        ~fields:
          (Contract.Obj.make (fun published_at -> published_at)
          |> Contract.Obj.field "published_at" Contract.rfc3339_utc (fun p -> p)
          )
        ~inject:(fun published_at -> Published { published_at })
        ~project:(function
          | Draft -> None | Published { published_at } -> Some published_at);
    ]

let post_dto =
  Contract.object_ ~name:"PostDto"
    (Contract.Obj.make
       (fun
         id
         team_slug
         slug
         title
         subtitle
         body
         status
         version
         revision_seq
         updated_at
       ->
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
    |> Contract.Obj.field "id"
         (Contract.id (module Ids.Post_id))
         (fun (p : post_dto) -> p.id)
    |> Contract.Obj.field "team_slug"
         (Contract.id (module Ids.Team_slug))
         (fun (p : post_dto) -> p.team_slug)
    |> Contract.Obj.field "slug" Contract.string (fun (p : post_dto) -> p.slug)
    |> Contract.Obj.field "title" Contract.string (fun (p : post_dto) ->
        p.title)
    |> Contract.Obj.field "subtitle" (Contract.option Contract.string)
         (fun (p : post_dto) -> p.subtitle)
    |> Contract.Obj.field "body" Contract.string (fun (p : post_dto) -> p.body)
    |> Contract.Obj.field "status" post_status_dto (fun (p : post_dto) ->
        p.status)
    |> Contract.Obj.field "version" Contract.int32_count (fun (p : post_dto) ->
        p.version)
    |> Contract.Obj.field "revision_seq" Contract.int64_bigint
         (fun (p : post_dto) -> p.revision_seq)
    |> Contract.Obj.field "updated_at" Contract.rfc3339_utc
         (fun (p : post_dto) -> p.updated_at))

let posts_index_props =
  Contract.object_ ~name:"PostsIndexProps"
    (Contract.Obj.make (fun posts total_count create_url html_companion_url ->
         { posts; total_count; create_url; html_companion_url })
    |> Contract.Obj.field "posts" (Contract.list post_dto)
         (fun (p : posts_index_props) -> p.posts)
    |> Contract.Obj.field "total_count" Contract.int32_count
         (fun (p : posts_index_props) -> p.total_count)
    |> Contract.Obj.field "create_url" Contract.string
         (fun (p : posts_index_props) -> p.create_url)
    |> Contract.Obj.field "html_companion_url" Contract.string
         (fun (p : posts_index_props) -> p.html_companion_url))

let posts_create_props =
  Contract.object_ ~name:"PostsCreateProps"
    (Contract.Obj.make (fun team_slug store_url -> { team_slug; store_url })
    |> Contract.Obj.field "team_slug"
         (Contract.id (module Ids.Team_slug))
         (fun (p : posts_create_props) -> p.team_slug)
    |> Contract.Obj.field "store_url" Contract.string
         (fun (p : posts_create_props) -> p.store_url))

let attachment_visibility_dto =
  Contract.variant ~name:"AttachmentVisibilityDto" ~discriminator:"kind"
    [
      Contract.case ~tag:"private" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Private)
        ~project:(function Private -> Some () | Team -> None);
      Contract.case ~tag:"team" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Team)
        ~project:(function Team -> Some () | Private -> None);
    ]

let attachment_dto =
  Contract.object_ ~name:"AttachmentDto"
    (Contract.Obj.make
       (fun
         id
         post_id
         original_filename
         mime_type
         byte_size
         sha256_hex
         visibility
         uploaded_by
         download_url
         delete_url
         created_at
       ->
         {
           id;
           post_id;
           original_filename;
           mime_type;
           byte_size;
           sha256_hex;
           visibility;
           uploaded_by;
           download_url;
           delete_url;
           created_at;
         })
    |> Contract.Obj.field "id"
         (Contract.id (module Ids.Attachment_id))
         (fun (a : attachment_dto) -> a.id)
    |> Contract.Obj.field "post_id"
         (Contract.id (module Ids.Post_id))
         (fun (a : attachment_dto) -> a.post_id)
    |> Contract.Obj.field "original_filename" Contract.string
         (fun (a : attachment_dto) -> a.original_filename)
    |> Contract.Obj.field "mime_type" Contract.string
         (fun (a : attachment_dto) -> a.mime_type)
    |> Contract.Obj.field "byte_size" Contract.int64_bigint
         (fun (a : attachment_dto) -> a.byte_size)
    |> Contract.Obj.field "sha256_hex" Contract.string
         (fun (a : attachment_dto) -> a.sha256_hex)
    |> Contract.Obj.field "visibility" attachment_visibility_dto
         (fun (a : attachment_dto) -> a.visibility)
    |> Contract.Obj.field "uploaded_by"
         (Contract.option (Contract.id (module Ids.User_id)))
         (fun (a : attachment_dto) -> a.uploaded_by)
    |> Contract.Obj.field "download_url" Contract.string
         (fun (a : attachment_dto) -> a.download_url)
    |> Contract.Obj.field "delete_url" Contract.string
         (fun (a : attachment_dto) -> a.delete_url)
    |> Contract.Obj.field "created_at" Contract.rfc3339_utc
         (fun (a : attachment_dto) -> a.created_at))

let post_attachments_list_dto =
  Contract.object_ ~name:"PostAttachmentsListDto"
    (Contract.Obj.make (fun post_id attachments -> { post_id; attachments })
    |> Contract.Obj.field "post_id"
         (Contract.id (module Ids.Post_id))
         (fun (p : post_attachments_list_dto) -> p.post_id)
    |> Contract.Obj.field "attachments" (Contract.list attachment_dto)
         (fun (p : post_attachments_list_dto) -> p.attachments))

let posts_edit_props =
  Contract.object_ ~name:"PostsEditProps"
    (Contract.Obj.make (fun post attachments update_url upload_attachment_url ->
         { post; attachments; update_url; upload_attachment_url })
    |> Contract.Obj.field "post" post_dto (fun (p : posts_edit_props) -> p.post)
    |> Contract.Obj.field "attachments" (Contract.list attachment_dto)
         (fun (p : posts_edit_props) -> p.attachments)
    |> Contract.Obj.field "update_url" Contract.string
         (fun (p : posts_edit_props) -> p.update_url)
    |> Contract.Obj.field "upload_attachment_url" Contract.string
         (fun (p : posts_edit_props) -> p.upload_attachment_url))

let create_post_input =
  Contract.object_ ~name:"CreatePostInput"
    (Contract.Obj.make (fun title slug subtitle body publish_now ->
         { title; slug; subtitle; body; publish_now })
    |> Contract.Obj.field "title" Contract.string
         (fun (i : create_post_input) -> i.title)
    |> Contract.Obj.field "slug" Contract.string (fun (i : create_post_input) ->
        i.slug)
    |> Contract.Obj.field "subtitle" (Contract.option Contract.string)
         (fun (i : create_post_input) -> i.subtitle)
    |> Contract.Obj.field "body" Contract.string (fun (i : create_post_input) ->
        i.body)
    |> Contract.Obj.field "publish_now" Contract.bool
         (fun (i : create_post_input) -> i.publish_now))

let update_post_input =
  Contract.object_ ~name:"UpdatePostInput"
    (Contract.Obj.make (fun title slug subtitle body version ->
         { title; slug; subtitle; body; version })
    |> Contract.Obj.patch_field "title" Contract.string
         (fun (i : update_post_input) -> i.title)
    |> Contract.Obj.patch_field "slug" Contract.string
         (fun (i : update_post_input) -> i.slug)
    |> Contract.Obj.patch_field "subtitle" Contract.string
         (fun (i : update_post_input) -> i.subtitle)
    |> Contract.Obj.patch_field "body" Contract.string
         (fun (i : update_post_input) -> i.body)
    |> Contract.Obj.field "version" Contract.int32_count
         (fun (i : update_post_input) -> i.version))

let all =
  [
    Contract.Any post_status_dto;
    Contract.Any post_dto;
    Contract.Any attachment_visibility_dto;
    Contract.Any attachment_dto;
    Contract.Any post_attachments_list_dto;
    Contract.Any posts_index_props;
    Contract.Any posts_create_props;
    Contract.Any posts_edit_props;
    Contract.Any create_post_input;
    Contract.Any update_post_input;
    Contract.Any hex_color;
  ]
