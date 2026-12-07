open Camavel_shared

module Channel_id = Ids.Make (struct
  let brand = "ChannelId"
end)

module Release_id = Ids.Make (struct
  let brand = "ReleaseId"
end)

type release_state = Draft | Published
type channel_role = Editor | Maintainer

let release_state_to_string = function
  | Draft -> "draft"
  | Published -> "published"

let release_state_of_string raw =
  match String.lowercase_ascii (String.trim raw) with
  | "draft" -> Ok Draft
  | "published" -> Ok Published
  | other ->
      Error
        (Printf.sprintf "Release state %S must be draft or published." other)

let channel_role_to_string = function
  | Editor -> "editor"
  | Maintainer -> "maintainer"

let channel_role_of_string raw =
  match String.lowercase_ascii (String.trim raw) with
  | "editor" -> Ok Editor
  | "maintainer" -> Ok Maintainer
  | other ->
      Error
        (Printf.sprintf "Channel role %S must be editor or maintainer." other)

type release_dto = {
  id : Release_id.t;
  channel_id : Channel_id.t;
  channel_slug : string;
  semver_tag : string;
  title : string;
  breaking_notes : string option;
  highlights_md : string;
  state : release_state;
  view_count : int64;
  version : Ids.Int32_count.t;
  published_at : string option;
}

type create_release_input = {
  channel_slug : string;
  semver_tag : string;
  title : string;
  highlights_md : string;
  breaking_notes : string option;
}

type update_release_input = {
  title : string Patch.t;
  highlights_md : string Patch.t;
  breaking_notes : string Patch.t;
  state : release_state Patch.t;
  version : Ids.Int32_count.t;
}

type releases_index_props = {
  channel_name : string;
  releases : release_dto list;
  create_url : string;
}

type releases_create_props = {
  channel_slug : string;
  channel_name : string;
  store_url : string;
  index_url : string;
}

type releases_edit_props = {
  release : release_dto;
  update_url : string;
  conflict_latest : release_dto option;
}

let release_state =
  Contract.variant ~name:"ReleaseState" ~discriminator:"kind"
    [
      Contract.case ~tag:"draft" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Draft)
        ~project:(function Draft -> Some () | Published -> None);
      Contract.case ~tag:"published" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Published)
        ~project:(function Published -> Some () | Draft -> None);
    ]

let release_dto =
  Contract.object_ ~name:"ReleaseDto"
    (Contract.Obj.make
       (fun
         id
         channel_id
         channel_slug
         semver_tag
         title
         breaking_notes
         highlights_md
         state
         view_count
         version
         published_at
       ->
         {
           id;
           channel_id;
           channel_slug;
           semver_tag;
           title;
           breaking_notes;
           highlights_md;
           state;
           view_count;
           version;
           published_at;
         })
    |> Contract.Obj.field "id"
         (Contract.id (module Release_id))
         (fun (r : release_dto) -> r.id)
    |> Contract.Obj.field "channel_id"
         (Contract.id (module Channel_id))
         (fun (r : release_dto) -> r.channel_id)
    |> Contract.Obj.field "channel_slug" Contract.string
         (fun (r : release_dto) -> r.channel_slug)
    |> Contract.Obj.field "semver_tag" Contract.string (fun (r : release_dto) ->
        r.semver_tag)
    |> Contract.Obj.field "title" Contract.string (fun (r : release_dto) ->
        r.title)
    |> Contract.Obj.field "breaking_notes" (Contract.option Contract.string)
         (fun (r : release_dto) -> r.breaking_notes)
    |> Contract.Obj.field "highlights_md" Contract.string
         (fun (r : release_dto) -> r.highlights_md)
    |> Contract.Obj.field "state" release_state (fun (r : release_dto) ->
        r.state)
    |> Contract.Obj.field "view_count" Contract.int64_bigint
         (fun (r : release_dto) -> r.view_count)
    |> Contract.Obj.field "version" Contract.int32_count
         (fun (r : release_dto) -> r.version)
    |> Contract.Obj.field "published_at" (Contract.option Contract.rfc3339_utc)
         (fun (r : release_dto) -> r.published_at))

let create_release_input =
  Contract.object_ ~name:"CreateReleaseInput"
    (Contract.Obj.make
       (fun channel_slug semver_tag title highlights_md breaking_notes ->
         { channel_slug; semver_tag; title; highlights_md; breaking_notes })
    |> Contract.Obj.field "channel_slug" Contract.string
         (fun (i : create_release_input) -> i.channel_slug)
    |> Contract.Obj.field "semver_tag" Contract.string
         (fun (i : create_release_input) -> i.semver_tag)
    |> Contract.Obj.field "title" Contract.string
         (fun (i : create_release_input) -> i.title)
    |> Contract.Obj.field "highlights_md" Contract.string
         (fun (i : create_release_input) -> i.highlights_md)
    |> Contract.Obj.field "breaking_notes" (Contract.option Contract.string)
         (fun (i : create_release_input) -> i.breaking_notes))

let update_release_input =
  Contract.object_ ~name:"UpdateReleaseInput"
    (Contract.Obj.make (fun title highlights_md breaking_notes state version ->
         { title; highlights_md; breaking_notes; state; version })
    |> Contract.Obj.patch_field "title" Contract.string
         (fun (i : update_release_input) -> i.title)
    |> Contract.Obj.patch_field "highlights_md" Contract.string
         (fun (i : update_release_input) -> i.highlights_md)
    |> Contract.Obj.patch_field "breaking_notes" Contract.string
         (fun (i : update_release_input) -> i.breaking_notes)
    |> Contract.Obj.patch_field "state" release_state
         (fun (i : update_release_input) -> i.state)
    |> Contract.Obj.field "version" Contract.int32_count
         (fun (i : update_release_input) -> i.version))

let releases_index_props =
  Contract.object_ ~name:"ReleasesIndexProps"
    (Contract.Obj.make (fun channel_name releases create_url ->
         { channel_name; releases; create_url })
    |> Contract.Obj.field "channel_name" Contract.string
         (fun (p : releases_index_props) -> p.channel_name)
    |> Contract.Obj.field "releases" (Contract.list release_dto)
         (fun (p : releases_index_props) -> p.releases)
    |> Contract.Obj.field "create_url" Contract.string
         (fun (p : releases_index_props) -> p.create_url))

let releases_create_props =
  Contract.object_ ~name:"ReleasesCreateProps"
    (Contract.Obj.make (fun channel_slug channel_name store_url index_url ->
         { channel_slug; channel_name; store_url; index_url })
    |> Contract.Obj.field "channel_slug" Contract.string
         (fun (p : releases_create_props) -> p.channel_slug)
    |> Contract.Obj.field "channel_name" Contract.string
         (fun (p : releases_create_props) -> p.channel_name)
    |> Contract.Obj.field "store_url" Contract.string
         (fun (p : releases_create_props) -> p.store_url)
    |> Contract.Obj.field "index_url" Contract.string
         (fun (p : releases_create_props) -> p.index_url))

let releases_edit_props =
  Contract.object_ ~name:"ReleasesEditProps"
    (Contract.Obj.make (fun release update_url conflict_latest ->
         { release; update_url; conflict_latest })
    |> Contract.Obj.field "release" release_dto
         (fun (p : releases_edit_props) -> p.release)
    |> Contract.Obj.field "update_url" Contract.string
         (fun (p : releases_edit_props) -> p.update_url)
    |> Contract.Obj.field "conflict_latest" (Contract.option release_dto)
         (fun (p : releases_edit_props) -> p.conflict_latest))

let all =
  [
    Contract.Any release_state;
    Contract.Any release_dto;
    Contract.Any create_release_input;
    Contract.Any update_release_input;
    Contract.Any releases_index_props;
    Contract.Any releases_create_props;
    Contract.Any releases_edit_props;
  ]
