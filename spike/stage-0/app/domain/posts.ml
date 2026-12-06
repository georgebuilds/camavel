module Post_title = struct
  type t = string

  let of_string raw =
    let s = String.trim raw in
    let len = String.length s in
    if len = 0 then
      Error "Title is required."
    else if len > 200 then
      Error "Title must be at most 200 characters."
    else
      Ok s

  let to_string t = t
  let equal = String.equal
end

module Post_subtitle = struct
  type t = string

  let of_string raw =
    let s = String.trim raw in
    let len = String.length s in
    if len = 0 then
      Error "Subtitle cannot be empty when set; use Clear to remove it."
    else if len > 300 then
      Error "Subtitle must be at most 300 characters."
    else
      Ok s

  let to_string t = t
  let equal = String.equal
end

module Post_body = struct
  type t = string

  let of_string raw =
    let s = String.trim raw in
    if String.length s = 0 then
      Error "Body is required."
    else
      Ok s

  let to_string t = t
  let equal = String.equal
end

module Post_status = struct
  type t =
    | Draft
    | Published of string

  let of_db ~status ~published_at =
    match String.lowercase_ascii status, published_at with
    | "draft", _ -> Ok Draft
    | "published", Some ts -> Ok (Published ts)
    | "published", None -> Ok (Published "1970-01-01T00:00:00Z")
    | other, _ -> Error ("Unknown post status: " ^ other)

  let to_dto = function
    | Draft -> Shared.Posts_contract.Draft
    | Published published_at -> Shared.Posts_contract.Published { published_at }
end

type post = {
  id : Shared.Ids.Post_id.t;
  team_slug : Shared.Ids.Team_slug.t;
  author_id : Shared.Ids.User_id.t;
  slug : string;
  title : Post_title.t;
  subtitle : Post_subtitle.t option;
  body : Post_body.t;
  status : Post_status.t;
  version : Shared.Ids.Int32_count.t;
  updated_at : string;
}

type validated_patch = {
  title : Post_title.t Shared.Patch.t;
  subtitle : Post_subtitle.t Shared.Patch.t;
  body : Post_body.t Shared.Patch.t;
  expected_version : Shared.Ids.Int32_count.t;
}

let revision_seq_of_version v =
  Int64.add 9_007_199_254_740_992L (Int64.of_int32 (Shared.Ids.Int32_count.to_int32 v))

let to_dto (p : post) : Shared.Posts_contract.post_dto =
  {
    id = p.id;
    team_slug = p.team_slug;
    slug = p.slug;
    title = Post_title.to_string p.title;
    subtitle = Option.map Post_subtitle.to_string p.subtitle;
    body = Post_body.to_string p.body;
    status = Post_status.to_dto p.status;
    version = p.version;
    revision_seq = revision_seq_of_version p.version;
    updated_at = p.updated_at;
  }

let apply_patch (p : post) (patch : validated_patch) =
  if not (Shared.Ids.Int32_count.equal p.version patch.expected_version) then
    Error `Version_conflict
  else
    match
      Shared.Patch.apply_required ~current:p.title patch.title,
      Shared.Patch.apply_required ~current:p.body patch.body
    with
    | Error `Cannot_clear_required, _ | _, Error `Cannot_clear_required ->
        Error `Cannot_clear_required
    | Ok title, Ok body ->
        let subtitle = Shared.Patch.apply ~current:p.subtitle patch.subtitle in
        let next_v = Int32.succ (Shared.Ids.Int32_count.to_int32 p.version) in
        let version =
          match Shared.Ids.Int32_count.of_int32 next_v with
          | Ok v -> v
          | Error _ -> p.version
        in
        Ok { p with title; subtitle; body; version }
