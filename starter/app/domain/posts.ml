(* MIT License. Abstract domain smart constructors, Patch application, and DTO mapping for starter Posts. *)

module V = Camavel.Validation
module Patch = Camavel_shared.Patch

let first_err ~field ~default errs =
  match V.Field_errors.first field errs with Some msg -> msg | None -> default

module Post_title = struct
  type t = string

  let max_chars = 200

  let parse raw =
    match
      V.and_then
        (V.trimmed_non_empty ~field:"title" ~message:"Title is required."
           (Some raw))
        (V.max_chars ~field:"title" ~max:max_chars
           ~message:"Title must be at most 200 characters.")
    with
    | Ok v -> Ok v
    | Error errs ->
        Error (first_err ~field:"title" ~default:"Invalid title." errs)

  let of_string = parse

  let validate ?(field = "title") raw_opt =
    V.and_then
      (V.trimmed_non_empty ~field ~message:"Title is required." raw_opt)
      (fun s -> V.of_result ~field (parse s))

  let to_string t = t
  let equal = String.equal
  let pp fmt t = Format.pp_print_string fmt t
end

module Post_subtitle = struct
  type t = string

  let max_chars = 180

  let parse raw =
    match
      V.and_then
        (V.trimmed_non_empty ~field:"subtitle"
           ~message:"Subtitle cannot be empty when set; use Clear to remove it."
           (Some raw))
        (V.max_chars ~field:"subtitle" ~max:max_chars
           ~message:"Subtitle must be at most 180 characters.")
    with
    | Ok v -> Ok v
    | Error errs ->
        Error (first_err ~field:"subtitle" ~default:"Invalid subtitle." errs)

  let of_string = parse

  let validate_optional ?(field = "subtitle") raw_opt =
    V.optional_trimmed ~field
      (fun ~field s -> V.of_result ~field (parse s))
      raw_opt

  let validate_patch ?(field = "subtitle") p = V.patch_field ~field ~parse p
  let to_string t = t
  let equal = String.equal
  let pp fmt t = Format.pp_print_string fmt t
end

module Post_slug = struct
  type t = string

  let max_chars = 80

  let parse raw =
    match
      V.slug ~field:"slug" ~max_len:max_chars
        ~message:"Slug must use lowercase letters, digits, and single hyphens."
        raw
    with
    | Ok v -> Ok v
    | Error errs ->
        Error
          (first_err ~field:"slug"
             ~default:
               "Slug must use lowercase letters, digits, and single hyphens."
             errs)

  let of_string = parse

  let validate ?(field = "slug") raw_opt =
    V.and_then (V.trimmed_non_empty ~field ~message:"Slug is required." raw_opt)
      (fun s -> V.of_result ~field (parse s))

  let to_string t = t
  let equal = String.equal
  let pp fmt t = Format.pp_print_string fmt t
end

module Post_body = struct
  type t = string

  let max_bytes = 65_536

  let parse raw =
    match
      V.and_then
        (V.trimmed_non_empty ~field:"body" ~message:"Body is required."
           (Some raw))
        (V.byte_bounds ~field:"body" ~min_bytes:1 ~max_bytes
           ~message:(Printf.sprintf "Body must be at most %d bytes." max_bytes))
    with
    | Ok v -> Ok v
    | Error errs ->
        Error (first_err ~field:"body" ~default:"Invalid body." errs)

  let of_string = parse

  let validate ?(field = "body") raw_opt =
    V.and_then (V.trimmed_non_empty ~field ~message:"Body is required." raw_opt)
      (fun s -> V.of_result ~field (parse s))

  let to_string t = t
  let equal = String.equal
  let pp fmt t = Format.pp_print_string fmt t
end

let normalize_rfc3339_utc raw =
  let trimmed = String.trim raw in
  match Ptime.of_rfc3339 trimmed with
  | Ok (pt, _, _) -> Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:0 pt
  | Error _ ->
      if String.ends_with ~suffix:"Z" trimmed then trimmed
      else "2026-12-05T00:00:00Z"

module Post_status = struct
  type t = Draft | Published of string

  let of_db ~status ~published_at =
    match (status, published_at) with
    | "draft", _ -> Ok Draft
    | "published", Some ts -> Ok (Published (normalize_rfc3339_utc ts))
    | "published", None -> Error "Published post is missing published_at."
    | other, _ -> Error ("Unknown post status: " ^ other)

  let to_dto = function
    | Draft -> Starter_shared.Posts_contract.Draft
    | Published ts ->
        Starter_shared.Posts_contract.Published
          { published_at = normalize_rfc3339_utc ts }
end

type post = {
  id : Starter_shared.Ids.Post_id.t;
  team_slug : Team_slug.t;
  author_id : Starter_shared.Ids.User_id.t;
  slug : Post_slug.t;
  title : Post_title.t;
  subtitle : Post_subtitle.t option;
  body : Post_body.t;
  status : Post_status.t;
  version : Starter_shared.Ids.Int32_count.t;
  updated_at : string;
}

type create_input = {
  title : Post_title.t;
  slug : Post_slug.t;
  subtitle : Post_subtitle.t option;
  body : Post_body.t;
  publish_now : bool;
}

type validated_patch = {
  title : Post_title.t Patch.t;
  slug : Post_slug.t Patch.t;
  subtitle : Post_subtitle.t Patch.t;
  body : Post_body.t Patch.t;
  expected_version : Starter_shared.Ids.Int32_count.t;
}

let revision_seq_of_version (v : Starter_shared.Ids.Int32_count.t) : int64 =
  Int64.add 9_007_199_254_740_992L
    (Int64.of_int32 (Starter_shared.Ids.Int32_count.to_int32 v))

let uuid_counter = Atomic.make 1

let new_post_id () =
  let ms = Int64.of_float (Unix.gettimeofday () *. 1000.0) in
  let seq = Atomic.fetch_and_add uuid_counter 1 in
  let rand_a = seq lxor Hashtbl.hash (Unix.getpid (), ms) land 0x0fff in
  let rand_b_hi = Hashtbl.hash ("b1", seq, ms) land 0x3fff lor 0x8000 in
  let rand_b_lo =
    Int64.logand
      (Int64.logxor
         (Int64.shift_left (Int64.of_int (Hashtbl.hash ("b2", seq))) 20)
         (Int64.of_int (Hashtbl.hash ("b3", ms, seq))))
      0xffffffffffffL
  in
  let time_hi =
    Int64.to_int (Int64.shift_right_logical ms 16) land 0xffffffff
  in
  let time_lo = Int64.to_int ms land 0xffff in
  let ver_rand_a = 0x7000 lor rand_a in
  let raw =
    Printf.sprintf "%08x-%04x-%04x-%04x-%012Lx" time_hi time_lo ver_rand_a
      rand_b_hi rand_b_lo
  in
  Result.get_ok (Starter_shared.Ids.Post_id.of_string raw)

let now_rfc3339_utc (epoch_s : float) : string =
  match Ptime.of_float_s epoch_s with
  | Some pt -> Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:0 pt
  | None -> "2026-12-05T00:00:00Z"

let to_dto (p : post) : Starter_shared.Posts_contract.post_dto =
  {
    id = p.id;
    team_slug = Team_slug.to_shared_id p.team_slug;
    slug = Post_slug.to_string p.slug;
    title = Post_title.to_string p.title;
    subtitle = Option.map Post_subtitle.to_string p.subtitle;
    body = Post_body.to_string p.body;
    status = Post_status.to_dto p.status;
    version = p.version;
    revision_seq = revision_seq_of_version p.version;
    updated_at = normalize_rfc3339_utc p.updated_at;
  }

let apply_patch (p : post) (patch : validated_patch) =
  if not (Starter_shared.Ids.Int32_count.equal p.version patch.expected_version)
  then Error `Version_conflict
  else
    let req_apply ~current pat =
      (Patch.apply_required ~current pat
        :> (_, [ `Cannot_clear_required | `Version_conflict ]) result)
    in
    let ( let* ) = Result.bind in
    let* title = req_apply ~current:p.title patch.title in
    let* slug = req_apply ~current:p.slug patch.slug in
    let* body = req_apply ~current:p.body patch.body in
    let subtitle = Patch.apply ~current:p.subtitle patch.subtitle in
    let next_v =
      Int32.add (Starter_shared.Ids.Int32_count.to_int32 p.version) 1l
    in
    let version =
      match Starter_shared.Ids.Int32_count.of_int32 next_v with
      | Ok v -> v
      | Error _ -> p.version
    in
    Ok { p with title; slug; subtitle; body; version }
