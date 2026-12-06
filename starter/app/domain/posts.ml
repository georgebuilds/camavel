(* MIT License. Domain smart constructors and DTO mapping for starter Posts. *)

module Post_title = struct
  type t = string

  let of_string raw =
    let trimmed = String.trim raw in
    let len = String.length trimmed in
    if len = 0 then Error "Title is required."
    else if len > 200 then Error "Title must be at most 200 characters."
    else Ok trimmed

  let to_string t = t
end

module Post_slug = struct
  type t = string

  let is_slug_char = function 'a' .. 'z' | '0' .. '9' -> true | _ -> false

  let is_valid_slug s =
    let len = String.length s in
    if len < 1 || len > 80 then false
    else if s.[0] = '-' || s.[len - 1] = '-' then false
    else
      let ok = ref true in
      let prev_hyphen = ref false in
      for i = 0 to len - 1 do
        let c = s.[i] in
        if c = '-' then (
          if !prev_hyphen then ok := false;
          prev_hyphen := true)
        else if is_slug_char c then prev_hyphen := false
        else ok := false
      done;
      !ok

  let of_string raw =
    let trimmed = String.trim raw in
    if is_valid_slug trimmed then Ok trimmed
    else Error "Slug must use lowercase letters, digits, and single hyphens."

  let to_string t = t
end

module Post_subtitle = struct
  type t = string

  let of_string raw =
    let trimmed = String.trim raw in
    let len = String.length trimmed in
    if len = 0 then
      Error "Subtitle cannot be empty when set; use Clear to remove it."
    else if len > 180 then Error "Subtitle must be at most 180 characters."
    else Ok trimmed

  let to_string t = t
end

module Post_body = struct
  type t = string

  let of_string raw =
    let trimmed = String.trim raw in
    if String.length trimmed = 0 then Error "Body is required." else Ok trimmed

  let to_string t = t
end

let revision_seq_of_version (v : int32) : int64 =
  Int64.add 9_007_199_254_740_992L (Int64.of_int32 v)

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

let normalize_rfc3339_utc raw =
  let trimmed = String.trim raw in
  match Ptime.of_rfc3339 trimmed with
  | Ok (pt, _, _) -> Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:0 pt
  | Error _ ->
      if String.ends_with ~suffix:"Z" trimmed then trimmed
      else "2026-12-05T00:00:00Z"

let to_dto (p : Models.Publishing.post) : Starter_shared.Posts_contract.post_dto
    =
  let status =
    match p.status with
    | `Draft -> Starter_shared.Posts_contract.Draft
    | `Published ts ->
        Starter_shared.Posts_contract.Published
          { published_at = normalize_rfc3339_utc ts }
  in
  let version =
    match Starter_shared.Ids.Int32_count.of_int32 p.version with
    | Ok v -> v
    | Error _ -> Starter_shared.Ids.Int32_count.one
  in
  {
    id = p.id;
    team_slug = p.team_slug;
    slug = p.slug;
    title = p.title;
    subtitle = p.subtitle;
    body = p.body;
    status;
    version;
    revision_seq = revision_seq_of_version p.version;
    updated_at = normalize_rfc3339_utc p.updated_at;
  }
