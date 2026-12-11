let fallback_version = "0.2.0"
let raw_version_num = "%%VERSION_NUM%%"
let raw_commit_id = "%%VCS_COMMIT_ID%%"

let is_unsubstituted s =
  let t = String.trim s in
  String.length t = 0 || (String.length t >= 2 && t.[0] = '%' && t.[1] = '%')

let strip_leading_v s =
  let t = String.trim s in
  if String.length t >= 2 && (t.[0] = 'v' || t.[0] = 'V') then
    String.sub t 1 (String.length t - 1)
  else t

let resolve_watermark ~raw_version_num ~raw_commit_id ~fallback_version =
  let version =
    if is_unsubstituted raw_version_num then String.trim fallback_version
    else strip_leading_v raw_version_num
  in
  let commit =
    if is_unsubstituted raw_commit_id then None
    else Some (String.trim raw_commit_id)
  in
  (version, commit)

let current, vcs_commit_id =
  resolve_watermark ~raw_version_num ~raw_commit_id ~fallback_version

let release_tag = "v" ^ current

let tagline =
  "An MIT-licensed, Laravel-inspired full-stack web framework for OCaml."

let ocaml_target = "5.5.2"
