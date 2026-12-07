(** Framework SemVer string, release tag, VCS watermark metadata, and public
    tagline constants. *)

(** {1 API} *)

val current : string
(** Canonical SemVer string (["0.1.1"] in working-tree builds when
    ["%%VERSION_NUM%%"] has not been substituted, or the stripped tag version
    after [dune subst] runs on an annotated release tag). *)

val release_tag : string
(** Annotated Git tag corresponding to [current] (["v" ^ current], e.g.
    ["v0.1.1"]). *)

val vcs_commit_id : string option
(** [None] in working-tree builds; [Some sha] after [dune subst] substitutes
    ["%%VCS_COMMIT_ID%%"]. *)

val tagline : string
val ocaml_target : string

val resolve_watermark :
  raw_version_num:string ->
  raw_commit_id:string ->
  fallback_version:string ->
  string * string option
(** Pure watermark resolver exposed for deterministic unit tests: treats any raw
    string starting with ["%%"] or empty whitespace as unsubstituted and falls
    back to [fallback_version] / [None]. *)
