(** Vite 6 development server hot-reload and hashed production manifest asset
    resolver. *)

(** {1 Types and operations} *)

type resolved_assets = {
  asset_version : string;
  entry_js : string;
  entry_css : string list;
  dev_vite_origin : string option;
}

type error =
  | Invalid_dev_origin of string
  | Manifest_missing of { searched_paths : string list }
  | Manifest_malformed of { path : string; detail : string }
  | Entry_not_found of { path : string; entry_key : string }

val pp_error : Format.formatter -> error -> unit
val error_to_string : error -> string

val resolve :
  ?entry_key:string ->
  public_dir:string ->
  dev_vite_origin:string option ->
  unit ->
  (resolved_assets, error) result
(** When [dev_vite_origin] is [Some origin] (populated from
    [CAMAVEL_VITE_ORIGIN]), validates an [http://] or [https://] origin, strips
    any trailing slash, sets [entry_js = entry_key] (default
    ["resources/js/app.ts"]), [entry_css = []], and
    [asset_version = "dev:" ^ normalized_origin]. When [dev_vite_origin] is
    [None], loads [<public_dir>/build/.vite/manifest.json] (falling back to
    [<public_dir>/build/manifest.json]), hashes the raw manifest bytes as
    ["sha256:" ^ hex], and resolves ["/build/" ^ file] plus deduplicated
    ["/build/" ^ css] across [entry_key] and its static ["imports"] closure. *)

val test_stub :
  ?asset_version:string ->
  ?entry_js:string ->
  ?entry_css:string list ->
  unit ->
  resolved_assets
(** Deterministic in-memory asset descriptor for test suites so feature tests do
    not require a prior [vite build] on disk. *)
