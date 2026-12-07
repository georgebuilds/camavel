(** Coding-agent skill and documentation OCaml/MLX/TSX snippet verification
    subcommand implementing [camavel skills:check]. *)

(** {1 Types and operations} *)

type finding = {
  skill : string;
  source : string;
  line : int;
  rule : string;
  detail : string;
}

type snippet_lang = Ocaml | Mlx | Tsx

type snippet = {
  lang : snippet_lang;
  skill : string;
  source : string;
  start_line : int;
  expect_compile_fail : bool;
  expect_error : string option;
  code : string;
}

val required_skills : string list

val extract_ocaml_snippets :
  ?source:string ->
  ?require_check_tag:bool ->
  skill:string ->
  string ->
  (snippet list, finding list) result

val run_skills_check :
  ?root_override:string ->
  ?include_docs:bool ->
  ?docs_dir:string ->
  ?min_doc_snippets:int ->
  ?min_doc_compile_fail:int ->
  json:bool ->
  unit ->
  Exit_code.t * Cli_json.envelope * string list

val subcommand : Subcommand_registry.entry
