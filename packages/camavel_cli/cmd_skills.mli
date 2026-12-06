type finding = { skill : string; line : int; rule : string; detail : string }

type snippet = {
  skill : string;
  start_line : int;
  expect_compile_fail : bool;
  code : string;
}

val required_skills : string list

val extract_ocaml_snippets :
  skill:string -> string -> (snippet list, finding list) result

val run_skills_check :
  ?root_override:string ->
  json:bool ->
  unit ->
  Exit_code.t * Cli_json.envelope * string list

val subcommand : Subcommand_registry.entry
