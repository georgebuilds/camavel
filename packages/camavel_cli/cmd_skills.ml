type finding = { skill : string; line : int; rule : string; detail : string }

type snippet = {
  skill : string;
  start_line : int;
  expect_compile_fail : bool;
  code : string;
}

let required_skills =
  [
    "env-and-tx";
    "contracts-and-ts";
    "migrations-and-schema";
    "models-and-queries";
    "routes-and-pages";
    "testing-and-cli";
  ]

let max_skill_lines = 160

let forbidden_tokens =
  [
    ("\xe2\x80\x94", "forbidden_em_dash", "contains forbidden U+2014 em-dash");
    ( "\xe2\x80\x95",
      "forbidden_horizontal_bar",
      "contains forbidden U+2015 horizontal bar" );
    ("laravel-ml", "forbidden_legacy_token", "mentions legacy 'laravel-ml'");
    ("Laravel_ml", "forbidden_legacy_token", "mentions legacy 'Laravel_ml'");
    ("spike-app", "forbidden_legacy_token", "mentions legacy 'spike-app'");
    ("spike-dev", "forbidden_legacy_token", "mentions legacy 'spike-dev'");
    ( "spike-migrate",
      "forbidden_legacy_token",
      "mentions legacy 'spike-migrate'" );
    ("Dream.", "forbidden_legacy_token", "mentions disqualified 'Dream.'");
    ("Lwt.", "forbidden_legacy_token", "mentions disqualified 'Lwt.'");
    ( "ppx_rapper",
      "forbidden_legacy_token",
      "mentions disqualified 'ppx_rapper'" );
    ("Petrol", "forbidden_legacy_token", "mentions disqualified 'Petrol'");
    ( "." ^ "notes/",
      "forbidden_internal_label",
      "mentions internal planning path" );
    ( "execution " ^ "canvas",
      "forbidden_internal_label",
      "mentions internal planning label" );
    ( "Cara" ^ "vel",
      "forbidden_umbrella_brand",
      "mentions forbidden umbrella brand" );
    ( "framework " ^ "family",
      "forbidden_umbrella_brand",
      "mentions forbidden umbrella phrasing" );
  ]

let contains_sub haystack needle =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 then true
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub haystack i nlen = needle then true
      else loop (i + 1)
    in
    loop 0

let split_lines content =
  let raw = String.split_on_char '\n' content in
  let strip_cr s =
    let len = String.length s in
    if len > 0 && s.[len - 1] = '\r' then String.sub s 0 (len - 1) else s
  in
  let lines = List.map strip_cr raw in
  match List.rev lines with "" :: rest -> List.rev rest | _ -> lines

let extract_ocaml_snippets ~skill content =
  let lines = split_lines content in
  let snippets = ref [] in
  let findings = ref [] in
  let in_block = ref None in
  let buf = ref [] in
  List.iteri
    (fun idx line ->
      let line_no = idx + 1 in
      let trimmed = String.trim line in
      match !in_block with
      | None -> (
          if String.starts_with ~prefix:"```" trimmed then
            let info =
              String.trim (String.sub trimmed 3 (String.length trimmed - 3))
            in
            let tokens =
              String.split_on_char ' ' info
              |> List.filter (fun s -> String.length s > 0)
            in
            match tokens with
            | "ocaml" :: rest ->
                if List.mem "ignore" rest then (
                  findings :=
                    {
                      skill;
                      line = line_no;
                      rule = "disallowed_ignore_tag";
                      detail =
                        "Fenced 'ocaml ignore' blocks are disallowed; every \
                         OCaml snippet must compile or be tagged 'ocaml \
                         compile-fail'.";
                    }
                    :: !findings;
                  in_block := Some (`Skip, line_no))
                else
                  let expect_cf = List.mem "compile-fail" rest in
                  buf := [];
                  in_block := Some (`Ocaml expect_cf, line_no + 1)
            | _ -> in_block := Some (`Other, line_no))
      | Some (kind, start_line) -> (
          if String.equal trimmed "```" then (
            (match kind with
            | `Ocaml expect_compile_fail ->
                let code = String.concat "\n" (List.rev !buf) in
                snippets :=
                  { skill; start_line; expect_compile_fail; code } :: !snippets
            | `Skip | `Other -> ());
            buf := [];
            in_block := None)
          else
            match kind with
            | `Ocaml _ -> buf := line :: !buf
            | `Skip | `Other -> ()))
    lines;
  (match !in_block with
  | Some (`Ocaml _, start_line) ->
      findings :=
        {
          skill;
          line = start_line;
          rule = "unclosed_code_fence";
          detail = "Unclosed fenced OCaml code block.";
        }
        :: !findings
  | _ -> ());
  let snippets = List.rev !snippets in
  let findings = List.rev !findings in
  if findings <> [] then Error findings else Ok snippets

let check_frontmatter ~skill lines =
  match lines with
  | first :: rest when String.equal (String.trim first) "---" -> (
      let rec collect acc line_no = function
        | [] ->
            Error
              [
                {
                  skill;
                  line = 1;
                  rule = "invalid_frontmatter";
                  detail = "Unterminated YAML frontmatter block.";
                };
              ]
        | l :: _tl when String.equal (String.trim l) "---" -> Ok (List.rev acc)
        | l :: tl -> collect ((line_no, l) :: acc) (line_no + 1) tl
      in
      match collect [] 2 rest with
      | Error _ as e -> e
      | Ok fm_lines ->
          let found_name = ref None in
          let found_desc = ref None in
          List.iter
            (fun (_ln, l) ->
              let t = String.trim l in
              if String.starts_with ~prefix:"name:" t then
                found_name :=
                  Some (String.trim (String.sub t 5 (String.length t - 5)))
              else if String.starts_with ~prefix:"description:" t then
                found_desc :=
                  Some (String.trim (String.sub t 12 (String.length t - 12))))
            fm_lines;
          let errs = ref [] in
          (match !found_name with
          | Some n when String.equal n skill -> ()
          | Some other ->
              errs :=
                {
                  skill;
                  line = 2;
                  rule = "frontmatter_name_mismatch";
                  detail =
                    Printf.sprintf
                      "Frontmatter name %S does not match directory %S." other
                      skill;
                }
                :: !errs
          | None ->
              errs :=
                {
                  skill;
                  line = 1;
                  rule = "missing_frontmatter_name";
                  detail = "Missing 'name:' field in YAML frontmatter.";
                }
                :: !errs);
          (match !found_desc with
          | Some d when String.length d > 0 -> ()
          | _ ->
              errs :=
                {
                  skill;
                  line = 1;
                  rule = "missing_frontmatter_description";
                  detail =
                    "Missing or empty 'description:' field in YAML frontmatter.";
                }
                :: !errs);
          if !errs = [] then Ok () else Error (List.rev !errs))
  | _ ->
      Error
        [
          {
            skill;
            line = 1;
            rule = "missing_frontmatter";
            detail = "SKILL.md must begin with YAML frontmatter ('---').";
          };
        ]

let check_prose_and_length ~skill lines =
  let findings = ref [] in
  let nlines = List.length lines in
  if nlines > max_skill_lines then
    findings :=
      {
        skill;
        line = nlines;
        rule = "line_limit_exceeded";
        detail =
          Printf.sprintf "SKILL.md has %d lines (maximum allowed is %d)." nlines
            max_skill_lines;
      }
      :: !findings;
  List.iteri
    (fun idx line ->
      let line_no = idx + 1 in
      List.iter
        (fun (tok, rule, detail) ->
          if contains_sub line tok then
            findings := { skill; line = line_no; rule; detail } :: !findings)
        forbidden_tokens)
    lines;
  List.rev !findings

let read_file_string path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () ->
      let len = in_channel_length ic in
      really_input_string ic len)

let run_process_capture ~env prog argv =
  try
    let ic_out, oc_in, ic_err =
      Unix.open_process_args_full prog (Array.of_list (prog :: argv)) env
    in
    close_out oc_in;
    let read_all ic =
      let buf = Buffer.create 256 in
      (try
         while true do
           Buffer.add_string buf (input_line ic);
           Buffer.add_char buf '\n'
         done
       with End_of_file -> ());
      Buffer.contents buf
    in
    let out_s = read_all ic_out in
    let err_s = read_all ic_err in
    let status = Unix.close_process_full (ic_out, oc_in, ic_err) in
    let code =
      match status with
      | Unix.WEXITED c -> c
      | Unix.WSIGNALED s -> 128 + s
      | Unix.WSTOPPED s -> 128 + s
    in
    Ok (code, out_s, err_s)
  with exn -> Error (Printexc.to_string exn)

let rec collect_objs_byte_dirs ~root acc =
  if not (Sys.file_exists root && Sys.is_directory root) then acc
  else
    match Sys.readdir root with
    | exception _ -> acc
    | entries ->
        Array.fold_left
          (fun a name ->
            let full = Filename.concat root name in
            if String.ends_with ~suffix:".objs" name && Sys.is_directory full
            then
              let byte_dir = Filename.concat full "byte" in
              if Sys.file_exists byte_dir && Sys.is_directory byte_dir then
                byte_dir :: a
              else a
            else if
              name <> "test" && name <> "camavel_cli" && name <> "bin"
              && name <> "node_modules" && name <> ".ppx"
              && try Sys.is_directory full with _ -> false
            then collect_objs_byte_dirs ~root:full a
            else a)
          acc entries

let dedup_list xs =
  let seen = Hashtbl.create (List.length xs) in
  List.filter
    (fun x ->
      if x = "" || Hashtbl.mem seen x then false
      else (
        Hashtbl.add seen x ();
        true))
    xs

let query_ocamlfind_includes ~env pkgs =
  let args = [ "query"; "-r"; "-i-format" ] @ pkgs in
  match run_process_capture ~env "ocamlfind" args with
  | Ok (0, out_s, _) ->
      out_s |> String.split_on_char '\n'
      |> List.concat_map (String.split_on_char ' ')
      |> List.filter_map (fun tok ->
          let t = String.trim tok in
          if t = "" || t = "-I" then None else Some t)
  | _ -> []

let resolve_include_dirs ~env (ctx : Project_context.t) =
  let build_root = Filename.concat ctx.dune_root "_build/default" in
  let local_roots =
    match ctx.layout with
    | Project_context.Monorepo_starter ->
        [
          Filename.concat build_root "packages";
          Filename.concat build_root "starter/shared";
          Filename.concat build_root "starter/app";
        ]
    | Project_context.Standalone_app ->
        [
          Filename.concat build_root "shared";
          Filename.concat build_root "app";
          Filename.concat build_root "vendor/camavel/packages";
        ]
  in
  let local_dirs =
    List.fold_left
      (fun acc r -> collect_objs_byte_dirs ~root:r acc)
      [] local_roots
  in
  let base_ext_pkgs =
    [
      "eio";
      "eio_main";
      "eio.mock";
      "caqti";
      "caqti.classic";
      "caqti-eio";
      "yojson";
      "ptime";
      "uri";
      "alcotest";
    ]
  in
  let fw_pkgs =
    match ctx.layout with
    | Project_context.Monorepo_starter -> []
    | Project_context.Standalone_app ->
        let vendor_pkgs =
          Filename.concat build_root "vendor/camavel/packages"
        in
        if Sys.file_exists vendor_pkgs then []
        else
          [
            "camavel";
            "camavel_shared";
            "camavel_db";
            "camavel_migrations";
            "camavel_http";
            "camavel_html";
            "camavel_inertia";
            "camavel_test";
          ]
  in
  let ext_dirs = query_ocamlfind_includes ~env (fw_pkgs @ base_ext_pkgs) in
  dedup_list (local_dirs @ ext_dirs)

let parse_ocamlc_line_number ~skill err_text fallback_line =
  let needle = Printf.sprintf "File \"%s/SKILL.md\", line " skill in
  let nlen = String.length needle in
  let elen = String.length err_text in
  let rec find i =
    if i + nlen > elen then fallback_line
    else if String.sub err_text i nlen = needle then (
      let j = ref (i + nlen) in
      while !j < elen && err_text.[!j] >= '0' && err_text.[!j] <= '9' do
        incr j
      done;
      if !j > i + nlen then
        Option.value ~default:fallback_line
          (int_of_string_opt (String.sub err_text (i + nlen) (!j - i - nlen)))
      else fallback_line)
    else find (i + 1)
  in
  find 0

let first_error_detail err_text =
  let lines =
    split_lines err_text |> List.map String.trim
    |> List.filter (fun s -> s <> "")
  in
  match List.find_opt (String.starts_with ~prefix:"Error:") lines with
  | Some l -> l
  | None -> (
      match lines with
      | [] -> "OCaml typecheck failed."
      | _ -> String.concat " | " (List.filteri (fun i _ -> i < 3) lines))

let rec rm_rf path =
  if Sys.file_exists path then
    let st = Unix.lstat path in
    match st.st_kind with
    | Unix.S_DIR ->
        Array.iter
          (fun name -> rm_rf (Filename.concat path name))
          (Sys.readdir path);
        Unix.rmdir path
    | _ -> Unix.unlink path

let compile_snippet ~env ~include_args ~tmp_dir ~idx (snip : snippet) =
  let ml_path = Filename.concat tmp_dir (Printf.sprintf "snippet_%d.ml" idx) in
  let content =
    Printf.sprintf "module Snippet_%d = struct\n# %d \"%s/SKILL.md\"\n%s\nend\n"
      idx snip.start_line snip.skill snip.code
  in
  let oc = open_out_bin ml_path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () -> output_string oc content);
  let args =
    [
      "-c";
      "-stop-after";
      "typing";
      "-w";
      "+a-4-27-32-34-37-40-41-42-44-45-48-70";
    ]
    @ include_args @ [ ml_path ]
  in
  match run_process_capture ~env "ocamlc.opt" args with
  | Error msg ->
      Some
        {
          skill = snip.skill;
          line = snip.start_line;
          rule = "compiler_exec_failed";
          detail = msg;
        }
  | Ok (rc, _out_s, err_s) -> (
      match (snip.expect_compile_fail, rc = 0) with
      | false, true -> None
      | true, false -> None
      | true, true ->
          Some
            {
              skill = snip.skill;
              line = snip.start_line;
              rule = "compile_fail_unexpected_pass";
              detail =
                "Snippet marked 'ocaml compile-fail' unexpectedly typechecked \
                 without error.";
            }
      | false, false ->
          let err_line =
            parse_ocamlc_line_number ~skill:snip.skill err_s snip.start_line
          in
          Some
            {
              skill = snip.skill;
              line = err_line;
              rule = "ocaml_typecheck_failed";
              detail = first_error_detail err_s;
            })

let finding_to_yojson (f : finding) : Yojson.Safe.t =
  `Assoc
    [
      ("skill", `String f.skill);
      ("line", `Int f.line);
      ("rule", `String f.rule);
      ("detail", `String f.detail);
    ]

let relative_display ~base path =
  let prefix = base ^ "/" in
  if String.starts_with ~prefix path then
    String.sub path (String.length prefix)
      (String.length path - String.length prefix)
  else path

let run_skills_check ?root_override ~json:_ () =
  let command = "skills:check" in
  match Project_context.detect ?start_dir:root_override () with
  | Error msg ->
      let err_item =
        { Cli_json.code = "project_not_found"; message = msg; details = None }
      in
      let envelope = Cli_json.error_envelope ~command ~errors:[ err_item ] () in
      (Exit_code.Usage_error, envelope, [ msg ])
  | Ok ctx ->
      let env = Native_env.subprocess_env () in
      let skills_dir = ctx.skills_dir in
      let all_findings = ref [] in
      let all_snippets = ref [] in
      let checked_skills = ref 0 in
      List.iter
        (fun skill ->
          let skill_path =
            Filename.concat (Filename.concat skills_dir skill) "SKILL.md"
          in
          if
            not (Sys.file_exists skill_path && not (Sys.is_directory skill_path))
          then
            all_findings :=
              {
                skill;
                line = 1;
                rule = "missing_skill_file";
                detail = Printf.sprintf "Missing required file %s." skill_path;
              }
              :: !all_findings
          else (
            incr checked_skills;
            let content = read_file_string skill_path in
            let lines = split_lines content in
            (match check_frontmatter ~skill lines with
            | Ok () -> ()
            | Error fs -> all_findings := List.rev_append fs !all_findings);
            let prose_fs = check_prose_and_length ~skill lines in
            all_findings := List.rev_append prose_fs !all_findings;
            match extract_ocaml_snippets ~skill content with
            | Error fs -> all_findings := List.rev_append fs !all_findings
            | Ok [] ->
                all_findings :=
                  {
                    skill;
                    line = 1;
                    rule = "missing_ocaml_snippet";
                    detail =
                      "SKILL.md must include at least one fenced 'ocaml' \
                       example block.";
                  }
                  :: !all_findings
            | Ok snips -> all_snippets := List.rev_append snips !all_snippets))
        required_skills;
      let snippets = List.rev !all_snippets in
      let include_dirs = resolve_include_dirs ~env ctx in
      let include_args = List.concat_map (fun d -> [ "-I"; d ]) include_dirs in
      let tmp_dir =
        Filename.concat
          (Filename.get_temp_dir_name ())
          (Printf.sprintf "camavel-skills-check-%d-%d" (Unix.getpid ())
             (int_of_float (Unix.gettimeofday () *. 1000.0) mod 100_000))
      in
      Unix.mkdir tmp_dir 0o700;
      Fun.protect
        ~finally:(fun () -> try rm_rf tmp_dir with _ -> ())
        (fun () ->
          List.iteri
            (fun idx snip ->
              match compile_snippet ~env ~include_args ~tmp_dir ~idx snip with
              | None -> ()
              | Some f -> all_findings := f :: !all_findings)
            snippets);
      let findings = List.rev !all_findings in
      let finding_count = List.length findings in
      let display_root = relative_display ~base:ctx.dune_root skills_dir in
      let data =
        `Assoc
          [
            ("skillsRoot", `String display_root);
            ("checkedSkills", `Int !checked_skills);
            ("compiledSnippets", `Int (List.length snippets));
            ("findingCount", `Int finding_count);
            ("findings", `List (List.map finding_to_yojson findings));
          ]
      in
      if finding_count = 0 then
        let envelope = Cli_json.ok_envelope ~command ~data in
        let human =
          [
            Printf.sprintf
              "skills:check passed (%d skills, %d OCaml snippets compiled, 0 \
               findings) in %s"
              !checked_skills (List.length snippets) display_root;
          ]
        in
        (Exit_code.Ok, envelope, human)
      else
        let error_items =
          List.map
            (fun (f : finding) ->
              {
                Cli_json.code = f.rule;
                message =
                  Printf.sprintf "%s/SKILL.md:%d [%s]: %s" f.skill f.line f.rule
                    f.detail;
                details = Some (finding_to_yojson f);
              })
            findings
        in
        let envelope =
          Cli_json.error_envelope ~command ~data ~errors:error_items ()
        in
        let human =
          Printf.sprintf "skills:check failed with %d finding(s):" finding_count
          :: List.map (fun e -> "  " ^ e.Cli_json.message) error_items
        in
        (Exit_code.Validation_failed, envelope, human)

let subcommand : Subcommand_registry.entry =
  let name = "skills:check" in
  let synopsis = "Compile-check bundled Camavel skill snippets." in
  let json_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "json" ]
          ~doc:"Emit deterministic schemaVersion 1 JSON on stdout.")
  in
  let root_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "root" ] ~docv:"DIR"
          ~doc:"Project root directory override (defaults to cwd walk-up).")
  in
  let action json root_override = run_skills_check ?root_override ~json () in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info Cmdliner.Term.(const action $ json_flag $ root_arg)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }
