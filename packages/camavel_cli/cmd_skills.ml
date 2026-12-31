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
let default_min_doc_positive_snippets = 24
let default_min_doc_compile_fail_snippets = 4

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

let collapse_whitespace s =
  let buf = Buffer.create (String.length s) in
  let in_ws = ref false in
  String.iter
    (fun c ->
      match c with
      | ' ' | '\t' | '\n' | '\r' ->
          if not !in_ws then (
            Buffer.add_char buf ' ';
            in_ws := true)
      | _ ->
          Buffer.add_char buf c;
          in_ws := false)
    s;
  String.trim (Buffer.contents buf)

let split_lines content =
  let raw = String.split_on_char '\n' content in
  let strip_cr s =
    let len = String.length s in
    if len > 0 && s.[len - 1] = '\r' then String.sub s 0 (len - 1) else s
  in
  let lines = List.map strip_cr raw in
  match List.rev lines with "" :: rest -> List.rev rest | _ -> lines

let extract_expect_error lines =
  let ocaml_prefix = "(* expect-error:" in
  let ocaml_plen = String.length ocaml_prefix in
  let ts_prefix = "// expect-error:" in
  let ts_plen = String.length ts_prefix in
  List.find_map
    (fun line ->
      let t = String.trim line in
      let tlen = String.length t in
      if
        tlen >= ocaml_plen + 2
        && String.starts_with ~prefix:ocaml_prefix t
        && String.ends_with ~suffix:"*)" t
      then
        let inner =
          String.trim (String.sub t ocaml_plen (tlen - ocaml_plen - 2))
        in
        if inner = "" then None else Some inner
      else if tlen > ts_plen && String.starts_with ~prefix:ts_prefix t then
        let inner = String.trim (String.sub t ts_plen (tlen - ts_plen)) in
        if inner = "" then None else Some inner
      else None)
    lines

let extract_ocaml_snippets ?source ?(require_check_tag = false) ~skill content =
  let src =
    match source with Some s -> s | None -> Printf.sprintf "%s/SKILL.md" skill
  in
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
            | ("ocaml" | "mlx" | "tsx") :: rest ->
                let lang =
                  match List.hd tokens with
                  | "mlx" -> Mlx
                  | "tsx" -> Tsx
                  | _ -> Ocaml
                in
                if require_check_tag then
                  if List.mem "check" rest then (
                    let expect_cf = List.mem "compile-fail" rest in
                    buf := [];
                    in_block := Some (`Code (lang, expect_cf), line_no + 1))
                  else in_block := Some (`Other, line_no)
                else if List.mem "ignore" rest then (
                  findings :=
                    {
                      skill;
                      source = src;
                      line = line_no;
                      rule = "disallowed_ignore_tag";
                      detail =
                        "Fenced 'ocaml ignore', 'mlx ignore', or 'tsx ignore' \
                         blocks are disallowed; every snippet must compile or \
                         be tagged 'compile-fail'.";
                    }
                    :: !findings;
                  in_block := Some (`Skip, line_no))
                else
                  let expect_cf = List.mem "compile-fail" rest in
                  buf := [];
                  in_block := Some (`Code (lang, expect_cf), line_no + 1)
            | _ -> in_block := Some (`Other, line_no))
      | Some (kind, start_line) -> (
          if String.equal trimmed "```" then (
            (match kind with
            | `Code (lang, expect_compile_fail) ->
                let code_lines = List.rev !buf in
                let code = String.concat "\n" code_lines in
                let expect_error = extract_expect_error code_lines in
                snippets :=
                  {
                    lang;
                    skill;
                    source = src;
                    start_line;
                    expect_compile_fail;
                    expect_error;
                    code;
                  }
                  :: !snippets
            | `Skip | `Other -> ());
            buf := [];
            in_block := None)
          else
            match kind with
            | `Code _ -> buf := line :: !buf
            | `Skip | `Other -> ()))
    lines;
  (match !in_block with
  | Some (`Code _, start_line) ->
      findings :=
        {
          skill;
          source = src;
          line = start_line;
          rule = "unclosed_code_fence";
          detail = "Unclosed fenced OCaml code block.";
        }
        :: !findings
  | _ -> ());
  let snippets = List.rev !snippets in
  let findings = List.rev !findings in
  if findings <> [] then Error findings else Ok snippets

let check_frontmatter ~skill ~source lines =
  match lines with
  | first :: rest when String.equal (String.trim first) "---" -> (
      let rec collect acc line_no = function
        | [] ->
            Error
              [
                {
                  skill;
                  source;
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
                  source;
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
                  source;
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
                  source;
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
            source;
            line = 1;
            rule = "missing_frontmatter";
            detail = "SKILL.md must begin with YAML frontmatter ('---').";
          };
        ]

let check_prose_and_length ~skill ~source lines =
  let findings = ref [] in
  let nlines = List.length lines in
  if nlines > max_skill_lines then
    findings :=
      {
        skill;
        source;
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
            findings :=
              { skill; source; line = line_no; rule; detail } :: !findings)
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

let sanitize_compiler_env env =
  let filtered =
    env |> Array.to_list
    |> List.filter (fun entry ->
        not
          (String.starts_with ~prefix:"OCAML_COLOR=" entry
          || String.starts_with ~prefix:"CLICOLOR_FORCE=" entry))
  in
  Array.of_list ("OCAML_COLOR=never" :: filtered)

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

let rec collect_objs_mode_dirs ~mode_dir ~root acc =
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
              let sub = Filename.concat full mode_dir in
              if Sys.file_exists sub && Sys.is_directory sub then sub :: a
              else a
            else if
              name <> "test" && name <> "camavel_cli" && name <> "bin"
              && name <> "node_modules" && name <> ".ppx"
              && try Sys.is_directory full with _ -> false
            then collect_objs_mode_dirs ~mode_dir ~root:full a
            else a)
          acc entries

let collect_objs_byte_dirs ~root acc =
  collect_objs_mode_dirs ~mode_dir:"byte" ~root acc

let collect_objs_melange_dirs ~root acc =
  collect_objs_mode_dirs ~mode_dir:"melange" ~root acc

let is_version_snapshot_dir name =
  let len = String.length name in
  if len < 4 || name.[0] <> 'v' then false
  else
    match String.index_opt name '.' with
    | None -> false
    | Some dot when dot <= 1 || dot >= len - 1 -> false
    | Some dot ->
        let all_digits s =
          String.length s > 0
          && String.for_all (fun c -> c >= '0' && c <= '9') s
        in
        let major = String.sub name 1 (dot - 1) in
        let minor = String.sub name (dot + 1) (len - dot - 1) in
        all_digits major && all_digits minor

let rec collect_markdown_files ~root acc =
  if not (Sys.file_exists root && Sys.is_directory root) then acc
  else
    match Sys.readdir root with
    | exception _ -> acc
    | entries ->
        Array.sort String.compare entries;
        Array.fold_left
          (fun a name ->
            if
              name = "node_modules" || name = ".vitepress" || name = "scripts"
              || name = "public"
              || is_version_snapshot_dir name
            then a
            else
              let full = Filename.concat root name in
              if try Sys.is_directory full with _ -> false then
                collect_markdown_files ~root:full a
              else if String.ends_with ~suffix:".md" name then full :: a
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
  if pkgs = [] then []
  else
    let args = [ "query"; "-r"; "-i-format" ] @ pkgs in
    match run_process_capture ~env "ocamlfind" args with
    | Ok (0, out_s, _) ->
        out_s |> String.split_on_char '\n'
        |> List.concat_map (String.split_on_char ' ')
        |> List.filter_map (fun tok ->
            let t = String.trim tok in
            if t = "" || t = "-I" then None else Some t)
    | _ -> []

let query_optional_ocamlfind_includes ~env pkgs =
  List.concat_map (fun pkg -> query_ocamlfind_includes ~env [ pkg ]) pkgs

let resolve_include_dirs ~env (ctx : Project_context.t) =
  let build_root = Filename.concat ctx.dune_root "_build/default" in
  (match ctx.layout with
  | Project_context.Standalone_app ->
      let vendor_test_src =
        Filename.concat ctx.dune_root "vendor/camavel/packages/camavel_test"
      in
      let vendor_test_cmi =
        Filename.concat build_root
          "vendor/camavel/packages/camavel_test/.camavel_test.objs/byte/camavel_test.cmi"
      in
      if
        Sys.file_exists vendor_test_src && not (Sys.file_exists vendor_test_cmi)
      then
        ignore
          (run_process_capture ~env "dune"
             [
               "build";
               "--root";
               ctx.dune_root;
               "vendor/camavel/packages/camavel_test/.camavel_test.objs/byte/camavel_test.cmi";
             ])
  | Project_context.Monorepo_starter -> ());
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
  let optional_ext_pkgs =
    [
      "ipaddr";
      "digestif";
      "eqaf";
      "multipart_form";
      "multipart_form-eio";
      "mirage-crypto";
      "qcheck-core";
      "logs";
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
  let ext_dirs =
    query_ocamlfind_includes ~env (fw_pkgs @ base_ext_pkgs)
    @ query_optional_ocamlfind_includes ~env optional_ext_pkgs
  in
  dedup_list (local_dirs @ ext_dirs)

let parse_ocamlc_line_number ~source err_text fallback_line =
  let needle = Printf.sprintf "File \"%s\", line " source in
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

let query_ocamlfind_dir ~env pkg =
  match run_process_capture ~env "ocamlfind" [ "query"; pkg ] with
  | Ok (0, out_s, _) ->
      let trimmed = String.trim out_s in
      if trimmed = "" then None else Some trimmed
  | _ -> None

type melange_env = {
  melange_include_args : string list;
  ppx_args : string list;
}

let resolve_melange_env ~env (ctx : Project_context.t) : melange_env =
  let build_root = Filename.concat ctx.dune_root "_build/default" in
  (match ctx.layout with
  | Project_context.Standalone_app ->
      let vendored_mel_src =
        Filename.concat ctx.dune_root
          "vendor/camavel/packages/camavel_inertia_melange"
      in
      let vendored_mel_objs =
        Filename.concat build_root
          "vendor/camavel/packages/camavel_inertia_melange/.camavel_inertia_melange.objs/melange"
      in
      if
        Sys.file_exists vendored_mel_src
        && not (Sys.file_exists vendored_mel_objs)
      then
        ignore
          (run_process_capture ~env "dune"
             [
               "build";
               "--root";
               ctx.dune_root;
               "vendor/camavel/packages/camavel_inertia_melange/.camavel_inertia_melange.objs/melange/camavel_inertia_melange.cmi";
               "vendor/camavel/packages/camavel_inertia_melange/.camavel_inertia_melange.objs/melange/camavel_inertia_melange.cmj";
             ])
  | Project_context.Monorepo_starter -> ());
  let local_roots =
    match ctx.layout with
    | Project_context.Monorepo_starter ->
        [
          Filename.concat build_root "packages";
          Filename.concat build_root "starter/shared";
          Filename.concat build_root "starter-melange/frontend";
        ]
    | Project_context.Standalone_app ->
        [
          Filename.concat build_root "shared";
          Filename.concat build_root "frontend";
          Filename.concat build_root "vendor/camavel/packages";
        ]
  in
  let local_dirs =
    List.fold_left
      (fun acc r -> collect_objs_melange_dirs ~root:r acc)
      [] local_roots
  in
  let has_local_inertia_melange =
    List.exists (fun d -> contains_sub d "camavel_inertia_melange") local_dirs
  in
  let melange_pkgs =
    [ "melange.js"; "melange.dom"; "reason-react" ]
    @
    match ctx.layout with
    | Project_context.Monorepo_starter -> []
    | Project_context.Standalone_app ->
        let vendor_pkgs =
          Filename.concat build_root "vendor/camavel/packages"
        in
        if Sys.file_exists vendor_pkgs then
          if has_local_inertia_melange then []
          else [ "camavel_inertia_melange" ]
        else [ "camavel_shared"; "camavel_inertia_melange" ]
  in
  let pkg_melange_dirs =
    List.filter_map
      (fun pkg ->
        match query_ocamlfind_dir ~env pkg with
        | None -> None
        | Some dir ->
            let mel_sub = Filename.concat dir "melange" in
            if Sys.file_exists mel_sub && Sys.is_directory mel_sub then
              Some mel_sub
            else Some dir)
      melange_pkgs
  in
  let all_dirs = dedup_list (local_dirs @ pkg_melange_dirs) in
  let melange_include_args = List.concat_map (fun d -> [ "-I"; d ]) all_dirs in
  let ppx_args =
    let mel_ppx =
      Option.map
        (fun d -> Filename.concat d "ppx.exe --as-ppx")
        (query_ocamlfind_dir ~env "melange.ppx")
    in
    let rr_ppx =
      Option.map
        (fun d -> Filename.concat d "ppx.exe --as-ppx")
        (query_ocamlfind_dir ~env "reason-react-ppx")
    in
    (match mel_ppx with Some p -> [ "-ppx"; p ] | None -> [])
    @ match rr_ppx with Some p -> [ "-ppx"; p ] | None -> []
  in
  { melange_include_args; ppx_args }

let evaluate_compiler_result ~(rule_on_fail : string) ~(snip : snippet) rc err_s
    =
  match (snip.expect_compile_fail, rc = 0) with
  | false, true -> None
  | true, false -> (
      let normalized_err = collapse_whitespace err_s in
      match snip.expect_error with
      | Some expected ->
          let norm_expected = collapse_whitespace expected in
          if contains_sub normalized_err norm_expected then None
          else
            Some
              {
                skill = snip.skill;
                source = snip.source;
                line = snip.start_line;
                rule = "compile_fail_error_mismatch";
                detail =
                  Printf.sprintf
                    "Snippet marked 'compile-fail' did not emit expected error \
                     %S (got: %s)."
                    expected (first_error_detail err_s);
              }
      | None ->
          if contains_sub normalized_err "Unbound module" then
            Some
              {
                skill = snip.skill;
                source = snip.source;
                line = snip.start_line;
                rule = "compile_fail_unbound_module";
                detail =
                  Printf.sprintf
                    "Snippet marked 'compile-fail' failed with an unbound \
                     module instead of an API boundary error (%s)."
                    (first_error_detail err_s);
              }
          else None)
  | true, true ->
      Some
        {
          skill = snip.skill;
          source = snip.source;
          line = snip.start_line;
          rule = "compile_fail_unexpected_pass";
          detail =
            "Snippet marked 'compile-fail' unexpectedly typechecked without \
             error.";
        }
  | false, false ->
      let err_line =
        parse_ocamlc_line_number ~source:snip.source err_s snip.start_line
      in
      Some
        {
          skill = snip.skill;
          source = snip.source;
          line = err_line;
          rule = rule_on_fail;
          detail = first_error_detail err_s;
        }

let compile_mlx_snippet ~env ~(mel_env : melange_env) ~tmp_dir ~idx
    (snip : snippet) =
  let mlx_path =
    Filename.concat tmp_dir (Printf.sprintf "snippet_%d.mlx" idx)
  in
  let ml_path = Filename.concat tmp_dir (Printf.sprintf "snippet_%d.ml" idx) in
  let cmj_path =
    Filename.concat tmp_dir (Printf.sprintf "snippet_%d.cmj" idx)
  in
  let content =
    Printf.sprintf "module Snippet_%d = struct\n# %d \"%s\"\n%s\nend\n" idx
      snip.start_line snip.source snip.code
  in
  let oc = open_out_bin mlx_path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () -> output_string oc content);
  match run_process_capture ~env "mlx-pp" [ "-print-ml"; mlx_path ] with
  | Error msg ->
      Some
        {
          skill = snip.skill;
          source = snip.source;
          line = snip.start_line;
          rule = "mlx_preprocessor_exec_failed";
          detail = msg;
        }
  | Ok (rc, _out_s, err_s) when rc <> 0 ->
      evaluate_compiler_result ~rule_on_fail:"mlx_syntax_failed" ~snip rc err_s
  | Ok (_, out_ml, _) -> (
      let oc_ml = open_out_bin ml_path in
      Fun.protect
        ~finally:(fun () -> close_out_noerr oc_ml)
        (fun () -> output_string oc_ml out_ml);
      let args =
        [
          "--mel-stop-after-cmj"; "-w"; "+a-4-27-32-34-37-40-41-42-44-45-48-70";
        ]
        @ mel_env.ppx_args @ mel_env.melange_include_args
        @ [ "-o"; cmj_path; ml_path ]
      in
      match run_process_capture ~env "melc" args with
      | Error msg ->
          Some
            {
              skill = snip.skill;
              source = snip.source;
              line = snip.start_line;
              rule = "melc_exec_failed";
              detail = msg;
            }
      | Ok (rc, _out_s, err_s) ->
          evaluate_compiler_result ~rule_on_fail:"mlx_typecheck_failed" ~snip rc
            err_s)

type tsx_env = { tsc_bin : string; react_root : string }

let resolve_tsx_env (ctx : Project_context.t) : tsx_env option =
  let candidates =
    match ctx.layout with
    | Project_context.Monorepo_starter ->
        [ Filename.concat ctx.dune_root "starter-react"; ctx.app_root ]
    | Project_context.Standalone_app -> [ ctx.app_root; ctx.dune_root ]
  in
  List.find_map
    (fun root ->
      let tsc_bin = Filename.concat root "node_modules/.bin/tsc" in
      let inertia_react =
        Filename.concat root "node_modules/@inertiajs/react"
      in
      if Sys.file_exists tsc_bin && Sys.file_exists inertia_react then
        Some { tsc_bin; react_root = root }
      else None)
    candidates

let parse_tsc_line_number ~filename ~start_line output =
  let needle = filename ^ "(" in
  let nlen = String.length needle in
  let olen = String.length output in
  let rec find i =
    if i + nlen > olen then start_line
    else if String.sub output i nlen = needle then (
      let j = ref (i + nlen) in
      while !j < olen && output.[!j] >= '0' && output.[!j] <= '9' do
        incr j
      done;
      if !j > i + nlen then
        match
          int_of_string_opt (String.sub output (i + nlen) (!j - i - nlen))
        with
        | Some rel_line -> start_line + rel_line - 1
        | None -> start_line
      else start_line)
    else find (i + 1)
  in
  find 0

let first_tsc_error_detail output =
  let lines =
    split_lines output |> List.map String.trim |> List.filter (fun s -> s <> "")
  in
  match List.find_opt (fun l -> contains_sub l "error TS") lines with
  | Some l -> l
  | None -> (
      match lines with
      | [] -> "TypeScript TSX typecheck failed."
      | _ -> String.concat " | " (List.filteri (fun i _ -> i < 3) lines))

let compile_tsx_snippet ~env ~(tsx_env : tsx_env) ~tmp_dir ~idx (snip : snippet)
    =
  let nm_link = Filename.concat tmp_dir "node_modules" in
  if not (Sys.file_exists nm_link) then
    Unix.symlink (Filename.concat tsx_env.react_root "node_modules") nm_link;
  let fname = Printf.sprintf "snippet_%d.tsx" idx in
  let tsx_path = Filename.concat tmp_dir fname in
  let tsconfig_path =
    Filename.concat tmp_dir (Printf.sprintf "tsconfig_%d.json" idx)
  in
  let oc = open_out_bin tsx_path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () ->
      output_string oc snip.code;
      output_char oc '\n');
  let gen_glob =
    Filename.concat tsx_env.react_root "resources/js/generated/*"
  in
  let js_glob = Filename.concat tsx_env.react_root "resources/js/*" in
  let env_dts = Filename.concat tsx_env.react_root "resources/js/env.d.ts" in
  let tsconfig_json =
    `Assoc
      [
        ( "compilerOptions",
          `Assoc
            [
              ("target", `String "ES2022");
              ("module", `String "ESNext");
              ( "lib",
                `List
                  [ `String "ES2022"; `String "DOM"; `String "DOM.Iterable" ] );
              ("jsx", `String "react-jsx");
              ("moduleResolution", `String "bundler");
              ("allowImportingTsExtensions", `Bool true);
              ("isolatedModules", `Bool true);
              ("moduleDetection", `String "force");
              ("strict", `Bool true);
              ("skipLibCheck", `Bool true);
              ("noEmit", `Bool true);
              ("baseUrl", `String tmp_dir);
              ("types", `List [ `String "vite/client" ]);
              ( "paths",
                `Assoc
                  [
                    ("@/generated/*", `List [ `String gen_glob ]);
                    ("@/*", `List [ `String js_glob ]);
                  ] );
            ] );
        ("include", `List [ `String tsx_path; `String env_dts ]);
      ]
    |> Yojson.Safe.pretty_to_string
  in
  let oc_cfg = open_out_bin tsconfig_path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc_cfg)
    (fun () ->
      output_string oc_cfg tsconfig_json;
      output_char oc_cfg '\n');
  match
    run_process_capture ~env tsx_env.tsc_bin
      [ "--project"; tsconfig_path; "--noEmit"; "--pretty"; "false" ]
  with
  | Error msg ->
      Some
        {
          skill = snip.skill;
          source = snip.source;
          line = snip.start_line;
          rule = "tsx_compiler_exec_failed";
          detail = msg;
        }
  | Ok (rc, out_s, err_s) -> (
      let combined = String.trim (out_s ^ "\n" ^ err_s) in
      match (snip.expect_compile_fail, rc = 0) with
      | false, true -> None
      | true, false -> (
          let normalized_err = collapse_whitespace combined in
          match snip.expect_error with
          | Some expected ->
              let norm_expected = collapse_whitespace expected in
              if contains_sub normalized_err norm_expected then None
              else
                Some
                  {
                    skill = snip.skill;
                    source = snip.source;
                    line = snip.start_line;
                    rule = "compile_fail_error_mismatch";
                    detail =
                      Printf.sprintf
                        "TSX snippet marked 'compile-fail' did not emit \
                         expected error %S (got: %s)."
                        expected
                        (first_tsc_error_detail combined);
                  }
          | None -> None)
      | true, true ->
          Some
            {
              skill = snip.skill;
              source = snip.source;
              line = snip.start_line;
              rule = "compile_fail_unexpected_pass";
              detail =
                "TSX snippet marked 'compile-fail' unexpectedly typechecked \
                 without error.";
            }
      | false, false ->
          let err_line =
            parse_tsc_line_number ~filename:fname ~start_line:snip.start_line
              combined
          in
          Some
            {
              skill = snip.skill;
              source = snip.source;
              line = err_line;
              rule = "tsx_typecheck_failed";
              detail = first_tsc_error_detail combined;
            })

let compile_snippet ~env ~include_args ~mel_env ~tsx_env ~tmp_dir ~idx
    (snip : snippet) =
  match snip.lang with
  | Tsx -> (
      match tsx_env with
      | Some te -> compile_tsx_snippet ~env ~tsx_env:te ~tmp_dir ~idx snip
      | None -> None)
  | Mlx ->
      Option.bind mel_env (fun mel_env ->
          compile_mlx_snippet ~env ~mel_env ~tmp_dir ~idx snip)
  | Ocaml -> (
      let ml_path =
        Filename.concat tmp_dir (Printf.sprintf "snippet_%d.ml" idx)
      in
      let content =
        Printf.sprintf "module Snippet_%d = struct\n# %d \"%s\"\n%s\nend\n" idx
          snip.start_line snip.source snip.code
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
              source = snip.source;
              line = snip.start_line;
              rule = "compiler_exec_failed";
              detail = msg;
            }
      | Ok (rc, _out_s, err_s) ->
          evaluate_compiler_result ~rule_on_fail:"ocaml_typecheck_failed" ~snip
            rc err_s)

let finding_to_yojson (f : finding) : Yojson.Safe.t =
  `Assoc
    [
      ("skill", `String f.skill);
      ("source", `String f.source);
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

let resolve_docs_root ~ctx docs_dir =
  match docs_dir with
  | Some d ->
      if Filename.is_relative d then Filename.concat (Sys.getcwd ()) d else d
  | None -> Filename.concat ctx.Project_context.dune_root "docs"

let run_skills_check ?root_override ?(include_docs = false) ?docs_dir
    ?min_doc_snippets ?min_doc_compile_fail ~json:_ () =
  let command = "skills:check" in
  let check_docs = include_docs || Option.is_some docs_dir in
  match Project_context.detect ?start_dir:root_override () with
  | Error msg ->
      let err_item =
        { Cli_json.code = "project_not_found"; message = msg; details = None }
      in
      let envelope = Cli_json.error_envelope ~command ~errors:[ err_item ] () in
      (Exit_code.Usage_error, envelope, [ msg ])
  | Ok ctx ->
      let env = Native_env.subprocess_env () |> sanitize_compiler_env in
      let skills_dir = ctx.skills_dir in
      let all_findings = ref [] in
      let skill_snippets = ref [] in
      let checked_skills = ref 0 in
      List.iter
        (fun skill ->
          let skill_path =
            Filename.concat (Filename.concat skills_dir skill) "SKILL.md"
          in
          let source = relative_display ~base:ctx.dune_root skill_path in
          if
            not (Sys.file_exists skill_path && not (Sys.is_directory skill_path))
          then
            all_findings :=
              {
                skill;
                source;
                line = 1;
                rule = "missing_skill_file";
                detail = Printf.sprintf "Missing required file %s." skill_path;
              }
              :: !all_findings
          else (
            incr checked_skills;
            let content = read_file_string skill_path in
            let lines = split_lines content in
            (match check_frontmatter ~skill ~source lines with
            | Ok () -> ()
            | Error fs -> all_findings := List.rev_append fs !all_findings);
            let prose_fs = check_prose_and_length ~skill ~source lines in
            all_findings := List.rev_append prose_fs !all_findings;
            match
              extract_ocaml_snippets ~source ~require_check_tag:false ~skill
                content
            with
            | Error fs -> all_findings := List.rev_append fs !all_findings
            | Ok [] ->
                all_findings :=
                  {
                    skill;
                    source;
                    line = 1;
                    rule = "missing_ocaml_snippet";
                    detail =
                      "SKILL.md must include at least one fenced 'ocaml' \
                       example block.";
                  }
                  :: !all_findings
            | Ok snips ->
                skill_snippets := List.rev_append snips !skill_snippets))
        required_skills;
      let skill_snippets_list = List.rev !skill_snippets in
      let doc_snippets = ref [] in
      let checked_doc_files = ref 0 in
      let docs_root_path = resolve_docs_root ~ctx docs_dir in
      let display_docs_root =
        relative_display ~base:ctx.dune_root docs_root_path
      in
      (if check_docs then
         if
           not
             (Sys.file_exists docs_root_path && Sys.is_directory docs_root_path)
         then
           all_findings :=
             {
               skill = display_docs_root;
               source = display_docs_root;
               line = 1;
               rule = "missing_docs_dir";
               detail =
                 Printf.sprintf "Documentation directory does not exist: %s."
                   docs_root_path;
             }
             :: !all_findings
         else
           let md_files =
             collect_markdown_files ~root:docs_root_path [] |> List.rev
           in
           List.iter
             (fun md_path ->
               incr checked_doc_files;
               let source = relative_display ~base:ctx.dune_root md_path in
               let content = read_file_string md_path in
               match
                 extract_ocaml_snippets ~source ~require_check_tag:true
                   ~skill:source content
               with
               | Error fs -> all_findings := List.rev_append fs !all_findings
               | Ok snips -> doc_snippets := List.rev_append snips !doc_snippets)
             md_files);
      let doc_snippets_list = List.rev !doc_snippets in
      let doc_pos_count =
        List.length
          (List.filter (fun s -> not s.expect_compile_fail) doc_snippets_list)
      in
      let doc_cf_count =
        List.length
          (List.filter (fun s -> s.expect_compile_fail) doc_snippets_list)
      in
      if check_docs && !checked_doc_files > 0 then (
        let eff_min_pos =
          match min_doc_snippets with
          | Some n -> n
          | None ->
              if Option.is_some docs_dir then 0
              else default_min_doc_positive_snippets
        in
        let eff_min_cf =
          match min_doc_compile_fail with
          | Some n -> n
          | None ->
              if Option.is_some docs_dir then 0
              else default_min_doc_compile_fail_snippets
        in
        if doc_pos_count < eff_min_pos then
          all_findings :=
            {
              skill = display_docs_root;
              source = display_docs_root;
              line = 1;
              rule = "min_snippets";
              detail =
                Printf.sprintf
                  "Expected at least %d positive 'ocaml check' documentation \
                   snippets, found %d."
                  eff_min_pos doc_pos_count;
            }
            :: !all_findings;
        if doc_cf_count < eff_min_cf then
          all_findings :=
            {
              skill = display_docs_root;
              source = display_docs_root;
              line = 1;
              rule = "min_snippets";
              detail =
                Printf.sprintf
                  "Expected at least %d negative 'ocaml check compile-fail' \
                   documentation snippets, found %d."
                  eff_min_cf doc_cf_count;
            }
            :: !all_findings);
      let all_snippets = skill_snippets_list @ doc_snippets_list in
      (* Vue and React applications do not install the Melange toolchain. *)
      let checks_mlx =
        match ctx.layout with
        | Project_context.Monorepo_starter -> true
        | Project_context.Standalone_app ->
            Sys.file_exists (Filename.concat ctx.dune_root "frontend/dune")
      in
      let mlx_snippets_count =
        if checks_mlx then
          List.length (List.filter (fun s -> s.lang = Mlx) all_snippets)
        else 0
      in
      let tsx_env = resolve_tsx_env ctx in
      let tsx_snippets_count =
        match tsx_env with
        | None -> 0
        | Some _ ->
            List.length (List.filter (fun s -> s.lang = Tsx) all_snippets)
      in
      let include_dirs = resolve_include_dirs ~env ctx in
      let include_args = List.concat_map (fun d -> [ "-I"; d ]) include_dirs in
      let mel_env =
        if mlx_snippets_count > 0 then Some (resolve_melange_env ~env ctx)
        else None
      in
      let tmp_dir =
        Filename.concat
          (Filename.get_temp_dir_name ())
          (Printf.sprintf "camavel-skills-check-%d-%d" (Unix.getpid ())
             (int_of_float (Unix.gettimeofday () *. 1000.0) mod 100_000))
      in
      Unix.mkdir tmp_dir 0o700;
      let compile_fail_verified = ref 0 in
      Fun.protect
        ~finally:(fun () -> try rm_rf tmp_dir with _ -> ())
        (fun () ->
          List.iteri
            (fun idx snip ->
              match
                compile_snippet ~env ~include_args ~mel_env ~tsx_env ~tmp_dir
                  ~idx snip
              with
              | None ->
                  if snip.expect_compile_fail then incr compile_fail_verified
              | Some f -> all_findings := f :: !all_findings)
            all_snippets);
      let findings = List.rev !all_findings in
      let finding_count = List.length findings in
      let display_root = relative_display ~base:ctx.dune_root skills_dir in
      let base_fields =
        [
          ("skillsRoot", `String display_root);
          ("checkedSkills", `Int !checked_skills);
          ("snippetsChecked", `Int (List.length all_snippets));
          ("compiledSnippets", `Int (List.length all_snippets));
          ("mlxSnippetsChecked", `Int mlx_snippets_count);
          ("tsxSnippetsChecked", `Int tsx_snippets_count);
          ("compiledSkillSnippets", `Int (List.length skill_snippets_list));
          ("compileFailVerified", `Int !compile_fail_verified);
        ]
      in
      let doc_fields =
        if check_docs then
          [
            ("docsRoot", `String display_docs_root);
            ("checkedDocFiles", `Int !checked_doc_files);
            ("compiledDocSnippets", `Int (List.length doc_snippets_list));
            ("compiledDocPositiveSnippets", `Int doc_pos_count);
            ("compiledDocCompileFailSnippets", `Int doc_cf_count);
          ]
        else []
      in
      let data =
        `Assoc
          (base_fields @ doc_fields
          @ [
              ("findingCount", `Int finding_count);
              ("findings", `List (List.map finding_to_yojson findings));
            ])
      in
      if finding_count = 0 then
        let envelope = Cli_json.ok_envelope ~command ~data in
        let human =
          if check_docs then
            [
              Printf.sprintf
                "skills:check passed (%d skills, %d skill snippets, %d doc \
                 files, %d doc snippets [%d positive, %d compile-fail], 0 \
                 findings)"
                !checked_skills
                (List.length skill_snippets_list)
                !checked_doc_files
                (List.length doc_snippets_list)
                doc_pos_count doc_cf_count;
            ]
          else
            [
              Printf.sprintf
                "skills:check passed (%d skills, %d OCaml snippets compiled, 0 \
                 findings) in %s"
                !checked_skills
                (List.length skill_snippets_list)
                display_root;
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
                  Printf.sprintf "%s:%d [%s]: %s" f.source f.line f.rule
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
  let synopsis =
    "Compile-check bundled Camavel skill and documentation snippets."
  in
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
  let include_docs_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "include-docs" ]
          ~doc:
            "Also typecheck 'ocaml check' and 'ocaml check compile-fail' \
             snippets across docs/.")
  in
  let docs_dir_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "docs-dir" ] ~docv:"DIR"
          ~doc:
            "Documentation directory override (implies --include-docs; \
             defaults to <dune_root>/docs).")
  in
  let min_doc_snippets_arg =
    Cmdliner.Arg.(
      value
      & opt (some int) None
      & info [ "min-doc-snippets" ] ~docv:"N"
          ~doc:"Minimum required positive 'ocaml check' blocks in docs.")
  in
  let min_doc_cf_arg =
    Cmdliner.Arg.(
      value
      & opt (some int) None
      & info [ "min-doc-compile-fail" ] ~docv:"N"
          ~doc:"Minimum required 'ocaml check compile-fail' blocks in docs.")
  in
  let action json root_override include_docs docs_dir min_doc_snippets
      min_doc_compile_fail =
    run_skills_check ?root_override ~include_docs ?docs_dir ?min_doc_snippets
      ?min_doc_compile_fail ~json ()
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ root_arg $ include_docs_flag $ docs_dir_arg
        $ min_doc_snippets_arg $ min_doc_cf_arg)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }
