type check_status = Pass | Warn | Fail

type check_result = {
  id : string;
  label : string;
  required : bool;
  status : check_status;
  detected : string option;
  expected : string;
  remediation : string option;
}

type probe_runner = {
  which : string -> string option;
  capture_line : string -> string list -> string option;
  is_macos : bool;
  native_resolution : Native_env.resolution;
  stublibs_dir : string option;
  file_exists : string -> bool;
}

let status_to_string = function
  | Pass -> "pass"
  | Warn -> "warn"
  | Fail -> "fail"

let is_executable path =
  try
    let st = Unix.stat path in
    st.st_kind = Unix.S_REG && st.st_perm land 0o111 <> 0
  with _ -> false

let env_var_from_array env key =
  let prefix = key ^ "=" in
  let plen = String.length prefix in
  let len = Array.length env in
  let rec loop i =
    if i >= len then None
    else
      let item = env.(i) in
      if String.length item >= plen && String.sub item 0 plen = prefix then
        Some (String.sub item plen (String.length item - plen))
      else loop (i + 1)
  in
  loop 0

let which_in_env env cmd =
  if String.contains cmd '/' then if is_executable cmd then Some cmd else None
  else
    let path_str = Option.value ~default:"" (env_var_from_array env "PATH") in
    let dirs =
      String.split_on_char ':' path_str |> List.filter (fun d -> d <> "")
    in
    List.find_map
      (fun dir ->
        let cand = Filename.concat dir cmd in
        if is_executable cand then Some cand else None)
      dirs

let capture_first_line_in_env env prog args =
  match which_in_env env prog with
  | None -> None
  | Some resolved -> (
      try
        let ic_out, oc_in, ic_err =
          Unix.open_process_args_full resolved
            (Array.of_list (resolved :: args))
            env
        in
        close_out oc_in;
        let line_out =
          try Some (String.trim (input_line ic_out)) with End_of_file -> None
        in
        let line_err =
          try Some (String.trim (input_line ic_err)) with End_of_file -> None
        in
        let status = Unix.close_process_full (ic_out, oc_in, ic_err) in
        match status with
        | Unix.WEXITED 0 -> (
            match line_out with Some s when s <> "" -> Some s | _ -> line_err)
        | _ -> None
      with _ -> None)

let default_probe_runner () =
  let is_macos =
    Sys.file_exists "/System/Library/CoreServices/SystemVersion.plist"
  in
  let native_resolution = Native_env.detect ~is_macos () in
  let env = Native_env.subprocess_env () in
  let which cmd = which_in_env env cmd in
  let capture_line prog args = capture_first_line_in_env env prog args in
  let stublibs_dir =
    match Sys.getenv_opt "OPAM_SWITCH_PREFIX" with
    | Some prefix when String.length (String.trim prefix) > 0 ->
        let cand = Filename.concat (String.trim prefix) "lib/stublibs" in
        if Sys.file_exists cand then Some cand else None
    | _ -> (
        match capture_line "opam" [ "var"; "stublibs" ] with
        | Some d when d <> "" && Sys.file_exists d -> Some d
        | _ -> None)
  in
  {
    which;
    capture_line;
    is_macos;
    native_resolution;
    stublibs_dir;
    file_exists = Sys.file_exists;
  }

let extract_semver raw =
  let len = String.length raw in
  let is_digit c = c >= '0' && c <= '9' in
  let rec find_start i =
    if i >= len then None
    else if is_digit raw.[i] then Some i
    else find_start (i + 1)
  in
  match find_start 0 with
  | None -> None
  | Some start -> (
      let j = ref start in
      while !j < len && (is_digit raw.[!j] || raw.[!j] = '.') do
        incr j
      done;
      let token = String.sub raw start (!j - start) in
      let parts =
        String.split_on_char '.' token |> List.filter_map int_of_string_opt
      in
      match parts with
      | maj :: min :: patch :: _ -> Some (maj, min, patch, token)
      | [ maj; min ] -> Some (maj, min, 0, token)
      | _ -> None)

let compare_ver (a1, b1, c1) (a2, b2, c2) =
  match Int.compare a1 a2 with
  | 0 -> ( match Int.compare b1 b2 with 0 -> Int.compare c1 c2 | n -> n)
  | n -> n

let check_ocaml (r : probe_runner) : check_result =
  let expected = ">= 5.5.0 < 5.6.0" in
  match r.capture_line "ocamlc" [ "-version" ] with
  | None ->
      {
        id = "ocaml_compiler";
        label = "OCaml compiler";
        required = true;
        status = Fail;
        detected = None;
        expected;
        remediation =
          Some
            "Install OCaml 5.5.2 via opam (e.g. 'opam switch create . \
             ocaml-base-compiler.5.5.2').";
      }
  | Some raw -> (
      match extract_semver raw with
      | Some (maj, min, _patch, tok) when maj = 5 && min = 5 ->
          {
            id = "ocaml_compiler";
            label = "OCaml compiler";
            required = true;
            status = Pass;
            detected = Some tok;
            expected;
            remediation = None;
          }
      | _ ->
          {
            id = "ocaml_compiler";
            label = "OCaml compiler";
            required = true;
            status = Fail;
            detected = Some raw;
            expected;
            remediation =
              Some
                "Switch to OCaml 5.5.x (pinned target: ocaml-base-compiler \
                 5.5.2).";
          })

let check_dune (r : probe_runner) : check_result =
  let expected = ">= 3.25.0 < 3.26.0" in
  match r.capture_line "dune" [ "--version" ] with
  | None ->
      {
        id = "dune";
        label = "Dune build system";
        required = true;
        status = Fail;
        detected = None;
        expected;
        remediation = Some "Install Dune 3.25.0 via 'opam install dune.3.25.0'.";
      }
  | Some raw -> (
      match extract_semver raw with
      | Some (maj, min, _patch, tok) when maj = 3 && min = 25 ->
          {
            id = "dune";
            label = "Dune build system";
            required = true;
            status = Pass;
            detected = Some tok;
            expected;
            remediation = None;
          }
      | _ ->
          {
            id = "dune";
            label = "Dune build system";
            required = true;
            status = Fail;
            detected = Some raw;
            expected;
            remediation =
              Some
                "Switch to Dune 3.25.x (pinned target: dune 3.25.0) via 'opam \
                 install dune.3.25.0'.";
          })

let check_ocamlformat (r : probe_runner) : check_result =
  let expected = "0.30.0" in
  match r.capture_line "ocamlformat" [ "--version" ] with
  | None ->
      {
        id = "ocamlformat";
        label = "OCamlFormat";
        required = true;
        status = Fail;
        detected = None;
        expected;
        remediation =
          Some
            "Install ocamlformat 0.30.0 via 'opam install ocamlformat.0.30.0'.";
      }
  | Some raw -> (
      match extract_semver raw with
      | Some (0, 30, 0, tok) ->
          {
            id = "ocamlformat";
            label = "OCamlFormat";
            required = true;
            status = Pass;
            detected = Some tok;
            expected;
            remediation = None;
          }
      | _ ->
          {
            id = "ocamlformat";
            label = "OCamlFormat";
            required = true;
            status = Fail;
            detected = Some raw;
            expected;
            remediation =
              Some "Install exact ocamlformat 0.30.0 to match .ocamlformat.";
          })

let check_ocamllsp (r : probe_runner) : check_result =
  let expected = ">= 1.28.0" in
  match r.capture_line "ocamllsp" [ "--version" ] with
  | None ->
      {
        id = "ocamllsp";
        label = "OCaml LSP server";
        required = false;
        status = Warn;
        detected = None;
        expected;
        remediation =
          Some "Optional: install with 'opam install ocaml-lsp-server'.";
      }
  | Some raw ->
      let detected =
        match extract_semver raw with Some (_, _, _, tok) -> tok | None -> raw
      in
      {
        id = "ocamllsp";
        label = "OCaml LSP server";
        required = false;
        status = Pass;
        detected = Some detected;
        expected;
        remediation = None;
      }

let check_utop (r : probe_runner) : check_result =
  let expected = ">= 2.16.0" in
  match r.capture_line "utop" [ "-version" ] with
  | None ->
      {
        id = "utop";
        label = "utop REPL";
        required = false;
        status = Warn;
        detected = None;
        expected;
        remediation =
          Some "Optional for camavel tinker: install with 'opam install utop'.";
      }
  | Some raw ->
      let detected =
        match extract_semver raw with Some (_, _, _, tok) -> tok | None -> raw
      in
      {
        id = "utop";
        label = "utop REPL";
        required = false;
        status = Pass;
        detected = Some detected;
        expected;
        remediation = None;
      }

let check_node_and_npm (r : probe_runner) : check_result =
  let expected = ">= 22.0.0" in
  match
    (r.capture_line "node" [ "--version" ], r.capture_line "npm" [ "--version" ])
  with
  | Some node_raw, Some _npm_raw -> (
      match extract_semver node_raw with
      | Some (maj, min, patch, _tok)
        when compare_ver (maj, min, patch) (22, 0, 0) >= 0 ->
          {
            id = "node_and_npm";
            label = "Node.js and npm";
            required = true;
            status = Pass;
            detected = Some node_raw;
            expected;
            remediation = None;
          }
      | _ ->
          {
            id = "node_and_npm";
            label = "Node.js and npm";
            required = true;
            status = Fail;
            detected = Some node_raw;
            expected;
            remediation = Some "Install Node.js >= 22.0.0 and npm.";
          })
  | _ ->
      {
        id = "node_and_npm";
        label = "Node.js and npm";
        required = true;
        status = Fail;
        detected = None;
        expected;
        remediation =
          Some "Install Node.js >= 22.0.0 and npm for Vite and Vue 3 builds.";
      }

let check_sqlite3 (r : probe_runner) : check_result =
  let expected = ">= 3.35.0" in
  match r.capture_line "sqlite3" [ "--version" ] with
  | None ->
      {
        id = "sqlite3";
        label = "SQLite 3 CLI and C library";
        required = true;
        status = Fail;
        detected = None;
        expected;
        remediation =
          Some
            (if r.is_macos then "Install SQLite 3 via 'brew install sqlite'."
             else "Install sqlite3 and libsqlite3-dev via your package manager.");
      }
  | Some raw -> (
      match extract_semver raw with
      | Some (maj, min, patch, tok)
        when compare_ver (maj, min, patch) (3, 35, 0) >= 0 ->
          {
            id = "sqlite3";
            label = "SQLite 3 CLI and C library";
            required = true;
            status = Pass;
            detected = Some tok;
            expected;
            remediation = None;
          }
      | _ ->
          {
            id = "sqlite3";
            label = "SQLite 3 CLI and C library";
            required = true;
            status = Fail;
            detected = Some raw;
            expected;
            remediation =
              Some
                (if r.is_macos then
                   "Upgrade SQLite 3 to >= 3.35.0 via 'brew install sqlite' \
                    (required for atomic UPDATE ... RETURNING)."
                 else
                   "Upgrade sqlite3 and libsqlite3-dev to >= 3.35.0 via your \
                    package manager (required for atomic UPDATE ... \
                    RETURNING).");
          })

let check_postgres_client ~require_postgres (r : probe_runner) : check_result =
  let expected =
    if require_postgres then ">= 16.0 (required)"
    else ">= 16.0 (optional for SQLite starter)"
  in
  let fail_status = if require_postgres then Fail else Warn in
  let remediation =
    if r.is_macos then
      "Install PostgreSQL client headers via 'brew install libpq' (and add \
       /opt/homebrew/opt/libpq/bin to PATH)."
    else "Install postgresql-client and libpq-dev."
  in
  match r.capture_line "psql" [ "--version" ] with
  | None ->
      {
        id = "postgres_client";
        label = "PostgreSQL client (psql / libpq)";
        required = require_postgres;
        status = fail_status;
        detected = None;
        expected;
        remediation = Some remediation;
      }
  | Some raw -> (
      match extract_semver raw with
      | Some (maj, _min, _patch, tok) when maj >= 16 ->
          {
            id = "postgres_client";
            label = "PostgreSQL client (psql / libpq)";
            required = require_postgres;
            status = Pass;
            detected = Some tok;
            expected;
            remediation = None;
          }
      | _ ->
          {
            id = "postgres_client";
            label = "PostgreSQL client (psql / libpq)";
            required = require_postgres;
            status = fail_status;
            detected = Some raw;
            expected;
            remediation = Some remediation;
          })

let core_stublibs =
  [
    "dllsqlite3_stubs.so";
    "dllpostgresql_stubs.so";
    "dllctypes_foreign_stubs.so";
  ]

let check_native_c_env (r : probe_runner) : check_result =
  let expected = "all core C stublibs resolvable" in
  let rem =
    if r.is_macos then
      "Run 'brew install libffi sqlite libpq argon2' and reinstall opam \
       database/crypto packages inside your switch."
    else
      "Ensure libffi, libsqlite3, libpq, and libargon2 development libraries \
       are installed and opam stublibs are built."
  in
  match r.stublibs_dir with
  | None ->
      {
        id = "native_c_env";
        label = "C stublibs and Homebrew library paths";
        required = true;
        status = Fail;
        detected = None;
        expected;
        remediation = Some rem;
      }
  | Some dir ->
      let present, missing =
        List.partition
          (fun lib -> r.file_exists (Filename.concat dir lib))
          core_stublibs
      in
      if missing = [] then
        {
          id = "native_c_env";
          label = "C stublibs and Homebrew library paths";
          required = true;
          status = Pass;
          detected = Some (String.concat ", " present);
          expected;
          remediation = None;
        }
      else
        {
          id = "native_c_env";
          label = "C stublibs and Homebrew library paths";
          required = true;
          status = Fail;
          detected =
            Some
              (Printf.sprintf "missing: %s (in %s)"
                 (String.concat ", " missing)
                 dir);
          expected;
          remediation = Some rem;
        }

let check_to_yojson (c : check_result) : Yojson.Safe.t =
  `Assoc
    [
      ("id", `String c.id);
      ("label", `String c.label);
      ("required", `Bool c.required);
      ("status", `String (status_to_string c.status));
      ("detected", match c.detected with Some s -> `String s | None -> `Null);
      ("expected", `String c.expected);
      ( "remediation",
        match c.remediation with Some s -> `String s | None -> `Null );
    ]

let check_melange_compiler ~require_melange (r : probe_runner) : check_result =
  let expected = "7.0.1-55" in
  let fail_status = if require_melange then Fail else Warn in
  let remediation =
    "Install Melange 7.0.1-55 via 'opam install melange.7.0.1-55'."
  in
  match r.capture_line "melc" [ "--version" ] with
  | None ->
      {
        id = "melange_compiler";
        label = "Melange compiler (melc)";
        required = require_melange;
        status = fail_status;
        detected = None;
        expected;
        remediation = Some remediation;
      }
  | Some raw ->
      let has_pin =
        let needle = "7.0.1" in
        let nlen = String.length needle in
        let rlen = String.length raw in
        let rec scan i =
          if i + nlen > rlen then false
          else if String.sub raw i nlen = needle then true
          else scan (i + 1)
        in
        scan 0
      in
      if has_pin then
        {
          id = "melange_compiler";
          label = "Melange compiler (melc)";
          required = require_melange;
          status = Pass;
          detected = Some raw;
          expected;
          remediation = None;
        }
      else
        {
          id = "melange_compiler";
          label = "Melange compiler (melc)";
          required = require_melange;
          status = fail_status;
          detected = Some raw;
          expected;
          remediation = Some remediation;
        }

let check_mlx_react_ppx ~require_melange (r : probe_runner) : check_result =
  let expected = "mlx-pp and reason-react-ppx" in
  let fail_status = if require_melange then Fail else Warn in
  let remediation =
    "Install mlx and reason-react-ppx via 'opam install mlx reason-react \
     reason-react-ppx'."
  in
  let mlx_opt = r.which "mlx-pp" in
  let ppx_opt = r.capture_line "ocamlfind" [ "query"; "reason-react-ppx" ] in
  match (mlx_opt, ppx_opt) with
  | Some mlx_path, Some ppx_dir when String.length (String.trim ppx_dir) > 0 ->
      {
        id = "mlx_react_ppx";
        label = "MLX dialect and reason-react-ppx";
        required = require_melange;
        status = Pass;
        detected =
          Some (Printf.sprintf "mlx-pp (%s), reason-react-ppx" mlx_path);
        expected;
        remediation = None;
      }
  | _ ->
      let missing =
        (if Option.is_none mlx_opt then [ "mlx-pp" ] else [])
        @ if Option.is_none ppx_opt then [ "reason-react-ppx" ] else []
      in
      {
        id = "mlx_react_ppx";
        label = "MLX dialect and reason-react-ppx";
        required = require_melange;
        status = fail_status;
        detected = Some ("missing: " ^ String.concat ", " missing);
        expected;
        remediation = Some remediation;
      }

let check_typescript_compiler (r : probe_runner) : check_result =
  let expected = ">= 5.9.0" in
  let local_candidates =
    let from_ctx =
      match Project_context.detect () with
      | Ok ctx -> [ Filename.concat ctx.app_root "node_modules/.bin/tsc" ]
      | Error _ -> []
    in
    from_ctx
    @ [
        "node_modules/.bin/tsc";
        "starter-react/node_modules/.bin/tsc";
        "starter/node_modules/.bin/tsc";
      ]
  in
  let detected_raw =
    match
      List.find_map
        (fun cand ->
          if r.file_exists cand then r.capture_line cand [ "--version" ]
          else None)
        local_candidates
    with
    | Some _ as v -> v
    | None -> r.capture_line "tsc" [ "--version" ]
  in
  match detected_raw with
  | None ->
      {
        id = "typescript_compiler";
        label = "TypeScript compiler (tsc)";
        required = false;
        status = Warn;
        detected = None;
        expected;
        remediation =
          Some
            "Run 'npm install' to install TypeScript >= 5.9.0 (pinned: 5.9.3).";
      }
  | Some raw -> (
      match extract_semver raw with
      | Some (maj, min, patch, tok)
        when compare_ver (maj, min, patch) (5, 9, 0) >= 0 ->
          {
            id = "typescript_compiler";
            label = "TypeScript compiler (tsc)";
            required = false;
            status = Pass;
            detected = Some tok;
            expected;
            remediation = None;
          }
      | _ ->
          {
            id = "typescript_compiler";
            label = "TypeScript compiler (tsc)";
            required = false;
            status = Warn;
            detected = Some raw;
            expected;
            remediation = Some "Upgrade TypeScript to >= 5.9.0 (pinned: 5.9.3).";
          })

let evaluate_for_project ~require_melange ~runner ~require_postgres =
  let command = "doctor" in
  let checks =
    [
      check_ocaml runner;
      check_dune runner;
      check_ocamlformat runner;
      check_ocamllsp runner;
      check_utop runner;
      check_node_and_npm runner;
      check_sqlite3 runner;
      check_postgres_client ~require_postgres runner;
      check_native_c_env runner;
      check_melange_compiler ~require_melange runner;
      check_mlx_react_ppx ~require_melange runner;
      check_typescript_compiler runner;
    ]
  in
  let passed = List.length (List.filter (fun c -> c.status = Pass) checks) in
  let warnings = List.length (List.filter (fun c -> c.status = Warn) checks) in
  let failed = List.length (List.filter (fun c -> c.status = Fail) checks) in
  let native_env_json =
    `Assoc
      [
        ( "libraryDirs",
          `List
            (List.map
               (fun s -> `String s)
               runner.native_resolution.library_dirs) );
        ( "pkgconfigDirs",
          `List
            (List.map
               (fun s -> `String s)
               runner.native_resolution.pkgconfig_dirs) );
        ( "binDirs",
          `List
            (List.map (fun s -> `String s) runner.native_resolution.bin_dirs) );
      ]
  in
  let data =
    `Assoc
      [
        ("platform", `String (if runner.is_macos then "macos" else "unix"));
        ("requirePostgres", `Bool require_postgres);
        ("nativeEnv", native_env_json);
        ( "summary",
          `Assoc
            [
              ("passed", `Int passed);
              ("warnings", `Int warnings);
              ("failed", `Int failed);
            ] );
        ("checks", `List (List.map check_to_yojson checks));
      ]
  in
  let human_lines =
    Printf.sprintf "camavel doctor: passed=%d warnings=%d failed=%d" passed
      warnings failed
    :: List.map
         (fun (c : check_result) ->
           let det = Option.value ~default:"missing" c.detected in
           let rem =
             match c.remediation with
             | Some r when c.status <> Pass -> " -> " ^ r
             | _ -> ""
           in
           Printf.sprintf "  [%s] %s: %s (expected %s)%s"
             (String.uppercase_ascii (status_to_string c.status))
             c.label det c.expected rem)
         checks
  in
  if failed = 0 then
    (Exit_code.Ok, Cli_json.ok_envelope ~command ~data, human_lines)
  else
    let errors =
      checks
      |> List.filter (fun c -> c.status = Fail)
      |> List.map (fun (c : check_result) ->
          let msg =
            match c.remediation with
            | Some r -> Printf.sprintf "%s failed: %s" c.label r
            | None ->
                Printf.sprintf "%s failed (expected %s)." c.label c.expected
          in
          {
            Cli_json.code = "doctor_check_failed";
            message = msg;
            details = Some (check_to_yojson c);
          })
    in
    let envelope = Cli_json.error_envelope ~command ~data ~errors () in
    (Exit_code.Validation_failed, envelope, human_lines)

let evaluate ~runner ~require_postgres =
  evaluate_for_project ~require_melange:false ~runner ~require_postgres

let subcommand : Subcommand_registry.entry =
  let name = "doctor" in
  let synopsis =
    "Verify local toolchain, native library paths, and runtime prerequisites."
  in
  let json_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "json" ]
          ~doc:"Emit deterministic schemaVersion 1 JSON on stdout.")
  in
  let require_pg_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "require-postgres" ]
          ~doc:
            "Treat missing or outdated psql/libpq as a required failure (exit \
             1).")
  in
  let action _json require_postgres =
    let require_melange =
      match Project_context.detect () with
      | Ok ctx -> ctx.frontend = Project_context.Melange_react
      | Error _ -> false
    in
    let runner = default_probe_runner () in
    evaluate_for_project ~require_melange ~runner ~require_postgres
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(const action $ json_flag $ require_pg_flag)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }
