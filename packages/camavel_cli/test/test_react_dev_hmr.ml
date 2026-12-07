(* MIT License. Live integration test proving camavel dev in a React_ts project
   defaults Vite to port 18352, emits frontend="react-ts" in supervisor_started,
   propagates CAMAVEL_VITE_ORIGIN to the OCaml worker, serves /@react-refresh
   before /@vite/client in dev HTML, and performs zero-drop backend swaps. *)

let find_repo_root () =
  let rec walk dir =
    if
      Sys.file_exists (Filename.concat dir "dune-project")
      && Sys.file_exists (Filename.concat dir "packages/camavel")
    then dir
    else
      let parent = Filename.dirname dir in
      if String.equal parent dir then failwith "Could not find repository root"
      else walk parent
  in
  walk (Sys.getcwd ())

let rec rm_rf path =
  if Sys.file_exists path then
    let st = Unix.lstat path in
    match st.st_kind with
    | Unix.S_DIR ->
        Array.iter (fun f -> rm_rf (Filename.concat path f)) (Sys.readdir path);
        Unix.rmdir path
    | _ -> Unix.unlink path

let find_free_port () =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> try Unix.close sock with _ -> ())
    (fun () ->
      Unix.setsockopt sock Unix.SO_REUSEADDR true;
      Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
      match Unix.getsockname sock with
      | Unix.ADDR_INET (_, port) -> port
      | _ -> failwith "Unexpected sockaddr")

let is_port_free port =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> try Unix.close sock with _ -> ())
    (fun () ->
      Unix.setsockopt sock Unix.SO_REUSEADDR true;
      try
        Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
        true
      with Unix.Unix_error _ -> false)

let run_checked prog argv =
  let pid = Unix.create_process prog argv Unix.stdin Unix.stdout Unix.stderr in
  match snd (Unix.waitpid [] pid) with
  | Unix.WEXITED 0 -> ()
  | Unix.WEXITED c -> failwith (Printf.sprintf "%s exited with %d" prog c)
  | Unix.WSIGNALED s -> failwith (Printf.sprintf "%s signaled %d" prog s)
  | Unix.WSTOPPED s -> failwith (Printf.sprintf "%s stopped %d" prog s)

let http_get ~port ~path =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> try Unix.close sock with _ -> ())
    (fun () ->
      Unix.connect sock (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
      let req =
        Printf.sprintf
          "GET %s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nConnection: close\r\n\r\n"
          path port
      in
      let rec write_all off =
        if off < String.length req then
          let n = Unix.write_substring sock req off (String.length req - off) in
          write_all (off + n)
      in
      write_all 0;
      let buf = Buffer.create 1024 in
      let chunk = Bytes.create 2048 in
      let rec read_all () =
        let n = Unix.read sock chunk 0 2048 in
        if n > 0 then (
          Buffer.add_subbytes buf chunk 0 n;
          read_all ())
      in
      read_all ();
      Buffer.contents buf)

let extract_header resp name =
  let lines = String.split_on_char '\n' resp in
  let low_target = String.lowercase_ascii name ^ ":" in
  List.find_map
    (fun line ->
      let trimmed = String.trim line in
      if String.starts_with ~prefix:low_target (String.lowercase_ascii trimmed)
      then
        let v =
          String.sub trimmed (String.length low_target)
            (String.length trimmed - String.length low_target)
          |> String.trim
        in
        Some v
      else None)
    lines

let find_substring_index ~haystack ~needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec loop i =
    if i + nlen > hlen then None
    else if String.sub haystack i nlen = needle then Some i
    else loop (i + 1)
  in
  if nlen = 0 then Some 0 else loop 0

let read_file path = In_channel.with_open_bin path In_channel.input_all

let write_file path content =
  Out_channel.with_open_bin path (fun oc -> output_string oc content)

let replace_once ~pattern ~replacement text =
  let plen = String.length pattern in
  let tlen = String.length text in
  let rec scan i =
    if i + plen > tlen then failwith ("Pattern not found: " ^ pattern)
    else if String.sub text i plen = pattern then
      String.sub text 0 i ^ replacement
      ^ String.sub text (i + plen) (tlen - i - plen)
    else scan (i + 1)
  in
  scan 0

let wait_for_event ~events_log ~timeout_s pred =
  let deadline = Unix.gettimeofday () +. timeout_s in
  let rec loop () =
    let lines =
      if Sys.file_exists events_log then
        read_file events_log |> String.split_on_char '\n'
        |> List.filter_map (fun l ->
            let t = String.trim l in
            if String.length t > 0 && t.[0] = '{' then
              try Some (Yojson.Safe.from_string t) with _ -> None
            else None)
      else []
    in
    match List.find_opt pred lines with
    | Some ev -> ev
    | None ->
        if Unix.gettimeofday () >= deadline then (
          prerr_endline "Timed out waiting for event. Current log:";
          if Sys.file_exists events_log then
            prerr_endline (read_file events_log);
          failwith "Timed out waiting for dev supervisor event")
        else (
          Unix.sleepf 0.1;
          loop ())
  in
  loop ()

let event_name json =
  try Yojson.Safe.Util.(member "event" json |> to_string) with _ -> ""

let () =
  let repo_root = find_repo_root () in
  let camavel_bin =
    Filename.concat repo_root "_build/default/packages/camavel_cli/bin/main.exe"
  in
  if not (Sys.file_exists camavel_bin) then
    failwith ("Missing built camavel binary at " ^ camavel_bin);
  let starter_react_nm =
    Filename.concat repo_root "starter-react/node_modules"
  in
  if not (Sys.file_exists starter_react_nm) then
    failwith
      ("Missing starter-react/node_modules (run npm --prefix starter-react \
        ci): " ^ starter_react_nm);
  let tmp_root =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel-react-dev-%d" (Unix.getpid ()))
  in
  let app_dir = Filename.concat tmp_root "react-hmr-demo" in
  let events_log = Filename.concat tmp_root "dev-events.ndjson" in
  if Sys.file_exists tmp_root then rm_rf tmp_root;
  Unix.mkdir tmp_root 0o755;
  Fun.protect
    ~finally:(fun () -> try rm_rf tmp_root with _ -> ())
    (fun () ->
      (* 1. Scaffold standalone React project vendoring local framework *)
      run_checked camavel_bin
        [|
          camavel_bin;
          "new";
          app_dir;
          "--react";
          "--db";
          "sqlite";
          "--framework-path";
          repo_root;
          "--json";
        |];
      (* Symlink node_modules from starter-react so Vite starts instantly offline *)
      Unix.symlink starter_react_nm (Filename.concat app_dir "node_modules");
      (* 2. Migrate SQLite database *)
      let orig_cwd = Sys.getcwd () in
      Sys.chdir app_dir;
      Fun.protect
        ~finally:(fun () -> Sys.chdir orig_cwd)
        (fun () ->
          run_checked camavel_bin [| camavel_bin; "migrate"; "--json" |]);
      (* 3. Start camavel dev using default Vite port 18352 when free *)
      let port = find_free_port () in
      let use_default_vite_port = is_port_free 18352 in
      let expected_vite_port =
        if use_default_vite_port then 18352 else find_free_port ()
      in
      let dev_args =
        [
          camavel_bin;
          "dev";
          "--root";
          app_dir;
          "--host";
          "127.0.0.1";
          "--port";
          string_of_int port;
          "--json-events";
        ]
        @
        if use_default_vite_port then []
        else [ "--vite-port"; string_of_int expected_vite_port ]
      in
      let log_fd =
        Unix.openfile events_log
          [ Unix.O_CREAT; Unix.O_WRONLY; Unix.O_TRUNC ]
          0o644
      in
      let dev_null = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0o600 in
      let dev_pid =
        Unix.create_process camavel_bin (Array.of_list dev_args) dev_null
          dev_null log_fd
      in
      Unix.close log_fd;
      Unix.close dev_null;
      Fun.protect
        ~finally:(fun () ->
          (try Unix.kill dev_pid Sys.sigterm with _ -> ());
          let deadline = Unix.gettimeofday () +. 10.0 in
          let rec reap () =
            match Unix.waitpid [ Unix.WNOHANG ] dev_pid with
            | 0, _ ->
                if Unix.gettimeofday () >= deadline then (
                  (try Unix.kill dev_pid Sys.sigkill with _ -> ());
                  ignore (Unix.waitpid [] dev_pid))
                else (
                  Unix.sleepf 0.1;
                  reap ())
            | _ -> ()
          in
          reap ())
        (fun () ->
          let started =
            wait_for_event ~events_log ~timeout_s:30.0 (fun ev ->
                String.equal (event_name ev) "supervisor_started")
          in
          let open Yojson.Safe.Util in
          let fe = member "frontend" started |> to_string in
          if not (String.equal fe "react-ts") then
            failwith ("Expected frontend=react-ts, got: " ^ fe);
          let vp = member "vitePort" started |> to_int in
          if vp <> expected_vite_port then
            failwith
              (Printf.sprintf "Expected vitePort=%d, got %d" expected_vite_port
                 vp);
          let extra =
            member "extraWatchTargets" started |> to_list |> List.map to_string
          in
          if extra <> [] then
            failwith "Expected empty extraWatchTargets for react-ts project";

          (* Wait for initial worker_ready generation 1 *)
          ignore
            (wait_for_event ~events_log ~timeout_s:180.0 (fun ev ->
                 String.equal (event_name ev) "worker_ready"
                 && member "generation" ev |> to_int = 1));
          let r1 = http_get ~port ~path:"/healthz" in
          if not (String.starts_with ~prefix:"HTTP/1.1 200" r1) then
            failwith ("Expected 200 on gen 1 /healthz, got: " ^ r1);
          if extract_header r1 "X-Camavel-Gen" <> Some "1" then
            failwith "Expected X-Camavel-Gen: 1 on initial worker";

          (* 4. Verify CAMAVEL_VITE_ORIGIN propagation and /@react-refresh before /@vite/client *)
          let login_html = http_get ~port ~path:"/login" in
          if not (String.starts_with ~prefix:"HTTP/1.1 200" login_html) then
            failwith ("Expected 200 on GET /login, got: " ^ login_html);
          let expected_origin =
            Printf.sprintf "http://127.0.0.1:%d" expected_vite_port
          in
          let refresh_needle = expected_origin ^ "/@react-refresh" in
          let client_needle = expected_origin ^ "/@vite/client" in
          let entry_needle = expected_origin ^ "/resources/js/app.tsx" in
          let idx_refresh =
            match
              find_substring_index ~haystack:login_html ~needle:refresh_needle
            with
            | Some i -> i
            | None ->
                failwith
                  ("Dev HTML missing " ^ refresh_needle ^ ":\n" ^ login_html)
          in
          let idx_client =
            match
              find_substring_index ~haystack:login_html ~needle:client_needle
            with
            | Some i -> i
            | None ->
                failwith
                  ("Dev HTML missing " ^ client_needle ^ ":\n" ^ login_html)
          in
          if idx_refresh >= idx_client then
            failwith
              "Expected /@react-refresh preamble before /@vite/client in dev \
               HTML";
          if
            Option.is_none
              (find_substring_index ~haystack:login_html ~needle:entry_needle)
          then failwith ("Dev HTML missing entry module " ^ entry_needle);

          (* 5. Edit backend controller -> zero-drop worker swap to generation 2 *)
          let posts_ctrl =
            Filename.concat app_dir "app/http/controllers/posts.ml"
          in
          let orig_ctrl = read_file posts_ctrl in
          let edited_ctrl =
            replace_once ~pattern:"let dev_revision = \"1\""
              ~replacement:"let dev_revision = \"2\"" orig_ctrl
          in
          write_file posts_ctrl edited_ctrl;
          ignore
            (wait_for_event ~events_log ~timeout_s:60.0 (fun ev ->
                 String.equal (event_name ev) "worker_ready"
                 && member "generation" ev |> to_int = 2));
          let r2 = http_get ~port ~path:"/healthz" in
          if not (String.starts_with ~prefix:"HTTP/1.1 200" r2) then
            failwith ("Expected 200 on gen 2 /healthz, got: " ^ r2);
          if extract_header r2 "X-Camavel-Gen" <> Some "2" then
            failwith "Expected X-Camavel-Gen: 2 after backend controller edit";
          Printf.printf
            "test_react_dev_hmr: PASS (frontend=react-ts, vitePort=%d, \
             /@react-refresh preamble before /@vite/client, zero-drop swap to \
             gen 2)\n\
             %!"
            expected_vite_port))
