module Fd_import = App.Framework.Fd_import
module Dev_supervisor = App.Framework.Dev_supervisor

let with_temp_env var value_opt f =
  let prev = Sys.getenv_opt var in
  let restore () =
    match prev with
    | Some v -> Unix.putenv var v
    | None -> Unix.putenv var ""
  in
  (match value_opt with
   | Some v -> Unix.putenv var v
   | None -> Unix.putenv var "");
  Fun.protect ~finally:restore f

let test_fd_import_unset () =
  with_temp_env "TEST_LISTEN_FD_06" None (fun () ->
    match Fd_import.listening_socket_from_env "TEST_LISTEN_FD_06" with
    | Ok None -> ()
    | _ -> Alcotest.fail "Expected Ok None when env var is empty")

let test_fd_import_invalid_string () =
  with_temp_env "TEST_LISTEN_FD_06" (Some "not-an-int") (fun () ->
    match Fd_import.listening_socket_from_env "TEST_LISTEN_FD_06" with
    | Error (Fd_import.Invalid_env_value _) -> ()
    | _ -> Alcotest.fail "Expected Invalid_env_value")

let test_fd_import_pipe_is_not_socket () =
  let r, w = Unix.pipe ~cloexec:true () in
  Fun.protect
    ~finally:(fun () ->
      (try Unix.close r with _ -> ());
      (try Unix.close w with _ -> ()))
    (fun () ->
      let fd_int : int = Obj.magic r in
      with_temp_env "TEST_LISTEN_FD_06" (Some (string_of_int fd_int)) (fun () ->
        match Fd_import.listening_socket_from_env "TEST_LISTEN_FD_06" with
        | Error (Fd_import.Not_a_socket _) -> ()
        | _ -> Alcotest.fail "Expected Not_a_socket for a pipe descriptor"))

let test_fd_import_valid_socket_and_ready_pipe () =
  let sock = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt sock Unix.SO_REUSEADDR true;
  Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen sock 8;
  let pipe_r, pipe_w = Unix.pipe ~cloexec:true () in
  Fun.protect
    ~finally:(fun () ->
      (try Unix.close sock with _ -> ());
      (try Unix.close pipe_r with _ -> ()))
    (fun () ->
      let sock_num : int = Obj.magic sock in
      let pipe_w_num : int = Obj.magic pipe_w in
      with_temp_env "TEST_LISTEN_FD_06" (Some (string_of_int sock_num)) (fun () ->
        match Fd_import.listening_socket_from_env "TEST_LISTEN_FD_06" with
        | Ok (Some _) -> ()
        | Error err ->
            Alcotest.failf "Expected valid socket, got %a" Fd_import.pp_error err
        | Ok None -> Alcotest.fail "Expected Some socket");
      with_temp_env "TEST_READY_FD_06" (Some (string_of_int pipe_w_num)) (fun () ->
        match Fd_import.ready_pipe_from_env "TEST_READY_FD_06" with
        | Ok (Some wfd) ->
            Fd_import.signal_ready_and_close wfd;
            let buf = Bytes.create 16 in
            let n = Unix.read pipe_r buf 0 16 in
            Alcotest.(check string) "ready line" "READY\n" (Bytes.sub_string buf 0 n)
        | _ -> Alcotest.fail "Expected valid ready pipe"))

let contains_sub haystack needle =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  let rec loop i =
    if i + nlen > hlen then false
    else if String.sub haystack i nlen = needle then true
    else loop (i + 1)
  in
  loop 0

let test_overlay_escaping_and_json () =
  let diag : Dev_supervisor.Diagnostic.t =
    {
      id = 42;
      severity = Dev_supervisor.Diagnostic.Error;
      loc =
        Some
          {
            path = "_build/default/app/http/controllers/posts.ml";
            start_line = 12;
            start_col = 4;
            stop_line = 12;
            stop_col = 22;
          };
      message = "Type error near <script>alert(1)</script>";
      related = [];
    }
  in
  let st =
    Dev_supervisor.Build_failed { diagnostics = [ diag ]; failed_at_s = 100.0 }
  in
  let html = Dev_supervisor.Overlay.render_html st in
  Alcotest.(check bool)
    "normalized path rendered" true
    (contains_sub html "app/http/controllers/posts.ml:12:4");
  Alcotest.(check bool)
    "raw script payload escaped" false
    (contains_sub html "<script>alert(1)</script>");
  Alcotest.(check bool)
    "SSE reload hook included" true
    (contains_sub html "/_dev/events");
  let raw_json = Dev_supervisor.Overlay.render_json st in
  let parsed = Yojson.Safe.from_string raw_json in
  let open Yojson.Safe.Util in
  Alcotest.(check int) "status 500" 500 (parsed |> member "status" |> to_int);
  Alcotest.(check string)
    "state build_failed" "build_failed"
    (parsed |> member "state" |> to_string);
  let first_diag = parsed |> member "diagnostics" |> to_list |> List.hd in
  Alcotest.(check string)
    "clean diagnostic path" "app/http/controllers/posts.ml"
    (first_diag |> member "path" |> to_string);
  Alcotest.(check int)
    "diagnostic startLine" 12
    (first_diag |> member "startLine" |> to_int)

let test_dev_with_tx_sqlite () =
  let db_path =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "dev_utop_unit_%d.sqlite3" (Unix.getpid ()))
  in
  Fun.protect
    ~finally:(fun () -> try Unix.unlink db_path with _ -> ())
    (fun () ->
      let db_url = "sqlite3://" ^ db_path in
      let mig_res =
        Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        App.Framework.Migrations.up ~sw
          ~env:(env :> Caqti_eio.stdenv)
          ~database_url:(Uri.of_string db_url)
          ~config:
            {
              migrations_dir = "../../database/migrations";
              lock_timeout_ms = 5000;
              advisory_lock_key = None;
            }
      in
      (match mig_res with
       | Ok _ -> ()
       | Error err ->
           Alcotest.fail (App.Framework.Migrations.error_to_string err));
      let count =
        App.Dev.with_tx ~database_url:db_url (fun tx ->
          App.Models.Publishing.count_posts tx)
      in
      Alcotest.(check int) "initial post count is 0" 0 count)

let () =
  Alcotest.run "dev_supervisor_unit"
    [
      ( "fd_import",
        [
          Alcotest.test_case "unset env returns None" `Quick test_fd_import_unset;
          Alcotest.test_case "invalid string rejected" `Quick
            test_fd_import_invalid_string;
          Alcotest.test_case "pipe rejected by listening_socket_from_env" `Quick
            test_fd_import_pipe_is_not_socket;
          Alcotest.test_case "valid socket and ready pipe" `Quick
            test_fd_import_valid_socket_and_ready_pipe;
        ] );
      ( "overlay",
        [
          Alcotest.test_case "HTML escaping and JSON structure" `Quick
            test_overlay_escaping_and_json;
        ] );
      ( "dev_repl",
        [
          Alcotest.test_case "Dev.with_tx executes query and drains cleanly"
            `Quick test_dev_with_tx_sqlite;
        ] );
    ]
