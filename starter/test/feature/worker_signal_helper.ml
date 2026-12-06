(* External worker binary for SIGKILL and SIGTERM feature tests. Registers all
   starter jobs plus deterministic slow/marker test jobs. *)

type slow_payload = {
  marker_file : string;
  done_file : string;
  sleep_s : float;
  skip_sleep_if_marker_exists : bool;
}

let slow_contract : slow_payload Camavel_shared.Contract.t =
  let open Camavel_shared.Contract in
  object_ ~name:"SlowJobPayload"
    (Obj.make (fun marker_file done_file ->
         {
           marker_file;
           done_file;
           sleep_s = 0.1;
           skip_sleep_if_marker_exists = false;
         })
    |> Obj.field "marker_file" string (fun p -> p.marker_file)
    |> Obj.field "done_file" string (fun p -> p.done_file))

let encode_slow p =
  `Assoc
    [
      ("marker_file", `String p.marker_file);
      ("done_file", `String p.done_file);
      ("sleep_s", `Float p.sleep_s);
      ("skip_sleep_if_marker_exists", `Bool p.skip_sleep_if_marker_exists);
    ]

let decode_slow json =
  let open Yojson.Safe.Util in
  try
    let marker_file = member "marker_file" json |> to_string in
    let done_file = member "done_file" json |> to_string in
    let sleep_s = member "sleep_s" json |> to_float in
    let skip_sleep_if_marker_exists =
      try member "skip_sleep_if_marker_exists" json |> to_bool with _ -> false
    in
    Ok { marker_file; done_file; sleep_s; skip_sleep_if_marker_exists }
  with exn -> Error (Printexc.to_string exn)

let write_file_atomic path content =
  let tmp = Printf.sprintf "%s.tmp.%d" path (Unix.getpid ()) in
  let oc = open_out_bin tmp in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () ->
      output_string oc content;
      flush oc);
  Unix.rename tmp path

let build_registry (env : Camavel.Env.t) =
  let reg = Starter_app.Jobs.Job_registry.build env in
  let slow_spec =
    Camavel_db.Jobs.make_spec ~name:"test.slow_signal_job" ~queue:"default"
      ~max_attempts:2 ~lease_s:0.8 ~backoff:(Camavel_db.Jobs.Fixed 0.05)
      ~contract:slow_contract ~encode_json:encode_slow ~decode_json:decode_slow
      ~handler:(fun _pool p ->
        let already_marked = Sys.file_exists p.marker_file in
        if not already_marked then
          write_file_atomic p.marker_file
            (Printf.sprintf "pid=%d\n" (Unix.getpid ()));
        if
          (not (already_marked && p.skip_sleep_if_marker_exists))
          && p.sleep_s > 0.0
        then Eio.Time.sleep env.clock p.sleep_s;
        if String.length p.done_file > 0 then
          write_file_atomic p.done_file
            (Printf.sprintf "done_pid=%d\n" (Unix.getpid ()));
        Ok ())
      ()
  in
  Camavel_db.Jobs.Registry.register reg slow_spec;
  let fast_spec =
    Camavel_db.Jobs.make_spec ~name:"test.fast_signal_job" ~queue:"default"
      ~max_attempts:2 ~lease_s:5.0 ~backoff:(Camavel_db.Jobs.Fixed 0.05)
      ~contract:Camavel_shared.Contract.string
      ~encode_json:(fun s -> `Assoc [ ("v", `String s) ])
      ~decode_json:(function
        | `Assoc [ ("v", `String s) ] -> Ok s | _ -> Error "expected {v}")
      ~handler:(fun _pool _v -> Ok ())
      ()
  in
  Camavel_db.Jobs.Registry.register reg fast_spec;
  reg

let () =
  exit (Camavel.Worker_cli.run_from_argv ~argv:Sys.argv ~build_registry ())
