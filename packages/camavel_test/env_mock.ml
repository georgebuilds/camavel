type harness = {
  env : Camavel.Env.t;
  mock_clock : Eio_mock.Clock.t;
  mock_net : Eio_mock.Net.t;
  mail_fake : Camavel.Mail.Fake.handle;
  storage_fake : Camavel.Storage.Fake.handle;
  temp_dir : Eio.Fs.dir_ty Eio.Path.t;
}

let temp_counter = Atomic.make 0

let root_fs_key : Eio.Fs.dir_ty Eio.Path.t Eio.Fiber.key =
  Eio.Fiber.create_key ()

let run_with_root_fs ~root_fs ~initial_time ~config ?sessions ?db fn =
  let id = Atomic.fetch_and_add temp_counter 1 + 1 in
  let dir_name = Printf.sprintf "camavel_mock_%d_%d" (Unix.getpid ()) id in
  let tmp_path = Filename.concat (Filename.get_temp_dir_name ()) dir_name in
  let temp_dir = Eio.Path.(root_fs / tmp_path) in
  Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 temp_dir;
  Fun.protect
    ~finally:(fun () ->
      try Eio.Path.rmtree ~missing_ok:true temp_dir with _ -> ())
    (fun () ->
      Eio.Switch.run (fun sw ->
          let mock_clock = Eio_mock.Clock.make () in
          Eio_mock.Clock.set_time mock_clock initial_time;
          let mock_net = Eio_mock.Net.make "camavel_mock_net" in
          let dm = Eio_mock.Domain_manager.create () in
          let executor_pool = Eio.Executor_pool.create ~sw ~domain_count:1 dm in
          let sessions =
            match (sessions, db) with
            | Some s, _ -> Some s
            | None, None ->
                Some
                  (Camavel_http.Session_store.in_memory
                     ~policy:(Camavel.Config.session_ttl_policy config)
                     ~cookie_name:config.session_cookie_name ())
            | None, Some _ -> None
          in
          let db =
            match db with
            | Some pool -> pool
            | None ->
                Camavel_db.Pool.make_mock
                  ~dialect:
                    (Camavel_db.Database_url.dialect
                       config.Camavel.Config.database_url)
                  ~max_size:config.db_pool_max_size ()
          in
          let clock_res =
            (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t)
          in
          let mail_fake = Camavel.Mail.Fake.make ~clock:clock_res () in
          let storage_fake = Camavel.Storage.Fake.make ~clock:clock_res () in
          let cache = Camavel.Cache.in_memory ~clock:clock_res () in
          let env =
            Camavel.Env.make ~config ~clock:mock_clock ~fs:temp_dir
              ~net:mock_net ~executor_pool ~db ?sessions
              ~mail:(Camavel.Mail.Fake.service mail_fake)
              ~storage:(Camavel.Storage.Fake.service storage_fake)
              ~cache ()
          in
          let h =
            { env; mock_clock; mock_net; mail_fake; storage_fake; temp_dir }
          in
          Eio.Fiber.with_binding root_fs_key root_fs (fun () -> fn h)))

let with_mock_env ?(initial_time = 1_700_000_000.0) ?config ?sessions ?db fn =
  let config =
    match config with Some c -> c | None -> Camavel.Config.make_test ()
  in
  let existing_fs =
    try Eio.Fiber.get root_fs_key with Stdlib.Effect.Unhandled _ -> None
  in
  match existing_fs with
  | Some root_fs ->
      run_with_root_fs ~root_fs ~initial_time ~config ?sessions ?db fn
  | None ->
      Eio_main.run @@ fun stdenv ->
      let root_fs = (Eio.Stdenv.fs stdenv :> Eio.Fs.dir_ty Eio.Path.t) in
      run_with_root_fs ~root_fs ~initial_time ~config ?sessions ?db fn

let now h = Eio.Time.now h.mock_clock
let set_clock h t = Eio_mock.Clock.set_time h.mock_clock t

let advance_clock h delta =
  Eio_mock.Clock.set_time h.mock_clock (Eio.Time.now h.mock_clock +. delta)
