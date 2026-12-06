let stdenv_key : Eio_unix.Stdenv.base Eio.Fiber.key = Eio.Fiber.create_key ()

let current_stdenv () =
  try Eio.Fiber.get stdenv_key with Stdlib.Effect.Unhandled _ -> None

let run_eio fn =
  match current_stdenv () with
  | Some env -> fn env
  | None ->
      Eio_main.run (fun env ->
          Eio.Fiber.with_binding stdenv_key env (fun () -> fn env))
