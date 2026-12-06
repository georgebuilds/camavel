let () =
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  Camavel.Application.with_managed_resources ~sw Starter_app.Kernel.app
    (fun () ->
      Printf.printf "%s ready (%s)\n%!"
        (Camavel.Application.app_name Starter_app.Kernel.app)
        Starter_app.Kernel.canary_summary)
