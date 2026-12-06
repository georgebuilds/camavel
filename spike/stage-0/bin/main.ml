let () =
  match Shared.Ids.Post_id.of_string "pst_canary_01" with
  | Error msg ->
      prerr_endline msg;
      exit 1
  | Ok post_id ->
      let summary = App.Http.Controllers.Posts.show_summary post_id in
      let html = App.Views.Posts_jsx.render_canary ~post_id ~title:"Hello OCaml" in
      if Array.mem "--smoke" Sys.argv then (
        print_endline summary;
        print_endline html)
      else
        Eio_main.run @@ fun _env ->
        print_endline summary
