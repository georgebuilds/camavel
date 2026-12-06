let edit_link (post_id : Shared.Ids.Post_id.t) : string =
  Shared.Route.url Shared.Web_paths.posts_edit post_id

let smoke_patch (p : string Shared.Patch.t) : string option =
  Shared.Patch.apply ~current:(Some "initial") p

let uses_bigint_edit : bool =
  Shared.Contract.uses_bigint Shared.Posts_contract.posts_edit_props

let () =
  match Shared.Ids.Post_id.of_string "pst_melange_01" with
  | Ok pid ->
      let _ = edit_link pid in
      let _ = smoke_patch Shared.Patch.Keep in
      let _ = uses_bigint_edit in
      ()
  | Error _ -> ()
