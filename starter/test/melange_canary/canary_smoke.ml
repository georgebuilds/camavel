let edit_link (post_id : Starter_shared.Ids.Post_id.t) : string =
  Camavel_shared.Route.url Starter_shared.Web_paths.posts_edit post_id

let smoke_patch (p : string Camavel_shared.Patch.t) : string option =
  Camavel_shared.Patch.apply ~current:(Some "initial") p

let uses_bigint_edit : bool =
  Camavel_shared.Contract.uses_bigint
    Starter_shared.Posts_contract.posts_edit_props

let uses_bigint_update : bool =
  Camavel_shared.Contract.uses_bigint
    Starter_shared.Posts_contract.update_post_input

let () =
  match Starter_shared.Ids.Post_id.of_string "pst_melange_01" with
  | Ok pid ->
      let url = edit_link pid in
      assert (String.equal url "/posts/pst_melange_01/edit");
      assert (
        Option.equal String.equal
          (smoke_patch Camavel_shared.Patch.Keep)
          (Some "initial"));
      assert (Option.is_none (smoke_patch Camavel_shared.Patch.Clear));
      assert (
        Option.equal String.equal
          (smoke_patch (Camavel_shared.Patch.Set "next"))
          (Some "next"));
      assert uses_bigint_edit;
      assert (not uses_bigint_update);
      print_endline ("melange_canary_ok:" ^ url)
  | Error msg -> failwith msg
