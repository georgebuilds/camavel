let sample_team_slug =
  match Camavel_shared.Ids.Team_slug.of_string "acme-core" with
  | Ok slug -> Camavel_shared.Ids.Team_slug.to_string slug
  | Error msg -> failwith msg

let sample_patch_result =
  Camavel_shared.Patch.apply ~current:(Some "draft")
    (Camavel_shared.Patch.Set "published")

let sample_route : Camavel_shared.Route.Meta.t =
  {
    name = "posts.index";
    group = Camavel_shared.Route.Group.Web;
    meth = Camavel_shared.Route.Method.GET;
    access = "public";
    pattern = "/posts";
    params = [];
  }

let sample_route_name = sample_route.name

let sample_contract =
  Camavel_shared.Contract.named "PostTitle" Camavel_shared.Contract.string

let sample_contract_name = Camavel_shared.Contract.schema_name sample_contract

let sample_error_count =
  let errs =
    Camavel_shared.Field_errors.merge
      (Camavel_shared.Field_errors.singleton ~field:"title" "Title is required")
      (Camavel_shared.Field_errors.singleton ~field:"title"
         "Title must be at least 3 characters")
  in
  List.length (Camavel_shared.Field_errors.for_field errs ~field:"title")

let summary =
  Printf.sprintf "team=%s route=%s status=%s errors=%d" sample_team_slug
    sample_route_name
    (Option.value ~default:"none" sample_patch_result)
    sample_error_count
