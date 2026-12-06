let controller_banner = "posts.controller.v1"

let edit_url post_id =
  Shared.Route.url Shared.Web_paths.posts_edit post_id

let show_summary post_id =
  let raw_id = Shared.Ids.Post_id.to_string post_id in
  Printf.sprintf "[%s] post=%s edit=%s" controller_banner raw_id (edit_url post_id)
