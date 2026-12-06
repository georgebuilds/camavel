let can_edit (principal : Framework.Session.Principal.t) (post : Domain.Posts.post) =
  Shared.Ids.User_id.equal principal.user_id post.author_id
