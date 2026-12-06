module H = Framework.Html

type payload = {
  app_base_url : string;
  recipient_email : string;
  author_email : string;
  post : Shared.Posts_contract.Post_dto.t;
}

type rendered = {
  to_ : string;
  subject : string;
  html_body : string;
  text_body : string;
}

let strip_crlf s =
  String.map (function '\r' | '\n' -> ' ' | c -> c) s

let absolute_post_url ~base_url post_id =
  let trimmed =
    let n = String.length base_url in
    if n > 0 && base_url.[n - 1] = '/' then String.sub base_url 0 (n - 1) else base_url
  in
  trimmed ^ Shared.Route.url Shared.Web_paths.posts_edit post_id

let render (p : payload) : rendered =
  let safe_title = strip_crlf p.post.title in
  let subject = "[Publishing Workspace] Published: " ^ safe_title in
  let post_url = absolute_post_url ~base_url:p.app_base_url p.post.id in
  let html_body =
    H.document
      (H.html [ H.lang "en" ]
         [
           H.head []
             [
               H.meta [ H.charset "utf-8" ];
               H.title [] [ H.text subject ];
             ];
           H.body
             [
               H.style
                 "margin:0;padding:24px;background:#faf7f1;font-family:sans-serif;color:#1f1c18;";
             ]
             [
               H.table
                 [
                   H.width "100%";
                   H.cellspacing "0";
                   H.cellpadding "0";
                   H.style
                     "max-width:600px;margin:0 auto;background:#ffffff;border:1px solid #e5dfd3;";
                 ]
                 [
                   H.tbody []
                     [
                       H.tr []
                         [
                           H.td [ H.style "padding:24px;" ]
                             [
                               H.h1
                                 [ H.style "margin:0 0 12px;font-size:20px;color:#1f1c18;" ]
                                 [ H.text p.post.title ];
                               H.of_option
                                 (fun sub ->
                                   H.p
                                     [
                                       H.style
                                         "margin:0 0 16px;font-size:15px;color:#574f45;";
                                     ]
                                     [ H.text sub ])
                                 p.post.subtitle;
                               H.p
                                 [ H.style "margin:0 0 20px;font-size:14px;line-height:1.6;" ]
                                 [ H.text ("Published by " ^ p.author_email ^ ".") ];
                               H.p [ H.style "margin:0;" ]
                                 [
                                   H.a
                                     [
                                       H.absolute_href ~base_url:p.app_base_url
                                         Shared.Web_paths.posts_edit p.post.id;
                                       H.style
                                         "display:inline-block;padding:10px 16px;background:#b3390c;color:#ffffff;text-decoration:none;border-radius:4px;font-weight:600;";
                                     ]
                                     [ H.text "Open post" ];
                                 ];
                             ];
                         ];
                     ];
                 ];
             ];
         ])
  in
  let subtitle_line =
    match p.post.subtitle with
    | Some sub -> sub ^ "\n\n"
    | None -> ""
  in
  let text_body =
    Printf.sprintf "%s\n%sPublished by %s.\n\nOpen post: %s\n"
      p.post.title subtitle_line p.author_email post_url
  in
  { to_ = p.recipient_email; subject; html_body; text_body }
