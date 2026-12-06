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

val render : payload -> rendered
