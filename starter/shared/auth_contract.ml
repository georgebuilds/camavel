module Contract = Camavel_shared.Contract

type shared_user_dto = {
  id : Ids.User_id.t;
  email : string;
  email_verified_at : string option;
}

type login_page_props = {
  action_url : string;
  register_url : string;
  forgot_password_url : string;
  intended_path : string option;
  retry_after_seconds : Ids.Int32_count.t option;
}

type register_page_props = {
  action_url : string;
  login_url : string;
  min_password_bytes : Ids.Int32_count.t;
}

type forgot_password_page_props = { action_url : string; login_url : string }

type reset_password_page_props = {
  action_url : string;
  login_url : string;
  initial_token : string;
  initial_email : string option;
}

let shared_user_contract =
  Contract.object_ ~name:"SharedUserDto"
    (Contract.Obj.make (fun id email email_verified_at ->
         { id; email; email_verified_at })
    |> Contract.Obj.field "id"
         (Contract.id (module Ids.User_id))
         (fun (u : shared_user_dto) -> u.id)
    |> Contract.Obj.field "email" Contract.string (fun (u : shared_user_dto) ->
        u.email)
    |> Contract.Obj.field "email_verified_at"
         (Contract.option Contract.rfc3339_utc) (fun (u : shared_user_dto) ->
           u.email_verified_at))

let login_page_contract =
  Contract.object_ ~name:"LoginPageProps"
    (Contract.Obj.make
       (fun
         action_url
         register_url
         forgot_password_url
         intended_path
         retry_after_seconds
       ->
         {
           action_url;
           register_url;
           forgot_password_url;
           intended_path;
           retry_after_seconds;
         })
    |> Contract.Obj.field "action_url" Contract.string
         (fun (p : login_page_props) -> p.action_url)
    |> Contract.Obj.field "register_url" Contract.string
         (fun (p : login_page_props) -> p.register_url)
    |> Contract.Obj.field "forgot_password_url" Contract.string
         (fun (p : login_page_props) -> p.forgot_password_url)
    |> Contract.Obj.field "intended_path" (Contract.option Contract.string)
         (fun (p : login_page_props) -> p.intended_path)
    |> Contract.Obj.field "retry_after_seconds"
         (Contract.option Contract.int32_count) (fun (p : login_page_props) ->
           p.retry_after_seconds))

let register_page_contract =
  Contract.object_ ~name:"RegisterPageProps"
    (Contract.Obj.make (fun action_url login_url min_password_bytes ->
         { action_url; login_url; min_password_bytes })
    |> Contract.Obj.field "action_url" Contract.string
         (fun (p : register_page_props) -> p.action_url)
    |> Contract.Obj.field "login_url" Contract.string
         (fun (p : register_page_props) -> p.login_url)
    |> Contract.Obj.field "min_password_bytes" Contract.int32_count
         (fun (p : register_page_props) -> p.min_password_bytes))

let forgot_password_page_contract =
  Contract.object_ ~name:"ForgotPasswordPageProps"
    (Contract.Obj.make (fun action_url login_url -> { action_url; login_url })
    |> Contract.Obj.field "action_url" Contract.string
         (fun (p : forgot_password_page_props) -> p.action_url)
    |> Contract.Obj.field "login_url" Contract.string
         (fun (p : forgot_password_page_props) -> p.login_url))

let reset_password_page_contract =
  Contract.object_ ~name:"ResetPasswordPageProps"
    (Contract.Obj.make (fun action_url login_url initial_token initial_email ->
         { action_url; login_url; initial_token; initial_email })
    |> Contract.Obj.field "action_url" Contract.string
         (fun (p : reset_password_page_props) -> p.action_url)
    |> Contract.Obj.field "login_url" Contract.string
         (fun (p : reset_password_page_props) -> p.login_url)
    |> Contract.Obj.field "initial_token" Contract.string
         (fun (p : reset_password_page_props) -> p.initial_token)
    |> Contract.Obj.field "initial_email" (Contract.option Contract.string)
         (fun (p : reset_password_page_props) -> p.initial_email))

let all =
  [
    Contract.Any shared_user_contract;
    Contract.Any login_page_contract;
    Contract.Any register_page_contract;
    Contract.Any forgot_password_page_contract;
    Contract.Any reset_password_page_contract;
  ]
