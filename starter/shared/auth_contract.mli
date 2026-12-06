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

val shared_user_contract : shared_user_dto Contract.t
val login_page_contract : login_page_props Contract.t
val register_page_contract : register_page_props Contract.t
val forgot_password_page_contract : forgot_password_page_props Contract.t
val reset_password_page_contract : reset_password_page_props Contract.t
val all : Contract.any list
