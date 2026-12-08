type home_page_props = {
  app_name : string;
  login_url : string;
  register_url : string;
}

val home_page_contract : home_page_props Camavel_shared.Contract.t
val all : Camavel_shared.Contract.any list
