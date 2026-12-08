module Contract = Camavel_shared.Contract

type home_page_props = {
  app_name : string;
  login_url : string;
  register_url : string;
}

let home_page_contract =
  Contract.object_ ~name:"HomePageProps"
    (Contract.Obj.make (fun app_name login_url register_url ->
         { app_name; login_url; register_url })
    |> Contract.Obj.field "app_name" Contract.string (fun p -> p.app_name)
    |> Contract.Obj.field "login_url" Contract.string (fun p -> p.login_url)
    |> Contract.Obj.field "register_url" Contract.string (fun p ->
        p.register_url))

let all = [ Contract.Any home_page_contract ]
