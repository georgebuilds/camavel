(* MIT License. Rate-limit key selection for bearer requests. *)

let key_by ?proxies () =
  let fallback = Camavel_http.Rate_limit.Key_by.user_or_ip ?proxies () in
  Camavel_http.Rate_limit.Key_by.custom (fun req ->
      match Credential.get req with
      | Some credential -> `Key ("token:" ^ credential.lookup_id)
      | None -> fallback req)

let failure_rule : Camavel.Auth.Throttle.rule =
  { scope = "sanctum:bearer:ip"; max_attempts = 20; window_s = 300 }
