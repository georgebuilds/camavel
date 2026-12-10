(* MIT License. The typed request attribute carrying an authenticated token. *)

type t = {
  token_id : string;
  lookup_id : string;
  principal : Camavel_http.Session.Principal.t;
  abilities : string list;
  expires_at : Ptime.t;
}

let equal left right =
  String.equal left.token_id right.token_id
  && String.equal left.lookup_id right.lookup_id
  && Camavel_http.Session.Principal.equal left.principal right.principal
  && List.equal String.equal left.abilities right.abilities
  && Ptime.equal left.expires_at right.expires_at

let pp fmt (t : t) =
  Format.fprintf fmt
    "Credential.lookup_id=%s owner=%s abilities=[%s] expires_at=%s" t.lookup_id
    (Camavel_shared.Ids.User_id.to_string t.principal.user_id)
    (String.concat "; " t.abilities)
    (Ptime.to_rfc3339 ~tz_offset_s:0 t.expires_at)

let key : t Camavel_http.Request.Attr.key =
  Camavel_http.Request.Attr.create_key ~name:"camavel.sanctum.credential" ()

let get req = Camavel_http.Request.attr key req
let attach req credential = Camavel_http.Request.with_attr key credential req
let principal req = Option.map (fun (c : t) -> c.principal) (get req)
let abilities req = Option.map (fun (c : t) -> c.abilities) (get req)
let lookup_id req = Option.map (fun (c : t) -> c.lookup_id) (get req)
