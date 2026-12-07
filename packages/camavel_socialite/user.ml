(* MIT License. Normalized social user profile. *)

type t = {
  provider : string;
  provider_user_id : string;
  email : string option;
  email_verified : bool;
  name : string option;
  nickname : string option;
  avatar_url : string option;
  raw : Yojson.Safe.t;
}

let equal a b =
  String.equal a.provider b.provider
  && String.equal a.provider_user_id b.provider_user_id
  && Option.equal String.equal a.email b.email
  && Bool.equal a.email_verified b.email_verified
  && Option.equal String.equal a.name b.name
  && Option.equal String.equal a.nickname b.nickname
  && Option.equal String.equal a.avatar_url b.avatar_url
  && Yojson.Safe.equal a.raw b.raw

let pp_opt_str fmt = function
  | None -> Format.pp_print_string fmt "None"
  | Some s -> Format.fprintf fmt "Some(%S)" s

let pp fmt u =
  Format.fprintf fmt
    "{ provider = %S; provider_user_id = %S; email = %a; email_verified = %b; \
     name = %a; nickname = %a; avatar_url = %a }"
    u.provider u.provider_user_id pp_opt_str u.email u.email_verified pp_opt_str
    u.name pp_opt_str u.nickname pp_opt_str u.avatar_url
