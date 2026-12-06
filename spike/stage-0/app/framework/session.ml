module Principal = struct
  type t = {
    user_id : Shared.Ids.User_id.t;
    email : string;
    email_verified_at : string option;
  }
end

module Verified_principal = struct
  type t = {
    principal : Principal.t;
    verified_at : string;
  }

  let of_principal (p : Principal.t) =
    match p.email_verified_at with
    | Some ts -> Some { principal = p; verified_at = ts }
    | None -> None

  let to_principal v = v.principal
  let verified_at v = v.verified_at
end

module Flash = struct
  type level = [ `Success | `Error | `Info | `Warning ]
  type t = (string * Yojson.Safe.t) list
end

type t = {
  mutable raw_token : string;
  mutable csrf_secret : string;
  mutable principal : Principal.t option;
  mutable flash : Flash.t;
  mutable errors : (string * Domain.Validation.Field_errors.t) list;
  mutable rotated : bool;
}

let cookie_name = "camavel_session"
let csrf_secret s = s.csrf_secret
let principal s = s.principal
let set_principal s p = s.principal <- p
let rotate_id s = s.rotated <- true

let put_flash s ~key value =
  let rest = List.filter (fun (k, _) -> not (String.equal k key)) s.flash in
  s.flash <- rest @ [ (key, value) ]

let pop_flash s =
  let cur = s.flash in
  s.flash <- [];
  cur

let put_errors s ~bag errs =
  let rest = List.filter (fun (b, _) -> not (String.equal b bag)) s.errors in
  s.errors <- rest @ [ (bag, errs) ]

let pop_errors s =
  let cur = s.errors in
  s.errors <- [];
  cur

let random_hex bytes_len =
  let raw = Mirage_crypto_rng.generate bytes_len in
  let buf = Buffer.create (bytes_len * 2) in
  String.iter (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c))) raw;
  Buffer.contents buf

let sha256_hex s =
  Digestif.SHA256.(digest_string s |> to_hex)

module Store = struct
  type store =
    | In_memory of (string, t) Hashtbl.t
    | Database of Db.Pool.t * (string, t) Hashtbl.t

  let in_memory () = In_memory (Hashtbl.create 32)
  let db pool = Database (pool, Hashtbl.create 32)

  let fresh_session () =
    let raw_token = random_hex 32 in
    let s =
      {
        raw_token;
        csrf_secret = random_hex 32;
        principal = None;
        flash = [];
        errors = [];
        rotated = false;
      }
    in
    (s, raw_token)

  let tbl_of = function
    | In_memory tbl -> tbl
    | Database (_, tbl) -> tbl

  let load_or_create store ~cookie_token =
    let tbl = tbl_of store in
    match cookie_token with
    | None ->
        let s, raw = fresh_session () in
        Hashtbl.replace tbl (sha256_hex raw) s;
        (s, raw)
    | Some raw -> (
        match Hashtbl.find_opt tbl (sha256_hex raw) with
        | Some s -> (s, s.raw_token)
        | None ->
            let s, fresh_raw = fresh_session () in
            Hashtbl.replace tbl (sha256_hex fresh_raw) s;
            (s, fresh_raw))

  let persist store s ~raw_token =
    let tbl = tbl_of store in
    let effective_raw =
      if s.rotated then (
        Hashtbl.remove tbl (sha256_hex raw_token);
        let nr = random_hex 32 in
        s.raw_token <- nr;
        s.rotated <- false;
        nr)
      else
        raw_token
    in
    Hashtbl.replace tbl (sha256_hex effective_raw) s
end
