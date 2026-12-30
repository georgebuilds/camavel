module Hkdf_sha256 = Hkdf.Make (Digestif.SHA256)

let ensure_rng = Rng_init.ensure

let hex_of_bytes raw =
  let buf = Buffer.create (String.length raw * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    raw;
  Buffer.contents buf

let random_hex bytes_len =
  ensure_rng ();
  hex_of_bytes (Mirage_crypto_rng.generate bytes_len)

module Principal = struct
  type t = {
    user_id : Camavel_shared.Ids.User_id.t;
    email : string;
    email_verified_at : string option;
  }

  let equal a b =
    Camavel_shared.Ids.User_id.equal a.user_id b.user_id
    && String.equal a.email b.email
    && Option.equal String.equal a.email_verified_at b.email_verified_at

  let pp fmt t =
    Format.fprintf fmt "{ user_id = %S; email = %S; email_verified_at = %a }"
      (Camavel_shared.Ids.User_id.to_string t.user_id)
      t.email
      (Format.pp_print_option
         ~none:(fun f () -> Format.pp_print_string f "None")
         (fun f s -> Format.fprintf f "Some %S" s))
      t.email_verified_at
end

module Verified_principal = struct
  type t = { principal : Principal.t; verified_at : string }

  let of_principal (p : Principal.t) =
    match p.email_verified_at with
    | Some ts when String.trim ts <> "" ->
        Some { principal = p; verified_at = ts }
    | _ -> None

  let to_principal t = t.principal
  let user_id t = t.principal.user_id
  let email t = t.principal.email
  let verified_at t = t.verified_at

  let equal a b =
    Principal.equal a.principal b.principal
    && String.equal a.verified_at b.verified_at

  let pp fmt t = Principal.pp fmt t.principal
end

module Flash = struct
  type level = [ `Success | `Error | `Info | `Warning ]
  type t = (string * Yojson.Safe.t) list

  let key_of_level = function
    | `Success -> "success"
    | `Error -> "error"
    | `Info -> "info"
    | `Warning -> "warning"
end

type t = {
  mutable id : string;
  mutable csrf_secret : string;
  mutable principal : Principal.t option;
  mutable data : (string * string) list;
  mutable flash : Flash.t;
  mutable errors : (string * Field_errors.t) list;
  mutable retired_hashes : string list;
  mutable invalidated : bool;
  created_at_s : float;
  mutable remember_me : bool;
  loaded_from_store : bool;
  mutable dirty : bool;
}

let max_cookie_bytes = 4096
let sha256_token s = Digestif.SHA256.(digest_string s |> to_hex)

let fresh_at ~now_s =
  {
    id = random_hex 32;
    csrf_secret = random_hex 32;
    principal = None;
    data = [];
    flash = [];
    errors = [];
    retired_hashes = [];
    invalidated = false;
    created_at_s = now_s;
    remember_me = false;
    loaded_from_store = false;
    dirty = false;
  }

let clone s =
  {
    id = s.id;
    csrf_secret = s.csrf_secret;
    principal = s.principal;
    data = s.data;
    flash = s.flash;
    errors = s.errors;
    retired_hashes = s.retired_hashes;
    invalidated = s.invalidated;
    created_at_s = s.created_at_s;
    remember_me = s.remember_me;
    loaded_from_store = s.loaded_from_store;
    dirty = s.dirty;
  }

let clone_as_loaded s =
  { (clone s) with loaded_from_store = true; dirty = false }

let id s = s.id
let csrf_secret s = s.csrf_secret
let principal s = s.principal

let set_principal s p =
  s.principal <- p;
  s.dirty <- true;
  if Option.is_some p then s.invalidated <- false

let push_retired_hash s raw_id =
  let h = sha256_token raw_id in
  if not (List.mem h s.retired_hashes) then
    s.retired_hashes <- h :: s.retired_hashes

let rotate_id s =
  push_retired_hash s s.id;
  s.id <- random_hex 32;
  s.dirty <- true

let regenerate ?(rotate_csrf = true) s =
  rotate_id s;
  if rotate_csrf then s.csrf_secret <- random_hex 32

let invalidate s =
  push_retired_hash s s.id;
  s.principal <- None;
  s.data <- [];
  s.flash <- [];
  s.errors <- [];
  s.remember_me <- false;
  s.invalidated <- true;
  s.dirty <- true;
  s.id <- random_hex 32;
  s.csrf_secret <- random_hex 32

let is_invalidated s = s.invalidated
let loaded_from_store s = s.loaded_from_store
let touch s = s.dirty <- true

let needs_persist s =
  s.loaded_from_store || s.dirty || s.invalidated || Option.is_some s.principal
  || s.data <> [] || s.flash <> [] || s.errors <> [] || s.retired_hashes <> []

let drain_retired_token_hashes s =
  let drained = List.rev s.retired_hashes in
  s.retired_hashes <- [];
  drained

let created_at_s s = s.created_at_s
let remember_me s = s.remember_me

let set_remember_me s b =
  s.remember_me <- b;
  s.dirty <- true

let get s ~key = List.assoc_opt key s.data

let put s ~key value =
  let rest = List.filter (fun (k, _) -> not (String.equal k key)) s.data in
  s.data <- rest @ [ (key, value) ];
  s.dirty <- true

let remove s ~key =
  let had = List.exists (fun (k, _) -> String.equal k key) s.data in
  if had then (
    s.data <- List.filter (fun (k, _) -> not (String.equal k key)) s.data;
    s.dirty <- true)

let clear s =
  if
    Option.is_some s.principal || s.data <> [] || s.flash <> []
    || s.errors <> []
  then s.dirty <- true;
  s.principal <- None;
  s.data <- [];
  s.flash <- [];
  s.errors <- []

let put_flash s ~key value =
  let rest = List.filter (fun (k, _) -> not (String.equal k key)) s.flash in
  s.flash <- rest @ [ (key, value) ];
  s.dirty <- true

let put_flash_message s ~level msg =
  put_flash s ~key:(Flash.key_of_level level) (`String msg)

let peek_flash s = s.flash

let pop_flash s =
  let cur = s.flash in
  if cur <> [] then (
    s.flash <- [];
    s.dirty <- true);
  cur

let put_errors s ?(bag = "default") errs =
  let had = List.exists (fun (b, _) -> String.equal b bag) s.errors in
  let rest = List.filter (fun (b, _) -> not (String.equal b bag)) s.errors in
  if Field_errors.is_empty errs then (
    s.errors <- rest;
    if had then s.dirty <- true)
  else (
    s.errors <- rest @ [ (bag, errs) ];
    s.dirty <- true)

let peek_errors s = s.errors

let pop_errors s =
  let cur = s.errors in
  if cur <> [] then (
    s.errors <- [];
    s.dirty <- true);
  cur

let cookie_header ~cookie_name ~max_age_s ~secure value =
  let sec = if secure then "; Secure" else "" in
  Printf.sprintf "%s=%s; Path=/; Max-Age=%d; HttpOnly; SameSite=Lax%s"
    cookie_name value max_age_s sec

let clear_cookie_header ~cookie_name ~secure =
  let sec = if secure then "; Secure" else "" in
  Printf.sprintf "%s=; Path=/; Max-Age=0; HttpOnly; SameSite=Lax%s" cookie_name
    sec

module Codec = struct
  type codec = {
    primary_key : Mirage_crypto.Chacha20.key;
    previous_keys : Mirage_crypto.Chacha20.key list;
    cookie_name : string;
    adata : string;
    ttl_s : int;
  }

  type decode_error = [ `Malformed | `Tampered | `Expired ]

  let hkdf_salt = "camavel.hkdf.v1"
  let hkdf_info = "camavel.session.aead.v1"
  let wire_prefix = "v1."
  let nonce_len = 12
  let tag_len = Mirage_crypto.Chacha20.tag_size

  let derive_key key_material =
    if String.length key_material < 32 then
      invalid_arg
        "Camavel_http.Session.Codec.create: key_material must be at least 32 \
         bytes";
    let prk = Hkdf_sha256.extract ~salt:hkdf_salt key_material in
    let okm = Hkdf_sha256.expand ~prk ~info:hkdf_info 32 in
    Mirage_crypto.Chacha20.of_secret okm

  let create ~key_material ?(previous_keys = []) ~cookie_name ~ttl_s () =
    if String.trim cookie_name = "" then
      invalid_arg
        "Camavel_http.Session.Codec.create: cookie_name cannot be empty";
    if ttl_s <= 0 then
      invalid_arg "Camavel_http.Session.Codec.create: ttl_s must be positive";
    let primary_key = derive_key key_material in
    let previous_keys = List.map derive_key previous_keys in
    let adata = "camavel.session.v1:" ^ cookie_name in
    { primary_key; previous_keys; cookie_name; adata; ttl_s }

  let serialize_envelope ~iat ~exp s =
    let principal_json =
      match s.principal with
      | None -> `Null
      | Some p ->
          `Assoc
            [
              ("uid", `String (Camavel_shared.Ids.User_id.to_string p.user_id));
              ("email", `String p.email);
              ( "v_at",
                match p.email_verified_at with
                | Some ts -> `String ts
                | None -> `Null );
            ]
    in
    let data_json = `Assoc (List.map (fun (k, v) -> (k, `String v)) s.data) in
    let flash_json = `Assoc s.flash in
    let errors_json =
      `Assoc
        (List.map
           (fun (bag, errs) -> (bag, Field_errors.to_yojson errs))
           s.errors)
    in
    Yojson.Safe.to_string
      (`Assoc
         [
           ("v", `Int 1);
           ("sid", `String s.id);
           ("csrf", `String s.csrf_secret);
           ("p", principal_json);
           ("d", data_json);
           ("f", flash_json);
           ("e", errors_json);
           ("cat", `Float s.created_at_s);
           ("rm", `Bool s.remember_me);
           ("iat", `Int iat);
           ("exp", `Int exp);
         ])

  let parse_envelope ~now_s plaintext =
    try
      match Yojson.Safe.from_string plaintext with
      | `Assoc kvs -> (
          let get_str k =
            match List.assoc_opt k kvs with
            | Some (`String s) -> Some s
            | _ -> None
          in
          let get_int k =
            match List.assoc_opt k kvs with
            | Some (`Int n) -> Some n
            | _ -> None
          in
          match
            ( get_int "v",
              get_str "sid",
              get_str "csrf",
              get_int "iat",
              get_int "exp" )
          with
          | Some 1, Some sid, Some csrf, Some iat, Some exp -> (
              if now_s >= float_of_int exp then Error `Expired
              else
                let created_at_s =
                  match List.assoc_opt "cat" kvs with
                  | Some (`Float f) -> f
                  | Some (`Int n) -> float_of_int n
                  | _ -> float_of_int iat
                in
                let remember_me =
                  match List.assoc_opt "rm" kvs with
                  | Some (`Bool b) -> b
                  | _ -> false
                in
                let principal =
                  match List.assoc_opt "p" kvs with
                  | Some `Null | None -> Ok None
                  | Some (`Assoc pkvs) -> (
                      match
                        ( List.assoc_opt "uid" pkvs,
                          List.assoc_opt "email" pkvs,
                          List.assoc_opt "v_at" pkvs )
                      with
                      | Some (`String uid_s), Some (`String email), v_at_opt
                        -> (
                          let email_verified_at =
                            match v_at_opt with
                            | Some (`String ts) -> Ok (Some ts)
                            | Some `Null | None -> Ok None
                            | _ -> Error `Malformed
                          in
                          match
                            ( Camavel_shared.Ids.User_id.of_string uid_s,
                              email_verified_at )
                          with
                          | Ok user_id, Ok email_verified_at ->
                              Ok
                                (Some
                                   {
                                     Principal.user_id;
                                     email;
                                     email_verified_at;
                                   })
                          | _ -> Error `Malformed)
                      | _ -> Error `Malformed)
                  | Some _ -> Error `Malformed
                in
                let data =
                  match List.assoc_opt "d" kvs with
                  | Some (`Assoc items) ->
                      let rec loop acc = function
                        | [] -> Ok (List.rev acc)
                        | (k, `String v) :: rest -> loop ((k, v) :: acc) rest
                        | _ :: _ -> Error `Malformed
                      in
                      loop [] items
                  | None -> Ok []
                  | Some _ -> Error `Malformed
                in
                let flash =
                  match List.assoc_opt "f" kvs with
                  | Some (`Assoc items) -> Ok items
                  | None -> Ok []
                  | Some _ -> Error `Malformed
                in
                let errors =
                  match List.assoc_opt "e" kvs with
                  | Some (`Assoc bags) ->
                      let rec loop acc = function
                        | [] -> Ok (List.rev acc)
                        | (bag, v) :: rest -> (
                            match Field_errors.of_yojson v with
                            | Ok fe -> loop ((bag, fe) :: acc) rest
                            | Error _ -> Error `Malformed)
                      in
                      loop [] bags
                  | None -> Ok []
                  | Some _ -> Error `Malformed
                in
                match (principal, data, flash, errors) with
                | Ok principal, Ok data, Ok flash, Ok errors ->
                    Ok
                      {
                        id = sid;
                        csrf_secret = csrf;
                        principal;
                        data;
                        flash;
                        errors;
                        retired_hashes = [];
                        invalidated = false;
                        created_at_s;
                        remember_me;
                        loaded_from_store = true;
                        dirty = false;
                      }
                | _ -> Error `Malformed)
          | _ -> Error `Malformed)
      | _ -> Error `Malformed
    with _ -> Error `Malformed

  let is_valid_base64url_unpadded s =
    let len = String.length s in
    if len = 0 || len mod 4 = 1 then false
    else
      let ok = ref true in
      for i = 0 to len - 1 do
        match s.[i] with
        | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' -> ()
        | _ -> ok := false
      done;
      !ok

  let encode codec ~now_s ?ttl_s ?created_at s =
    ensure_rng ();
    let effective_ttl =
      match ttl_s with
      | Some n when n > 0 -> n
      | Some _ -> 1
      | None -> codec.ttl_s
    in
    let s_for_wire =
      match created_at with
      | Some cat -> { s with created_at_s = cat }
      | None -> s
    in
    let iat = int_of_float (Float.floor now_s) in
    let exp = iat + effective_ttl in
    let plaintext = serialize_envelope ~iat ~exp s_for_wire in
    let nonce = Mirage_crypto_rng.generate nonce_len in
    let ciphertext =
      Mirage_crypto.Chacha20.authenticate_encrypt ~key:codec.primary_key ~nonce
        ~adata:codec.adata plaintext
    in
    let encoded_payload =
      Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet
        (nonce ^ ciphertext)
    in
    let value = wire_prefix ^ encoded_payload in
    let header_len =
      String.length
        (cookie_header ~cookie_name:codec.cookie_name ~max_age_s:effective_ttl
           ~secure:true value)
    in
    if header_len > max_cookie_bytes then Error (`Cookie_too_large header_len)
    else Ok value

  let decode codec ~now_s raw =
    if not (String.starts_with ~prefix:wire_prefix raw) then Error `Malformed
    else
      let prefix_len = String.length wire_prefix in
      let b64 = String.sub raw prefix_len (String.length raw - prefix_len) in
      if not (is_valid_base64url_unpadded b64) then Error `Malformed
      else
        match
          Base64.decode ~pad:false ~alphabet:Base64.uri_safe_alphabet b64
        with
        | Error _ -> Error `Malformed
        | Ok decoded -> (
            let total_len = String.length decoded in
            if total_len < nonce_len + tag_len then Error `Malformed
            else
              let nonce = String.sub decoded 0 nonce_len in
              let ct = String.sub decoded nonce_len (total_len - nonce_len) in
              let keys = codec.primary_key :: codec.previous_keys in
              let rec try_keys = function
                | [] -> None
                | key :: rest -> (
                    match
                      Mirage_crypto.Chacha20.authenticate_decrypt ~key ~nonce
                        ~adata:codec.adata ct
                    with
                    | Some pt -> Some pt
                    | None -> try_keys rest)
              in
              match try_keys keys with
              | None -> Error `Tampered
              | Some plaintext -> parse_envelope ~now_s plaintext)

  let pp fmt _ = Format.pp_print_string fmt "<REDACTED>"
end

module Store = struct
  type session = t
  type persist_error = [ `Cookie_too_large of int | `Store_error of string ]

  type store = {
    backend_name : string;
    cookie_name : string;
    ttl_s : int;
    load_or_create :
      clock:float Eio.Time.clock_ty Eio.Resource.t ->
      cookie_value:string option ->
      session;
    persist :
      clock:float Eio.Time.clock_ty Eio.Resource.t ->
      session ->
      (string, persist_error) result;
  }

  type nonrec t = store

  let cookie_aead ~codec ~ttl_s ~cookie_name =
    {
      backend_name = "cookie_aead";
      cookie_name;
      ttl_s;
      load_or_create =
        (fun ~clock ~cookie_value ->
          let now_s = Eio.Time.now clock in
          match cookie_value with
          | Some raw when String.length raw > 0 -> (
              match Codec.decode codec ~now_s raw with
              | Ok s -> s
              | Error _ -> fresh_at ~now_s)
          | _ -> fresh_at ~now_s);
      persist =
        (fun ~clock s ->
          let now_s = Eio.Time.now clock in
          ignore (drain_retired_token_hashes s);
          match Codec.encode codec ~now_s s with
          | Ok value -> Ok value
          | Error (`Cookie_too_large n) -> Error (`Cookie_too_large n));
    }

  type mem_entry = { snapshot : session; expires_at : float }

  let in_memory ?(cookie_name = "camavel_session") ?(ttl_s = 7200) () =
    if ttl_s <= 0 then
      invalid_arg "Camavel_http.Session.Store.in_memory: ttl_s must be positive";
    let mutex = Eio.Mutex.create () in
    let table : (string, mem_entry) Hashtbl.t = Hashtbl.create 32 in
    {
      backend_name = "in_memory";
      cookie_name;
      ttl_s;
      load_or_create =
        (fun ~clock ~cookie_value ->
          let now = Eio.Time.now clock in
          Eio.Mutex.use_rw ~protect:true mutex (fun () ->
              match cookie_value with
              | Some raw when String.length raw > 0 -> (
                  let key = sha256_token raw in
                  match Hashtbl.find_opt table key with
                  | Some entry when now < entry.expires_at ->
                      clone_as_loaded entry.snapshot
                  | Some _ ->
                      Hashtbl.remove table key;
                      fresh_at ~now_s:now
                  | None -> fresh_at ~now_s:now)
              | _ -> fresh_at ~now_s:now));
      persist =
        (fun ~clock s ->
          let now = Eio.Time.now clock in
          Eio.Mutex.use_rw ~protect:true mutex (fun () ->
              let retired = drain_retired_token_hashes s in
              List.iter (fun old_hash -> Hashtbl.remove table old_hash) retired;
              let omit =
                s.invalidated && Option.is_none s.principal && s.flash = []
                && s.errors = []
              in
              if
                s.loaded_from_store && retired = []
                && not (Hashtbl.mem table (sha256_token s.id))
              then Ok ""
              else if omit then (
                Hashtbl.remove table (sha256_token s.id);
                Ok "")
              else
                let snap = clone s in
                Hashtbl.replace table (sha256_token s.id)
                  { snapshot = snap; expires_at = now +. float_of_int ttl_s };
                Ok s.id));
    }
end

module Internal = struct
  let fresh_at = fresh_at
  let clone = clone
  let clone_as_loaded = clone_as_loaded

  let rehydrate ~id ~csrf_secret ~principal ~data ~flash ~errors ~created_at_s
      ~remember_me =
    {
      id;
      csrf_secret;
      principal;
      data;
      flash;
      errors;
      retired_hashes = [];
      invalidated = false;
      created_at_s;
      remember_me;
      loaded_from_store = true;
      dirty = false;
    }

  let payload_to_yojson (s : t) : Yojson.Safe.t =
    let data_json = `Assoc (List.map (fun (k, v) -> (k, `String v)) s.data) in
    let flash_json = `Assoc s.flash in
    let errors_json =
      `Assoc
        (List.map
           (fun (bag, errs) -> (bag, Field_errors.to_yojson errs))
           s.errors)
    in
    `Assoc
      [
        ("v", `Int 1);
        ("created_at_s", `Float s.created_at_s);
        ("remember_me", `Bool s.remember_me);
        ("data", data_json);
        ("flash", flash_json);
        ("errors", errors_json);
      ]

  let payload_of_yojson ~default_created_at_s (json : Yojson.Safe.t) =
    match json with
    | `Assoc [] -> Ok (default_created_at_s, false, [], [], [])
    | `Assoc kvs -> (
        let created_at_s =
          match List.assoc_opt "created_at_s" kvs with
          | Some (`Float f) when Float.is_finite f -> f
          | Some (`Int n) -> float_of_int n
          | _ -> default_created_at_s
        in
        let remember_me =
          match List.assoc_opt "remember_me" kvs with
          | Some (`Bool b) -> b
          | _ -> false
        in
        let data =
          match List.assoc_opt "data" kvs with
          | None | Some `Null -> Ok []
          | Some (`Assoc items) ->
              let rec loop acc = function
                | [] -> Ok (List.rev acc)
                | (k, `String v) :: rest -> loop ((k, v) :: acc) rest
                | _ :: _ -> Error "Invalid session data map"
              in
              loop [] items
          | Some _ -> Error "Session data field must be an object"
        in
        let flash =
          match List.assoc_opt "flash" kvs with
          | None | Some `Null -> Ok []
          | Some (`Assoc items) -> Ok items
          | Some _ -> Error "Session flash field must be an object"
        in
        let errors =
          match List.assoc_opt "errors" kvs with
          | None | Some `Null -> Ok []
          | Some (`Assoc bags) ->
              let rec loop acc = function
                | [] -> Ok (List.rev acc)
                | (bag, v) :: rest -> (
                    match Field_errors.of_yojson v with
                    | Ok fe -> loop ((bag, fe) :: acc) rest
                    | Error msg -> Error msg)
              in
              loop [] bags
          | Some _ -> Error "Session errors field must be an object"
        in
        match (data, flash, errors) with
        | Ok d, Ok f, Ok e -> Ok (created_at_s, remember_me, d, f, e)
        | Error e, _, _ | _, Error e, _ | _, _, Error e -> Error e)
    | _ -> Error "Session payload must be a JSON object"
end
