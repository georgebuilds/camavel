(* MIT License. Typed mailables, envelope validation, and transaction-guarded send_now. *)

type address = Mail_address.raw = { name : string option; email : string }

type message = {
  from_ : address;
  to_ : address list;
  cc : address list;
  bcc : address list;
  reply_to : address option;
  subject : string;
  html_body : string option;
  text_body : string;
  headers : (string * string) list;
  idempotency_key : string option;
}

type receipt = { message_id : string; driver : string; sent_at_s : float }

type error =
  [ `Invalid_recipient of string
  | `Invalid_header of string * string
  | `Empty_recipients
  | `Empty_text_body
  | `Empty_html_body
  | `Mail_io_inside_transaction
  | `Transport_failed of string ]

exception Invalid_mailable of error

type t = { driver_name : string; send : message -> (receipt, error) result }

let pp_error fmt = function
  | `Invalid_recipient r -> Format.fprintf fmt "invalid mail recipient: %S" r
  | `Invalid_header (name, reason) ->
      Format.fprintf fmt "invalid mail header %S: %s" name reason
  | `Empty_recipients ->
      Format.pp_print_string fmt "mail message requires at least one recipient"
  | `Empty_text_body ->
      Format.pp_print_string fmt "mail message text_body cannot be empty"
  | `Empty_html_body ->
      Format.pp_print_string fmt "mail message html_body cannot be empty"
  | `Mail_io_inside_transaction ->
      Format.pp_print_string fmt
        "synchronous mail I/O is forbidden inside an open database \
         transaction; use Camavel.Mail.queue tx instead"
  | `Transport_failed msg -> Format.fprintf fmt "mail transport failed: %s" msg

let error_to_string err = Format.asprintf "%a" pp_error err

let validate_address_list addrs =
  let rec loop = function
    | [] -> Ok ()
    | addr :: rest -> (
        match Mail_address.of_raw addr with
        | Ok _ -> loop rest
        | Error (`Invalid_recipient r) -> Error (`Invalid_recipient r))
  in
  loop addrs

let validate_headers_list headers =
  let rec loop acc = function
    | [] -> Ok (List.rev acc)
    | (name, value) :: rest -> (
        match Mail_header.validate_custom ~name ~value with
        | Ok pair -> loop (pair :: acc) rest
        | Error (`Invalid_header (k, msg)) -> Error (`Invalid_header (k, msg)))
  in
  loop [] headers

let validate_message (msg : message) =
  let ( let* ) = Result.bind in
  let* _ =
    match Mail_address.of_raw msg.from_ with
    | Ok a -> Ok a
    | Error (`Invalid_recipient r) -> Error (`Invalid_recipient r)
  in
  let all_recipients = msg.to_ @ msg.cc @ msg.bcc in
  if all_recipients = [] then Error `Empty_recipients
  else
    let* () = validate_address_list msg.to_ in
    let* () = validate_address_list msg.cc in
    let* () = validate_address_list msg.bcc in
    let* () =
      match msg.reply_to with
      | None -> Ok ()
      | Some r -> (
          match Mail_address.of_raw r with
          | Ok _ -> Ok ()
          | Error (`Invalid_recipient s) -> Error (`Invalid_recipient s))
    in
    let* _ =
      match Mail_header.validate_subject msg.subject with
      | Ok s -> Ok s
      | Error (`Invalid_header (k, m)) -> Error (`Invalid_header (k, m))
    in
    let* _ = validate_headers_list msg.headers in
    let* () =
      match msg.idempotency_key with
      | None -> Ok ()
      | Some k -> (
          match
            Mail_header.validate_custom ~name:"X-Camavel-Idempotency-Key"
              ~value:k
          with
          | Ok _ -> Ok ()
          | Error (`Invalid_header (n, m)) -> Error (`Invalid_header (n, m)))
    in
    if String.trim msg.text_body = "" then Error `Empty_text_body
    else
      match msg.html_body with
      | Some html when String.trim html = "" -> Error `Empty_html_body
      | _ -> Ok ()

module Envelope = struct
  type t = {
    from_ : Mail_address.t option;
    to_ : Mail_address.t list;
    cc : Mail_address.t list;
    bcc : Mail_address.t list;
    reply_to : Mail_address.t option;
    subject : string;
    headers : (string * string) list;
  }

  let make ?from_ ~to_ ?(cc = []) ?(bcc = []) ?reply_to ?(headers = []) ~subject
      () =
    if to_ = [] && cc = [] && bcc = [] then Error `Empty_recipients
    else
      match Mail_header.validate_subject subject with
      | Error (`Invalid_header (k, m)) -> Error (`Invalid_header (k, m))
      | Ok subject -> (
          match validate_headers_list headers with
          | Error _ as err -> err
          | Ok headers -> Ok { from_; to_; cc; bcc; reply_to; subject; headers }
          )
end

module Render_context = struct
  type t = {
    app_name : string;
    app_url : string;
    default_from : Mail_address.t;
  }

  let of_config (cfg : Config.t) =
    match Mail_address.make ~name:cfg.mail_from_name cfg.mail_from_address with
    | Ok default_from ->
        Ok { app_name = cfg.app_name; app_url = cfg.app_url; default_from }
    | Error (`Invalid_recipient r) -> Error (`Invalid_recipient r)

  let default_for_validation =
    let default_from =
      Result.get_ok (Mail_address.make ~name:"Camavel" "noreply@camavel.local")
    in
    { app_name = "Camavel"; app_url = "http://127.0.0.1:8000"; default_from }
end

module Mailable = struct
  type 'a t = {
    name : string;
    queue : string;
    payload_version : int;
    contract : 'a Camavel_shared.Contract.t;
    max_attempts : int;
    backoff : Camavel_db.Jobs.backoff;
    idempotency_key : ('a -> string) option;
    sensitive : bool;
    envelope : 'a -> (Envelope.t, error) result;
    render_html : Render_context.t -> 'a -> Camavel_html.node;
    render_text : Render_context.t -> 'a -> string;
  }

  let default_backoff =
    Camavel_db.Jobs.Exponential { base_s = 1.0; max_s = 60.0; jitter = true }

  let make ~name ?(queue = "mail") ?(payload_version = 1) ?(max_attempts = 5)
      ?(backoff = default_backoff) ?idempotency_key ?(sensitive = false)
      ~contract ~envelope ~render_html ~render_text () =
    {
      name;
      queue;
      payload_version;
      contract;
      max_attempts;
      backoff;
      idempotency_key;
      sensitive;
      envelope;
      render_html;
      render_text;
    }

  let has_header_ci headers target =
    let target_l = String.lowercase_ascii target in
    List.exists (fun (k, _) -> String.lowercase_ascii k = target_l) headers

  let to_message ~(ctx : Render_context.t) (m : 'a t) (payload : 'a) =
    let ( let* ) = Result.bind in
    let* env = m.envelope payload in
    let from_ =
      match env.from_ with
      | Some f -> Mail_address.to_raw f
      | None -> Mail_address.to_raw ctx.default_from
    in
    let idempotency_key = Option.map (fun fn -> fn payload) m.idempotency_key in
    let base_headers =
      let h1 =
        if has_header_ci env.headers "X-Camavel-Mailable" then env.headers
        else ("X-Camavel-Mailable", m.name) :: env.headers
      in
      match idempotency_key with
      | Some key when not (has_header_ci h1 "X-Camavel-Idempotency-Key") ->
          h1 @ [ ("X-Camavel-Idempotency-Key", key) ]
      | _ -> h1
    in
    let html_body = Some (Camavel_html.document (m.render_html ctx payload)) in
    let text_body = m.render_text ctx payload in
    let msg =
      {
        from_;
        to_ = List.map Mail_address.to_raw env.to_;
        cc = List.map Mail_address.to_raw env.cc;
        bcc = List.map Mail_address.to_raw env.bcc;
        reply_to = Option.map Mail_address.to_raw env.reply_to;
        subject = env.subject;
        html_body;
        text_body;
        headers = base_headers;
        idempotency_key;
      }
    in
    let* () = validate_message msg in
    Ok msg
end

module Job_id = struct
  type t = int64

  let of_int64 id = id
  let to_int64 id = id
  let to_string id = Int64.to_string id

  let of_string s =
    match Int64.of_string_opt (String.trim s) with
    | Some id when id > 0L -> Ok id
    | _ -> Error (Printf.sprintf "invalid mail job id: %S" s)

  let equal = Int64.equal
  let compare = Int64.compare
  let pp fmt id = Format.fprintf fmt "%Ld" id
end

let send_now ~config (driver : t) (mailable : 'a Mailable.t) (payload : 'a) =
  if Camavel_db.Tx.is_active_in_fiber () then Error `Mail_io_inside_transaction
  else
    let ( let* ) = Result.bind in
    let* ctx = Render_context.of_config config in
    let* msg = Mailable.to_message ~ctx mailable payload in
    driver.send msg
