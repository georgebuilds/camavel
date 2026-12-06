type address = { name : string option; email : string }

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
type error = [ `Invalid_recipient of string | `Transport_failed of string ]
type t = { driver_name : string; send : message -> (receipt, error) result }

let msg_counter = Atomic.make 0

let next_message_id () =
  let n = Atomic.fetch_and_add msg_counter 1 + 1 in
  Printf.sprintf "msg_%d_%06d" (Unix.getpid ()) n

let is_valid_email email =
  let trimmed = String.trim email in
  match String.index_opt trimmed '@' with
  | None -> false
  | Some at ->
      at > 0
      && at < String.length trimmed - 1
      && (not (String.contains trimmed ' '))
      && (not (String.contains trimmed '\n'))
      && not (String.contains trimmed '\r')

let validate_message (msg : message) =
  let all_recipients = msg.to_ @ msg.cc @ msg.bcc in
  if not (is_valid_email msg.from_.email) then
    Error (`Invalid_recipient msg.from_.email)
  else if all_recipients = [] then
    Error (`Invalid_recipient "at least one recipient is required")
  else
    let rec check = function
      | [] -> Ok ()
      | (addr : address) :: rest ->
          if is_valid_email addr.email then check rest
          else Error (`Invalid_recipient addr.email)
    in
    check all_recipients

let address_to_yojson (a : address) =
  `Assoc
    [
      ("name", match a.name with Some n -> `String n | None -> `Null);
      ("email", `String a.email);
    ]

let message_to_yojson (receipt : receipt) (msg : message) =
  `Assoc
    [
      ("messageId", `String receipt.message_id);
      ("driver", `String receipt.driver);
      ("sentAtSeconds", `Float receipt.sent_at_s);
      ("from", address_to_yojson msg.from_);
      ("to", `List (List.map address_to_yojson msg.to_));
      ("cc", `List (List.map address_to_yojson msg.cc));
      ("bcc", `List (List.map address_to_yojson msg.bcc));
      ( "replyTo",
        match msg.reply_to with Some r -> address_to_yojson r | None -> `Null );
      ("subject", `String msg.subject);
      ( "htmlBody",
        match msg.html_body with Some h -> `String h | None -> `Null );
      ("textBody", `String msg.text_body);
      ("headers", `Assoc (List.map (fun (k, v) -> (k, `String v)) msg.headers));
      ( "idempotencyKey",
        match msg.idempotency_key with Some k -> `String k | None -> `Null );
    ]

let capture_local ~fs ~clock ~dir =
  let driver_name = "capture_local" in
  let send msg =
    match validate_message msg with
    | Error _ as err -> err
    | Ok () -> (
        try
          let target_dir = Eio.Path.(fs / dir) in
          Eio.Path.mkdirs ~exists_ok:true ~perm:0o755 target_dir;
          let message_id = next_message_id () in
          let sent_at_s = Eio.Time.now clock in
          let receipt = { message_id; driver = driver_name; sent_at_s } in
          let payload =
            Yojson.Safe.pretty_to_string (message_to_yojson receipt msg) ^ "\n"
          in
          let tmp_path =
            Eio.Path.(target_dir / (".tmp." ^ message_id ^ ".json"))
          in
          let final_path = Eio.Path.(target_dir / (message_id ^ ".json")) in
          Eio.Path.save ~create:(`Or_truncate 0o644) tmp_path payload;
          Eio.Path.rename tmp_path final_path;
          Ok receipt
        with exn -> Error (`Transport_failed (Printexc.to_string exn)))
  in
  { driver_name; send }

module Fake = struct
  type handle = {
    clock : float Eio.Time.clock_ty Eio.Resource.t option;
    mutex : Eio.Mutex.t;
    mutable sent_rev : (receipt * message) list;
    mutable next_error : error option;
  }

  let make ?clock () =
    { clock; mutex = Eio.Mutex.create (); sent_rev = []; next_error = None }

  let fail_next h err =
    Eio.Mutex.use_rw ~protect:true h.mutex (fun () -> h.next_error <- Some err)

  let clear h =
    Eio.Mutex.use_rw ~protect:true h.mutex (fun () ->
        h.sent_rev <- [];
        h.next_error <- None)

  let sent h = Eio.Mutex.use_ro h.mutex (fun () -> List.rev h.sent_rev)

  let service h =
    let driver_name = "fake" in
    let send msg =
      Eio.Mutex.use_rw ~protect:true h.mutex (fun () ->
          match h.next_error with
          | Some err ->
              h.next_error <- None;
              Error err
          | None -> (
              match validate_message msg with
              | Error _ as err -> err
              | Ok () ->
                  let sent_at_s =
                    match h.clock with
                    | Some c -> Eio.Time.now c
                    | None -> Unix.gettimeofday ()
                  in
                  let receipt =
                    {
                      message_id = next_message_id ();
                      driver = driver_name;
                      sent_at_s;
                    }
                  in
                  h.sent_rev <- (receipt, msg) :: h.sent_rev;
                  Ok receipt))
    in
    { driver_name; send }
end

let pp_error fmt = function
  | `Invalid_recipient r -> Format.fprintf fmt "invalid mail recipient: %s" r
  | `Transport_failed msg -> Format.fprintf fmt "mail transport failed: %s" msg
