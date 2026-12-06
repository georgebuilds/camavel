(* MIT License. Typed mailables, header-injection guards, capture driver, outbox, and dev inspector. *)

type address = Mail_mailable.address = { name : string option; email : string }

type message = Mail_mailable.message = {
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

type receipt = Mail_mailable.receipt = {
  message_id : string;
  driver : string;
  sent_at_s : float;
}

type error = Mail_mailable.error

exception Invalid_mailable = Mail_mailable.Invalid_mailable

type t = Mail_mailable.t = {
  driver_name : string;
  send : message -> (receipt, error) result;
}

let pp_error = Mail_mailable.pp_error
let error_to_string = Mail_mailable.error_to_string
let validate_message = Mail_mailable.validate_message

module Address = Mail_address
module Header = Mail_header
module Envelope = Mail_mailable.Envelope
module Render_context = Mail_mailable.Render_context
module Mailable = Mail_mailable.Mailable
module Job_id = Mail_mailable.Job_id

let send_now = Mail_mailable.send_now
let queue = Mail_outbox.queue
let queue_later = Mail_outbox.queue_later
let queue_checked = Mail_outbox.queue_checked

module Outbox = Mail_outbox
module Capture_driver = Mail_capture

let capture_local ~fs ~clock ~dir = Capture_driver.make ~fs ~clock ~dir ()

module Dev_inspector = Mail_dev_inspector

let msg_counter = Atomic.make 0

let next_fake_message_id () =
  let n = Atomic.fetch_and_add msg_counter 1 + 1 in
  Printf.sprintf "msg_%d_%06d@camavel.local" (Unix.getpid ()) n

module Fake = struct
  type handle = {
    clock : float Eio.Time.clock_ty Eio.Resource.t option;
    mutex : Mutex.t;
    mutable sent_rev : (receipt * message) list;
    mutable next_error : error option;
  }

  let with_lock h f =
    Mutex.lock h.mutex;
    Fun.protect ~finally:(fun () -> Mutex.unlock h.mutex) f

  let make ?clock () =
    { clock; mutex = Mutex.create (); sent_rev = []; next_error = None }

  let fail_next h err = with_lock h (fun () -> h.next_error <- Some err)

  let clear h =
    with_lock h (fun () ->
        h.sent_rev <- [];
        h.next_error <- None)

  let sent h = with_lock h (fun () -> List.rev h.sent_rev)

  let service h =
    let driver_name = "fake" in
    let send msg =
      with_lock h (fun () ->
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
                      message_id = next_fake_message_id ();
                      driver = driver_name;
                      sent_at_s;
                    }
                  in
                  h.sent_rev <- (receipt, msg) :: h.sent_rev;
                  Ok receipt))
    in
    { driver_name; send }
end

let ensure_registered = Outbox.ensure_registered

module Driver = struct
  module type S = sig
    type driver

    val driver_name : string
    val send : driver -> message -> (receipt, error) result
    val to_mail : driver -> t
  end

  let make ~driver_name ~send =
    let validated_send msg =
      match validate_message msg with
      | Error _ as err -> err
      | Ok () -> send msg
    in
    { driver_name; send = validated_send }
end
