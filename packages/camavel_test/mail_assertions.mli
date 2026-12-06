(** In-memory Alcotest assertions over [Camavel.Mail.Fake] deliveries. *)

(** {1 API} *)

val assert_nothing_sent : Camavel.Mail.Fake.handle -> unit
val assert_sent_count : int -> Camavel.Mail.Fake.handle -> unit

val assert_sent_to :
  ?include_cc_bcc:bool ->
  ?subject_contains:string ->
  email:string ->
  Camavel.Mail.Fake.handle ->
  Camavel.Mail.message
(** Asserts at least one message includes [email] (case-folded ASCII) in [to_]
    (or in [to_], [cc], or [bcc] when [include_cc_bcc = true]), optionally
    matching [subject_contains], and returns the latest match. *)

val assert_not_sent_to : email:string -> Camavel.Mail.Fake.handle -> unit
(** Asserts no message includes [email] in [to_], [cc], or [bcc]. *)

val assert_mailable_sent :
  ?include_cc_bcc:bool ->
  'a Camavel.Mail.Mailable.t ->
  ?to_email:string ->
  Camavel.Mail.Fake.handle ->
  Camavel.Mail.message list
(** Filters captured messages by ["X-Camavel-Mailable" = mailable.name] (and
    optional [to_email]); fails with a diagnostic summary of sent mailables when
    the matching list is empty. *)

val assert_both_bodies_present : Camavel.Mail.message -> unit
(** Verifies [html_body = Some html] with non-empty [html] starting with
    ["<!DOCTYPE html>"], non-empty [text_body], and zero raw ['\r\n'] injection
    sequences in [subject] or headers. *)

val extract_action_links :
  Camavel.Mail.message -> Camavel.Mail.Capture_driver.extracted_link list

val find_link_matching : substring:string -> Camavel.Mail.message -> string
(** Extracts action URLs via [Capture_driver.extract_links] and returns the
    first URL containing [substring], or fails the Alcotest check listing all
    discovered URLs. *)
