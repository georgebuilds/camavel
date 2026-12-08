(** Public umbrella module for Camavel's direct-style Cohttp-eio HTTP engine,
    GADT router, sessions, CSRF, signed temporary URLs, webhook signatures,
    multipart uploads, and codegen. *)

(** {1 Modules and types} *)

module Method = Method
module Status = Status
module Headers = Headers
module Body = Body
module Secret = Secret
module Signed_url = Signed_url
module Webhook_sig = Webhook_sig

exception Payload_too_large of { max_bytes : int; observed_bytes : int }

module Request = Request
module Response = Response

type handler = Middleware.handler

module Middleware = Middleware
module Fd_import = Fd_import
module Server = Server
module Static = Static
module Client = Client
module Field_errors = Field_errors
module Session = Session
module Session_store = Session_store
module Csrf = Csrf
module Trusted_proxy = Trusted_proxy
module Security = Security
module Deadline = Deadline
module Router = Router
module Contract_yojson = Contract_yojson
module Contract_ts = Contract_ts
module Accept_language = Accept_language
module Mime_sniff = Mime_sniff
module Content_disposition = Content_disposition
module Multipart = Multipart
module Rate_limit = Rate_limit
module Realtime = Realtime
