(** In-process stateful HTTP, Inertia v3, and HTMX 2 test client exercising
    routers and middleware without binding TCP sockets. *)

type t

type inertia_page = {
  component : string;
  props : Yojson.Safe.t;
  shared_props : string list;
  url : string;
  version : string;
  flash : Yojson.Safe.t option;
  big_integers : bool;
  preserve_big_integers : bool;
}

type test_response = {
  status : int;
  headers : (string * string) list;
  body : string;
}

val make :
  sw:Eio.Switch.t ->
  ?base_origin:string ->
  (Camavel_http.Request.t -> Camavel_http.Response.t) ->
  t
(** Creates a stateful in-process client with an empty cookie jar and default
    [base_origin] ["http://127.0.0.1:8000"]. Automatically parses [Set-Cookie]
    headers (including [XSRF-TOKEN] and session cookies) across calls. *)

val set_cookie : t -> name:string -> value:string -> unit
val cookie : t -> string -> string option
val xsrf_token : t -> string option
val clear_cookies : t -> unit

val request :
  t ->
  ?headers:(string * string) list ->
  ?body:string ->
  ?with_csrf:bool ->
  Camavel_shared.Route.Method.t ->
  string ->
  test_response
(** Sends an in-process request. When [with_csrf] is [true] (default on mutating
    methods), attaches [Origin: <base_origin>] and [X-XSRF-Token] from the
    cookie jar unless explicitly overridden. *)

val get : t -> ?headers:(string * string) list -> string -> test_response

val post_json :
  t ->
  ?headers:(string * string) list ->
  ?with_csrf:bool ->
  string ->
  Yojson.Safe.t ->
  test_response

val patch_json :
  t ->
  ?headers:(string * string) list ->
  ?with_csrf:bool ->
  string ->
  Yojson.Safe.t ->
  test_response

val post_form :
  t ->
  ?headers:(string * string) list ->
  ?with_csrf:bool ->
  string ->
  (string * string) list ->
  test_response

val patch_form :
  t ->
  ?headers:(string * string) list ->
  ?with_csrf:bool ->
  string ->
  (string * string) list ->
  test_response

(** {1 Inertia v3 helpers} *)

val get_inertia :
  t ->
  ?version:string ->
  ?partial_component:string ->
  ?partial_data:string list ->
  ?partial_except:string list ->
  ?reset:string list ->
  string ->
  test_response

val patch_inertia :
  t ->
  ?version:string ->
  ?error_bag:string ->
  ?with_csrf:bool ->
  string ->
  Yojson.Safe.t ->
  test_response

val post_inertia :
  t ->
  ?version:string ->
  ?error_bag:string ->
  ?with_csrf:bool ->
  string ->
  Yojson.Safe.t ->
  test_response

(** {1 HTMX 2 helpers} *)

val get_htmx : t -> ?target:string -> string -> test_response

val post_htmx_form :
  t ->
  ?target:string ->
  ?with_csrf:bool ->
  string ->
  (string * string) list ->
  test_response

val patch_htmx_form :
  t ->
  ?target:string ->
  ?with_csrf:bool ->
  string ->
  (string * string) list ->
  test_response

(** {1 Multipart upload and DELETE helpers} *)

type multipart_part =
  | Field_part of { name : string; value : string }
  | File_part of {
      name : string;
      filename : string;
      content_type : string option;
      content : string;
    }

val encode_multipart :
  ?boundary:string -> multipart_part list -> string * string
(** Returns [(content_type_header, encoded_body)] formatted with CRLF
    boundaries. *)

val post_multipart :
  t ->
  ?headers:(string * string) list ->
  ?boundary:string ->
  ?with_csrf:bool ->
  string ->
  multipart_part list ->
  test_response

val post_inertia_multipart :
  t ->
  ?version:string ->
  ?error_bag:string ->
  ?boundary:string ->
  ?with_csrf:bool ->
  string ->
  multipart_part list ->
  test_response

val post_htmx_multipart :
  t ->
  ?target:string ->
  ?boundary:string ->
  ?with_csrf:bool ->
  string ->
  multipart_part list ->
  test_response

val delete :
  t ->
  ?headers:(string * string) list ->
  ?with_csrf:bool ->
  string ->
  test_response

val delete_inertia :
  t -> ?version:string -> ?with_csrf:bool -> string -> test_response

val delete_htmx :
  t -> ?target:string -> ?with_csrf:bool -> string -> test_response

(** {1 Typed Route.t helpers} *)

val get_route :
  t ->
  ?headers:(string * string) list ->
  ('params, _) Camavel_shared.Route.t ->
  'params ->
  test_response

val post_route_json :
  t ->
  ?headers:(string * string) list ->
  ?with_csrf:bool ->
  ('params, _) Camavel_shared.Route.t ->
  'params ->
  Yojson.Safe.t ->
  test_response

val patch_route_json :
  t ->
  ?headers:(string * string) list ->
  ?with_csrf:bool ->
  ('params, _) Camavel_shared.Route.t ->
  'params ->
  Yojson.Safe.t ->
  test_response

val post_route_form :
  t ->
  ?headers:(string * string) list ->
  ?with_csrf:bool ->
  ('params, _) Camavel_shared.Route.t ->
  'params ->
  (string * string) list ->
  test_response

val patch_route_form :
  t ->
  ?headers:(string * string) list ->
  ?with_csrf:bool ->
  ('params, _) Camavel_shared.Route.t ->
  'params ->
  (string * string) list ->
  test_response

val delete_route :
  t ->
  ?headers:(string * string) list ->
  ?with_csrf:bool ->
  ('params, _) Camavel_shared.Route.t ->
  'params ->
  test_response

val get_route_inertia :
  t ->
  ?version:string ->
  ?partial_component:string ->
  ?partial_data:string list ->
  ?partial_except:string list ->
  ?reset:string list ->
  ('params, _) Camavel_shared.Route.t ->
  'params ->
  test_response

val post_route_inertia :
  t ->
  ?version:string ->
  ?error_bag:string ->
  ?with_csrf:bool ->
  ('params, _) Camavel_shared.Route.t ->
  'params ->
  Yojson.Safe.t ->
  test_response

val patch_route_inertia :
  t ->
  ?version:string ->
  ?error_bag:string ->
  ?with_csrf:bool ->
  ('params, _) Camavel_shared.Route.t ->
  'params ->
  Yojson.Safe.t ->
  test_response

val delete_route_inertia :
  t ->
  ?version:string ->
  ?with_csrf:bool ->
  ('params, _) Camavel_shared.Route.t ->
  'params ->
  test_response

val follow_redirect :
  t ->
  ?as_inertia:bool ->
  ?version:string ->
  ?max_hops:int ->
  test_response ->
  test_response

(** {1 Decoders and Alcotest-compatible assertions} *)

val parse_inertia_page : test_response -> (inertia_page, string) result
(** Parses either an [X-Inertia: true] JSON response body or the embedded
    [<script type="application/json" data-page="app">] payload from an initial
    HTML response. *)

val assert_status : int -> test_response -> unit
val assert_header : string -> string -> test_response -> unit
val assert_inertia_component : string -> test_response -> inertia_page

val assert_inertia_error :
  ?bag:string -> field:string -> substring:string -> test_response -> unit

val assert_inertia_flash :
  key:string -> expected:string -> test_response -> unit

val assert_html_contains : string -> test_response -> unit
val assert_html_not_contains : string -> test_response -> unit
