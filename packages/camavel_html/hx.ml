(* MIT License. HTMX 2 attribute helpers, request detectors, and response headers. *)

type swap =
  [ `Inner_html
  | `Outer_html
  | `Text_content
  | `Before_begin
  | `After_begin
  | `Before_end
  | `After_end
  | `Delete
  | `None
  | `Custom of string ]

let swap_to_string = function
  | `Inner_html -> "innerHTML"
  | `Outer_html -> "outerHTML"
  | `Text_content -> "textContent"
  | `Before_begin -> "beforebegin"
  | `After_begin -> "afterbegin"
  | `Before_end -> "beforeend"
  | `After_end -> "afterend"
  | `Delete -> "delete"
  | `None -> "none"
  | `Custom s -> s

let get r p = Html.attr "hx-get" (Camavel_shared.Route.url r p)
let post r p = Html.attr "hx-post" (Camavel_shared.Route.url r p)
let put r p = Html.attr "hx-put" (Camavel_shared.Route.url r p)
let patch r p = Html.attr "hx-patch" (Camavel_shared.Route.url r p)
let delete r p = Html.attr "hx-delete" (Camavel_shared.Route.url r p)
let target v = Html.attr "hx-target" v
let swap s = Html.attr "hx-swap" (swap_to_string s)
let select v = Html.attr "hx-select" v

let push_url = function
  | `Bool true -> Html.attr "hx-push-url" "true"
  | `Bool false -> Html.attr "hx-push-url" "false"
  | `Path p -> Html.attr "hx-push-url" p

let trigger v = Html.attr "hx-trigger" v
let vals_json v = Html.attr "hx-vals" v
let indicator v = Html.attr "hx-indicator" v
let disabled_elt v = Html.attr "hx-disabled-elt" v
let confirm v = Html.attr "hx-confirm" v
let boost b = Html.attr "hx-boost" (if b then "true" else "false")

let headers pairs =
  let buf = Buffer.create 64 in
  Buffer.add_char buf '{';
  List.iteri
    (fun idx (k, v) ->
      if idx > 0 then Buffer.add_char buf ',';
      Html.encode_json_string buf k;
      Buffer.add_char buf ':';
      Html.encode_json_string buf v)
    pairs;
  Buffer.add_char buf '}';
  Html.attr "hx-headers" (Buffer.contents buf)

let csrf_header tok =
  headers
    [ (Camavel_http.Csrf.header_name, Camavel_http.Csrf.token_to_string tok) ]

let header_is_true req name =
  match Camavel_http.Request.header req name with
  | Some v -> String.equal (String.lowercase_ascii (String.trim v)) "true"
  | None -> false

let is_htmx req = header_is_true req "HX-Request"
let is_boosted req = header_is_true req "HX-Boosted"
let is_fragment_request req = is_htmx req && not (is_boosted req)

let nonempty_header req name =
  match Camavel_http.Request.header req name with
  | Some v ->
      let trimmed = String.trim v in
      if String.length trimmed > 0 then Some trimmed else None
  | None -> None

let target_id req = nonempty_header req "HX-Target"
let trigger_name req = nonempty_header req "HX-Trigger-Name"

let with_redirect url resp =
  Camavel_http.Response.with_header "HX-Redirect" url resp

let with_retarget sel resp =
  Camavel_http.Response.with_header "HX-Retarget" sel resp

let with_reswap sw resp =
  Camavel_http.Response.with_header "HX-Reswap" (swap_to_string sw) resp
