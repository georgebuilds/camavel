(* MIT License. Zero-PPX HTML5, route, CSRF, and HTMX substrate for Camavel. *)

include Html
module Hx = Hx

let hx_get = Hx.get
let hx_post = Hx.post
let hx_put = Hx.put
let hx_patch = Hx.patch
let hx_delete = Hx.delete
let hx_target = Hx.target
let hx_swap = Hx.swap
let hx_select = Hx.select
let hx_push_url = Hx.push_url
let is_htmx = Hx.is_htmx
let is_htmx_boosted = Hx.is_boosted
let is_htmx_fragment = Hx.is_fragment_request

module Layout = Layout
module Forms = Forms
