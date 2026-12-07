(* MIT License. Public umbrella module for camavel_inertia_melange. *)

module Contract_melange = Contract_melange
module Dom_attrs = Dom_attrs
module Page = Inertia_page

let use_page_raw = Inertia_page.use_page_raw
let use_page = Inertia_page.use_page
let use_page_exn = Inertia_page.use_page_exn

module Form_data = Inertia_router.Form_data
module Router = Inertia_router.Router
module Form = Inertia_form.Form
module Precognition_form = Inertia_form.Precognition_form

let use_form = Inertia_form.use_form
let use_precognition_form = Inertia_form.use_precognition_form

module Head = Inertia_components.Head
module Link = Inertia_components.Link
module Deferred = Inertia_components.Deferred
module App = Inertia_app
