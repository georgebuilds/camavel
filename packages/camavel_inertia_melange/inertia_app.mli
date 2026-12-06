(** Typed Inertia v3 page registry and React 19 [createRoot] mount helper. *)

(** {1 Types and operations} *)

type page_entry

val page :
  name:string ->
  contract:'props Camavel_shared.Contract.t ->
  (props:'props -> page:'props Inertia_page.t -> React.element) ->
  page_entry
(** Wraps a typed Melange page view into a React component that decodes live
    [usePage()] props via [Contract_melange.decode] on every render, displaying
    an accessible [data-testid="inertia-contract-error"] alert if a wire payload
    violates [contract]. *)

val component_of_entry : page_entry -> Js.Json.t React.component
(** Returns the wrapped React page component for testing or custom resolvers. *)

val mount : ?id:string -> page_entry list -> unit
(** Calls [@inertiajs/react]'s [createInertiaApp] against [<div id="app">] and
    mounts via [ReactDOM.Client.createRoot]. *)
