(** HTML5 [data-*] and [data-testid] attribute helpers for [reason-react]
    elements. *)

(** {1 API} *)

val with_data : (string * string) list -> React.element -> React.element
(** Clones a React DOM or component element with additional HTML attributes
    (such as [("data-page-component", "Posts/Index")] or [("data-post-id", id)])
    via [React.cloneElement]. *)

val with_testid : string -> React.element -> React.element
(** Shorthand for [with_data [ ("data-testid", id) ]]. *)
