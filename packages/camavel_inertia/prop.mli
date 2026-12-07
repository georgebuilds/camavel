(** Typed Inertia v3 prop wrappers for always, optional, deferred,
    shallow-merged, deep-merged, and infinite-scroll props. *)

(** {1 Types} *)

type merge_strategy = Append | Prepend
type scroll_page = Int of int | Cursor of string

type scroll_meta = {
  page_name : string;
  previous_page : scroll_page option;
  next_page : scroll_page option;
  current_page : scroll_page option;
  reset : bool;
}

type t

(** {1 Prop constructors} *)

val always : Yojson.Safe.t -> t
(** Included in every full render and every partial reload, even when omitted
    from [X-Inertia-Partial-Data] or listed in [X-Inertia-Partial-Except]. *)

val always_contract : 'a Camavel_shared.Contract.t -> 'a -> t

val optional : (unit -> Yojson.Safe.t) -> t
(** Evaluated only on matching partial reloads requesting this key via
    [X-Inertia-Partial-Data] or [X-Inertia-Reset] (and not excluded by
    [X-Inertia-Partial-Except]). Equivalent to legacy [~lazy_props]. *)

val optional_contract : 'a Camavel_shared.Contract.t -> (unit -> 'a) -> t

val defer : ?group:string -> (unit -> Yojson.Safe.t) -> t
(** Deferred prop (default [group = "default"]). Omitted from [props] on initial
    load with [0] thunk evaluations and advertised in top-level
    [deferredProps.<group>]. Evaluated once on matching partial reloads when
    requested via [X-Inertia-Partial-Data] or [X-Inertia-Reset] and not excluded
    by [X-Inertia-Partial-Except]. *)

val defer_contract :
  ?group:string -> 'a Camavel_shared.Contract.t -> (unit -> 'a) -> t

val merge :
  ?strategy:merge_strategy ->
  ?match_on:string list ->
  ?defer_group:string ->
  (unit -> Yojson.Safe.t) ->
  t
(** Shallow array/object merge prop. Emits the prop key in [mergeProps]
    ([Append], default) or [prependProps] ([Prepend]) and emits
    ["<key>.<field>"] entries in [matchPropsOn] for each entry in [match_on].
    When [defer_group = Some g], also defers initial evaluation into group [g].
    When the prop key is present in [X-Inertia-Reset], the server omits the key
    from [mergeProps], [prependProps], and [matchPropsOn] so the client resets
    instead of merging. *)

val merge_contract :
  ?strategy:merge_strategy ->
  ?match_on:string list ->
  ?defer_group:string ->
  'a Camavel_shared.Contract.t ->
  (unit -> 'a) ->
  t

val deep_merge :
  ?match_on:string list -> ?defer_group:string -> (unit -> Yojson.Safe.t) -> t
(** Deep recursive merge prop emitting top-level [deepMergeProps] (plus
    [matchPropsOn] when [match_on] is non-empty). Suppressed on
    [X-Inertia-Reset]. *)

val deep_merge_contract :
  ?match_on:string list ->
  ?defer_group:string ->
  'a Camavel_shared.Contract.t ->
  (unit -> 'a) ->
  t

val scroll :
  ?match_on:string list ->
  ?defer_group:string ->
  meta:(reset:bool -> scroll_meta) ->
  (unit -> Yojson.Safe.t) ->
  t
(** Infinite-scroll prop emitting [scrollProps.<key>] metadata
    ([{ pageName, previousPage, nextPage, currentPage, reset }]) and selecting
    [mergeProps] vs [prependProps] from request header
    [X-Inertia-Infinite-Scroll-Merge-Intent] (["prepend"] -> [prependProps],
    ["append"] or absent -> [mergeProps], suppressed when key is in
    [X-Inertia-Reset]). *)

val scroll_contract :
  ?match_on:string list ->
  ?defer_group:string ->
  meta:(reset:bool -> scroll_meta) ->
  'a Camavel_shared.Contract.t ->
  (unit -> 'a) ->
  t

val uses_bigint : t -> bool
(** True when constructed via a [*_contract] helper whose [Contract.t] contains
    [Contract.int64_bigint]. *)

(**/**)

module Internal : sig
  type kind =
    | Always of Yojson.Safe.t
    | Optional of (unit -> Yojson.Safe.t)
    | Defer of { group : string; thunk : unit -> Yojson.Safe.t }
    | Merge of {
        strategy : merge_strategy;
        match_on : string list;
        defer_group : string option;
        thunk : unit -> Yojson.Safe.t;
      }
    | Deep_merge of {
        match_on : string list;
        defer_group : string option;
        thunk : unit -> Yojson.Safe.t;
      }
    | Scroll of {
        match_on : string list;
        defer_group : string option;
        meta : reset:bool -> scroll_meta;
        thunk : unit -> Yojson.Safe.t;
      }

  val kind : t -> kind
  val scroll_meta_to_yojson : scroll_meta -> Yojson.Safe.t
end
