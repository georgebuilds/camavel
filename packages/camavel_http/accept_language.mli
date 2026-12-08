(** Deterministic [Accept-Language] negotiation for JSON locale catalogs. *)

(** {1 Negotiation} *)

val supported_locales : string list
(** The catalogs shipped by the minimal starter: [["en_US"; "es"; "fr"]]. *)

val negotiate :
  ?supported:string list -> ?fallback:string -> string option -> string
(** [negotiate ?supported ?fallback header] selects one canonical entry from
    [supported] (default [supported_locales]). Language tags and ranges are
    matched case-insensitively, with underscores accepted as catalog separators.
    Exact locale matches outrank same-primary-language matches, which outrank
    [*]. Q-values select the winning candidate, ties use client range order and
    then server catalog order, and a more specific [q=0] range excludes that
    locale even when a wildcard is present.

    Missing, empty, malformed, or wholly unsupported headers return [fallback].
    The fallback defaults to [en_US] when supported, otherwise the first
    supported catalog. [supported] must not be empty and [fallback] must name
    one of its entries; violations raise [Invalid_argument]. *)
