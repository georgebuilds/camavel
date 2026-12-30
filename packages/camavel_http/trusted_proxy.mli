(** CIDR reverse-proxy trust ruleset and right-to-left [X-Forwarded-*] client IP
    and scheme resolution. *)

(** {1 Types and operations} *)

type scheme = Http | Https

val scheme_to_string : scheme -> string

type parse_error = { token : string; reason : string }

type t
(** Immutable trusted-proxy ruleset holding normalized IPv4 prefixes, IPv6
    prefixes, and an explicit flag for local Unix domain stream sockets. *)

type resolved = {
  peer_ip : Ipaddr.t option;
  peer_trusted : bool;
  client_ip : string;
  client_ip_parsed : Ipaddr.t option;
  scheme : scheme;
  forwarded_host : string option;
}

val none : t
(** Does not trust any proxies (the safe framework default when
    [TRUSTED_PROXIES] is unset or empty). *)

val loopback_only : t
(** Trusts [127.0.0.0/8], [::1/128], and local ["unix"] sockets for local
    reverse-proxy testing. *)

val is_empty : t -> bool

val parse_csv : string -> (t, parse_error list) result
(** Parses a comma-separated list of IPv4 CIDRs (["10.0.0.0/8"]), bare IPv4
    addresses (normalized to ["/32"]), IPv6 CIDRs (["2001:db8::/32"]), bare IPv6
    addresses (normalized to ["/128"]), and optional literal ["unix"] (trusting
    Unix domain socket peers such as Caddy or [camavel dev] worker sockets).
    Accumulates all invalid tokens rather than stopping at the first error. *)

val to_canonical_strings : t -> string list
(** Deterministic sorted list of normalized CIDR strings (+ ["unix"] when set)
    used by [Camavel.Config.fingerprint]. *)

val normalize_ip : Ipaddr.t -> Ipaddr.t
(** Maps IPv4-mapped IPv6 addresses in [::ffff:0:0/96] to their canonical
    [Ipaddr.V4] representation so dual-stack listeners match IPv4 CIDR rules. *)

val parse_peer_addr : string -> [ `Ip of Ipaddr.t | `Unix | `Unknown ]
(** Extracts an IP address or Unix socket marker from [Request.client_addr],
    handling bare IPv4, ["ipv4:port"], bare IPv6, bracketed ["[ipv6]:port"],
    ["::ffff:a.b.c.d"], and ["unix"] / ["unix:..."] prefixes. *)

val is_trusted_ip : t -> Ipaddr.t -> bool
val is_trusted_peer : t -> string -> bool

val resolve : t -> Request.t -> resolved
(** Computes effective client IP and scheme:
    - When the immediate socket peer is not trusted by [t], ignores all
      [X-Forwarded-*] headers completely, returning the immediate peer address
      and [scheme = Http].
    - When the immediate socket peer is trusted, parses all [X-Forwarded-For]
      headers in wire order, walks hop entries right-to-left skipping trusted
      proxies, and selects the first non-trusted valid IP (or the leftmost valid
      IP when every hop is internal and trusted, falling back to peer address if
      all tokens are malformed). Resolves [X-Forwarded-Proto] from the rightmost
      trusted value (["https"] -> [Https], otherwise [Http]). *)

val attr_key : resolved Request.Attr.key

val middleware : t -> Middleware.t
(** Evaluates [resolve t req], attaches [resolved] under [attr_key], and updates
    [Request.client_addr] to [resolved.client_ip] while preserving raw socket
    peer provenance in [resolved.peer_ip]. *)

val throttle_key : string -> string
(** The identity that rate limits should count for a client address. An IPv6
    address maps to its [/64] network, because one client normally controls
    every address in it. IPv4 and IPv4-mapped addresses stay individual, and
    text that is not an address is returned unchanged. *)

val client_ip : Request.t -> string
val effective_scheme : Request.t -> scheme
val is_https : Request.t -> bool
val pp_parse_error : Format.formatter -> parse_error -> unit
