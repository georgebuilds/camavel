(** Sanctum-style personal access tokens for Camavel.

    [camavel_sanctum] is an official optional package. It adds bearer-token
    authentication, abilities, expiry, and token management to an application
    that depends on it, without changing [Camavel_http.Session.Principal.t] or
    any handler signature in the core framework.

    The scaffold pull request ships the package and its release plumbing.
    {!module:Token} and {!module:Bearer} add token generation, checksums,
    hashing, and strict header parsing. The authenticating middleware follows in
    a later pull request. *)

(** {1 Modules} *)

module Token = Token
module Bearer = Bearer
module Store = Store
