(** Sanctum-style personal access tokens for Camavel.

    [camavel_sanctum] is an official optional package. It adds bearer-token
    authentication, abilities, expiry, and token management to an application
    that depends on it, without changing [Camavel_http.Session.Principal.t] or
    any handler signature in the core framework.

    This library is scaffolded empty in the first pull request. Later pull
    requests add [Camavel_sanctum.Token], [Camavel_sanctum.Bearer],
    [Camavel_sanctum.Store], [Camavel_sanctum.Credential], and the remaining
    modules described in the package guide. *)
