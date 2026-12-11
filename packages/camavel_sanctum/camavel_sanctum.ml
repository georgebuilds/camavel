(* MIT License. Sanctum-style personal access tokens for Camavel. *)

module Token = Token
module Bearer = Bearer
module Store = Store
module Prune = Prune
module Ability = Ability
module Credential = Credential
module Middleware = Middleware
module Rate = Rate

type 'env guarded = 'env Middleware.guarded

let requires = Middleware.requires
let token_scope = Middleware.token_scope
