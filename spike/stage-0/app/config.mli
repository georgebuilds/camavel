module Secret : sig
  type t

  val of_string : string -> t
  val expose_for_crypto : t -> string
  val pp : Format.formatter -> t -> unit
end

module Database_url : sig
  type t

  val of_string : string -> t
  val to_uri : t -> Uri.t
  val pp : Format.formatter -> t -> unit
end

type t = {
  host : string;
  port : int;
  database_url : Database_url.t;
  app_key : Secret.t;
  secure_cookies : bool;
  allowed_origins : string list;
  asset_version : string;
  dev_vite_origin : string option;
  public_dir : string;
}

val from_env : unit -> t
val make_test : ?database_url:string -> ?asset_version:string -> ?public_dir:string -> unit -> t
