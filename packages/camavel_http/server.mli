type bind =
  | Tcp of { host : string; port : int }
  | Unix_domain of string
  | Inherited_fd of { listen_fd : int; ready_fd : int option }

type config = { max_body_bytes : int; read_header_timeout_s : float }

val default_config : config
