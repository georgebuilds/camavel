type config = {
  uri : Uri.t;
  max_size : int;
  connect_timeout_s : float;
  checkout_timeout_s : float;
}

val default_config : Uri.t -> config
