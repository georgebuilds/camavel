type config = {
  uri : Uri.t;
  max_size : int;
  connect_timeout_s : float;
  checkout_timeout_s : float;
}

let default_config uri =
  { uri; max_size = 10; connect_timeout_s = 5.0; checkout_timeout_s = 5.0 }
