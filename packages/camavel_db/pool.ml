type config = {
  uri : Uri.t;
  max_size : int;
  connect_timeout_s : float;
  checkout_timeout_s : float;
}

let default_config ?(max_size = 10) uri =
  { uri; max_size; connect_timeout_s = 5.0; checkout_timeout_s = 5.0 }

type t = {
  dialect : Dialect.t;
  max_size : int;
  draining : bool Atomic.t;
  closed : bool Atomic.t;
}

let make_mock ~dialect ?(max_size = 4) () =
  {
    dialect;
    max_size;
    draining = Atomic.make false;
    closed = Atomic.make false;
  }

let dialect t = t.dialect
let max_size t = t.max_size
let is_draining t = Atomic.get t.draining
let drain t ~timeout_s:_ = Atomic.set t.draining true

let close t =
  Atomic.set t.draining true;
  Atomic.set t.closed true

let with_pool ~sw ~clock:_ ~stdenv:_ ~config fn =
  let dialect =
    match Dialect.of_uri config.uri with
    | Ok d -> d
    | Error msg -> invalid_arg ("Camavel_db.Pool.with_pool: " ^ msg)
  in
  let pool =
    {
      dialect;
      max_size = max 1 config.max_size;
      draining = Atomic.make false;
      closed = Atomic.make false;
    }
  in
  Eio.Switch.on_release sw (fun () -> Eio.Cancel.protect (fun () -> close pool));
  fn pool
