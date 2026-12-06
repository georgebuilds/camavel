let rng_mutex = Mutex.create ()
let rng_ready = Atomic.make false

let ensure () =
  if not (Atomic.get rng_ready) then (
    Mutex.lock rng_mutex;
    Fun.protect
      ~finally:(fun () -> Mutex.unlock rng_mutex)
      (fun () ->
        if not (Atomic.get rng_ready) then (
          Mirage_crypto_rng_unix.use_default ();
          Atomic.set rng_ready true)))
