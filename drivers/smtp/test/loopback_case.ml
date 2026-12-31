let denied =
  lazy
    (let socket = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
     Fun.protect
       ~finally:(fun () -> Unix.close socket)
       (fun () ->
         match
           Unix.bind socket (Unix.ADDR_INET (Unix.inet_addr_loopback, 0))
         with
         | () -> false
         | exception Unix.Unix_error (Unix.EPERM, _, _) -> true))

let test_case name speed fn =
  Alcotest.test_case name speed (fun () ->
      if Lazy.force denied then Alcotest.skip () else fn ())
