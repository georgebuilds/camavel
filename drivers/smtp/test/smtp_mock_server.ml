(* MIT License. In-process Eio RFC 5321 SMTP mock server with deterministic TLS framing simulator. *)

module Tls_transport = Camavel_driver_smtp.Tls_transport
module Mime_builder = Camavel_driver_smtp.Mime_builder

type session_transcript = {
  ehlo_before_tls : string option;
  ehlo_after_tls : string option;
  tls_upgraded : bool;
  authenticated_user : string option;
  mail_from : string option;
  rcpt_to : string list;
  raw_wire_data : string option;
  unstuffed_mime : string option;
  quit_received : bool;
}

type fault_mode =
  | Normal
  | Omit_starttls_capability
  | Inject_pipelined_bytes_after_starttls_220 of string
  | Reject_auth_535
  | Reject_rcpt_550 of string
  | Stall_quit
  | Transient_421_on_data

module Xor_flow = struct
  type t = { inner : Tls_transport.flow; mask : int }

  let create ~mask inner = { inner; mask }

  let xor_cstruct_inplace ~mask cs =
    for i = 0 to Cstruct.length cs - 1 do
      let b = Cstruct.get_uint8 cs i in
      Cstruct.set_uint8 cs i (b lxor mask)
    done

  let read_methods = []

  let single_read t dst =
    let n = Eio.Flow.single_read t.inner dst in
    xor_cstruct_inplace ~mask:t.mask (Cstruct.sub dst 0 n);
    n

  let single_write t bufs =
    let masked =
      List.map
        (fun cs ->
          let copy = Cstruct.create (Cstruct.length cs) in
          Cstruct.blit cs 0 copy 0 (Cstruct.length cs);
          xor_cstruct_inplace ~mask:t.mask copy;
          copy)
        bufs
    in
    Eio.Flow.single_write t.inner masked

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src
  let shutdown t cmd = Eio.Flow.shutdown t.inner cmd
  let close t = Eio.Resource.close t.inner
end

let xor_handler :
    ( Xor_flow.t,
      [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] )
    Eio.Resource.handler =
  Eio.Resource.handler
    [
      Eio.Resource.H (Eio.Flow.Pi.Source, (module Xor_flow));
      Eio.Resource.H (Eio.Flow.Pi.Sink, (module Xor_flow));
      Eio.Resource.H (Eio.Flow.Pi.Shutdown, (module Xor_flow));
      Eio.Resource.H (Eio.Resource.Close, Xor_flow.close);
    ]

let wrap_xor ~mask inner : Tls_transport.flow =
  Eio.Resource.T (Xor_flow.create ~mask inner, xor_handler)

let read_exact_banner flow expected =
  let len = String.length expected in
  let buf = Cstruct.create len in
  let rec loop off =
    if off >= len then true
    else
      match Eio.Flow.single_read flow (Cstruct.sub buf off (len - off)) with
      | n -> loop (off + n)
      | exception End_of_file -> false
  in
  if loop 0 then String.equal (Cstruct.to_string buf) expected else false

let client_banner = "CAMAVEL_SIM_TLS_CLIENT_HELLO\n"
let server_banner = "CAMAVEL_SIM_TLS_SERVER_HELLO\n"

let simulated_tls_pair () =
  let mask = 0x5A in
  let client_upgrader : Tls_transport.upgrader =
   fun ~sw:_ ~host:_ flow ->
    try
      Eio.Flow.copy_string client_banner flow;
      if read_exact_banner flow server_banner then Ok (wrap_xor ~mask flow)
      else Error "Simulated TLS server banner mismatch"
    with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | exn -> Error (Printexc.to_string exn)
  in
  let server_upgrader (flow : Tls_transport.flow) : Tls_transport.flow =
    if not (read_exact_banner flow client_banner) then
      failwith "Simulated TLS client banner mismatch";
    Eio.Flow.copy_string server_banner flow;
    wrap_xor ~mask flow
  in
  (client_upgrader, server_upgrader)

type t = {
  port : int;
  client_upgrader : Tls_transport.upgrader;
  mutex : Mutex.t;
  mutable sessions_rev : session_transcript list;
}

let strip_cr s =
  let n = String.length s in
  if n > 0 && s.[n - 1] = '\r' then String.sub s 0 (n - 1) else s

let extract_bracket_addr arg =
  match (String.index_opt arg '<', String.rindex_opt arg '>') with
  | Some i, Some j when j > i -> String.sub arg (i + 1) (j - i - 1)
  | _ -> String.trim arg

let handle_connection ~implicit_tls ~expected_auth ~fault ~server_upgrader
    ~record_session raw_socket =
  let raw_flow = (raw_socket :> Tls_transport.flow) in
  let ehlo_before_tls = ref None in
  let ehlo_after_tls = ref None in
  let tls_upgraded = ref false in
  let authenticated_user = ref None in
  let mail_from = ref None in
  let rcpt_to_rev = ref [] in
  let raw_wire_data = ref None in
  let unstuffed_mime = ref None in
  let quit_received = ref false in
  let snapshot () =
    {
      ehlo_before_tls = !ehlo_before_tls;
      ehlo_after_tls = !ehlo_after_tls;
      tls_upgraded = !tls_upgraded;
      authenticated_user = !authenticated_user;
      mail_from = !mail_from;
      rcpt_to = List.rev !rcpt_to_rev;
      raw_wire_data = !raw_wire_data;
      unstuffed_mime = !unstuffed_mime;
      quit_received = !quit_received;
    }
  in
  Fun.protect
    ~finally:(fun () -> record_session (snapshot ()))
    (fun () ->
      let flow =
        if implicit_tls then (
          let tls = server_upgrader raw_flow in
          tls_upgraded := true;
          tls)
        else raw_flow
      in
      let send f s = Eio.Flow.copy_string (s ^ "\r\n") f in
      let cur_flow = ref flow in
      let cur_br = ref (Eio.Buf_read.of_flow ~max_size:65_536 flow) in
      send !cur_flow "220 mock.smtp.local ESMTP CamavelMock";
      let rec loop () =
        match Eio.Buf_read.line !cur_br with
        | exception End_of_file -> ()
        | raw_line ->
            let line = strip_cr raw_line in
            let upper = String.uppercase_ascii line in
            if String.starts_with ~prefix:"EHLO " upper then (
              let domain =
                String.trim (String.sub line 5 (String.length line - 5))
              in
              if !tls_upgraded then ehlo_after_tls := Some domain
              else ehlo_before_tls := Some domain;
              let caps =
                [ "250-mock.smtp.local" ]
                @ (if (not !tls_upgraded) && fault <> Omit_starttls_capability
                   then [ "250-STARTTLS" ]
                   else [])
                @ [ "250 AUTH PLAIN" ]
              in
              List.iter (send !cur_flow) caps;
              loop ())
            else if String.equal upper "STARTTLS" then (
              match fault with
              | Inject_pipelined_bytes_after_starttls_220 injected ->
                  Eio.Flow.copy_string
                    ("220 2.0.0 Ready to start TLS\r\n" ^ injected)
                    !cur_flow;
                  (* Client is expected to abort without upgrading TLS *)
                  ()
              | _ ->
                  send !cur_flow "220 2.0.0 Ready to start TLS";
                  let upgraded = server_upgrader !cur_flow in
                  tls_upgraded := true;
                  cur_flow := upgraded;
                  cur_br := Eio.Buf_read.of_flow ~max_size:65_536 upgraded;
                  loop ())
            else if String.starts_with ~prefix:"AUTH PLAIN " upper then
              let b64 =
                String.trim (String.sub line 11 (String.length line - 11))
              in
              match fault with
              | Reject_auth_535 ->
                  send !cur_flow "535 5.7.8 Authentication credentials invalid";
                  loop ()
              | _ -> (
                  match Base64.decode b64 with
                  | Error _ ->
                      send !cur_flow "535 5.7.8 Invalid Base64";
                      loop ()
                  | Ok decoded -> (
                      match String.split_on_char '\x00' decoded with
                      | [ _; user; pass ] -> (
                          match expected_auth with
                          | Some (eu, ep)
                            when not (String.equal eu user && Eqaf.equal ep pass)
                            ->
                              send !cur_flow
                                "535 5.7.8 Authentication credentials invalid";
                              loop ()
                          | _ ->
                              authenticated_user := Some user;
                              send !cur_flow
                                "235 2.7.0 Authentication successful";
                              loop ())
                      | _ ->
                          send !cur_flow "535 5.7.8 Malformed AUTH PLAIN";
                          loop ()))
            else if String.starts_with ~prefix:"MAIL FROM:" upper then (
              let addr =
                extract_bracket_addr
                  (String.sub line 10 (String.length line - 10))
              in
              mail_from := Some addr;
              send !cur_flow "250 2.1.0 OK";
              loop ())
            else if String.starts_with ~prefix:"RCPT TO:" upper then (
              let addr =
                extract_bracket_addr
                  (String.sub line 8 (String.length line - 8))
              in
              match fault with
              | Reject_rcpt_550 bad when String.equal bad addr ->
                  send !cur_flow "550 5.1.1 User unknown";
                  loop ()
              | _ ->
                  rcpt_to_rev := addr :: !rcpt_to_rev;
                  send !cur_flow "250 2.1.5 OK";
                  loop ())
            else if String.equal upper "DATA" then (
              send !cur_flow "354 End data with <CR><LF>.<CR><LF>";
              let buf = Buffer.create 1024 in
              let rec read_data () =
                match Eio.Buf_read.line !cur_br with
                | exception End_of_file -> ()
                | dline ->
                    let clean = strip_cr dline in
                    if String.equal clean "." then ()
                    else (
                      Buffer.add_string buf clean;
                      Buffer.add_string buf "\r\n";
                      read_data ())
              in
              read_data ();
              let raw = Buffer.contents buf in
              raw_wire_data := Some raw;
              unstuffed_mime := Some (Mime_builder.dot_unstuff raw);
              match fault with
              | Transient_421_on_data ->
                  send !cur_flow "421 4.4.2 Service temporarily unavailable";
                  ()
              | _ ->
                  send !cur_flow "250 2.0.0 Queued as mock_msg_1";
                  loop ())
            else if String.equal upper "QUIT" then (
              quit_received := true;
              if fault = Stall_quit then Eio.Fiber.await_cancel ();
              send !cur_flow "221 2.0.0 Bye")
            else (
              send !cur_flow "500 Command unrecognized";
              loop ())
      in
      loop ())

let with_server ~sw ~net ?(implicit_tls = false) ?expected_auth
    ?(fault = Normal) () fn =
  let _ = sw in
  Eio.Switch.run @@ fun server_sw ->
  let socket =
    Eio.Net.listen net ~sw:server_sw ~reuse_addr:true ~backlog:32
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr socket with
    | `Tcp (_, p) -> p
    | _ -> failwith "Expected TCP listening socket"
  in
  let client_upgrader, server_upgrader = simulated_tls_pair () in
  let state =
    { port; client_upgrader; mutex = Mutex.create (); sessions_rev = [] }
  in
  let record_session s =
    Mutex.lock state.mutex;
    Fun.protect
      ~finally:(fun () -> Mutex.unlock state.mutex)
      (fun () -> state.sessions_rev <- s :: state.sessions_rev)
  in
  Eio.Fiber.fork_daemon ~sw:server_sw (fun () ->
      Eio.Net.run_server socket
        ~on_error:(fun _ -> ())
        (fun conn _addr ->
          handle_connection ~implicit_tls ~expected_auth ~fault ~server_upgrader
            ~record_session conn));
  fn state

let port t = t.port
let client_tls_upgrader t = t.client_upgrader

let sessions t =
  Mutex.lock t.mutex;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock t.mutex)
    (fun () -> List.rev t.sessions_rev)
