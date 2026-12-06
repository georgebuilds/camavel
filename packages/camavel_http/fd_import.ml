type error =
  | Unsupported_platform
  | Invalid_env_value of { var : string; raw : string }
  | Not_a_valid_fd of { fd_num : int; unix_error : Unix.error }
  | Not_a_socket of { fd_num : int; unix_error : Unix.error }

let default_listen_fd_var = "CAMAVEL_LISTEN_FD"
let default_ready_fd_var = "CAMAVEL_READY_FD"

let pp_error fmt = function
  | Unsupported_platform ->
      Format.pp_print_string fmt
        "inherited file descriptors require a POSIX platform"
  | Invalid_env_value { var; raw } ->
      Format.fprintf fmt "invalid non-negative integer descriptor in %s: %S" var
        raw
  | Not_a_valid_fd { fd_num; unix_error } ->
      Format.fprintf fmt "descriptor %d is not open (%s)" fd_num
        (Unix.error_message unix_error)
  | Not_a_socket { fd_num; unix_error } ->
      Format.fprintf fmt "descriptor %d is not a socket (%s)" fd_num
        (Unix.error_message unix_error)

let unsafe_fd_of_int (fd_num : int) : Unix.file_descr =
  (Obj.magic fd_num : Unix.file_descr)

let parse_fd_env var =
  if not Sys.unix then Error Unsupported_platform
  else
    match Sys.getenv_opt var with
    | None -> Ok None
    | Some raw -> (
        let trimmed = String.trim raw in
        if String.equal trimmed "" then Ok None
        else
          match int_of_string_opt trimmed with
          | Some n when n >= 0 -> Ok (Some n)
          | _ -> Error (Invalid_env_value { var; raw }))

let listening_socket_from_env ?(var = default_listen_fd_var) () =
  match parse_fd_env var with
  | Error _ as err -> err
  | Ok None -> Ok None
  | Ok (Some fd_num) -> (
      let fd = unsafe_fd_of_int fd_num in
      match Unix.fstat fd with
      | exception Unix.Unix_error (unix_error, _, _) ->
          Error (Not_a_valid_fd { fd_num; unix_error })
      | _ -> (
          match Unix.getsockname fd with
          | exception Unix.Unix_error (unix_error, _, _) ->
              Error (Not_a_socket { fd_num; unix_error })
          | _ -> Ok (Some fd)))

let ready_pipe_from_env ?(var = default_ready_fd_var) () =
  match parse_fd_env var with
  | Error _ as err -> err
  | Ok None -> Ok None
  | Ok (Some fd_num) -> (
      let fd = unsafe_fd_of_int fd_num in
      match Unix.fstat fd with
      | exception Unix.Unix_error (unix_error, _, _) ->
          Error (Not_a_valid_fd { fd_num; unix_error })
      | _ -> Ok (Some fd))

let signal_ready_and_close fd =
  let msg = "READY\n" in
  let len = String.length msg in
  let rec write_all off =
    if off < len then
      match Unix.write_substring fd msg off (len - off) with
      | n when n > 0 -> write_all (off + n)
      | _ -> ()
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> write_all off
      | exception Unix.Unix_error _ -> ()
  in
  write_all 0;
  try Unix.close fd with Unix.Unix_error _ -> ()
