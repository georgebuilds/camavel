(* A stand-in for the digestif library. The test chooses the code of each
   algorithm and time step. *)

let code : (string -> int64 -> int32) ref = ref (fun _ _ -> 0l)

module Make (Name : sig
  val name : string
end) =
struct
  (* The last byte is zero, so HOTP reads the code from the first four bytes. *)
  let hmac_string ~key:_ message =
    let mac = Bytes.make 20 '\000' in
    Bytes.set_int32_be mac 0 (!code Name.name (String.get_int64_be message 0));
    Bytes.to_string mac

  let digest_string s = s
  let to_raw_string s = s
  let to_hex s = s
end

module SHA1 = Make (struct
  let name = "SHA1"
end)

module SHA256 = Make (struct
  let name = "SHA256"
end)

module SHA512 = Make (struct
  let name = "SHA512"
end)
