(* MIT License. Rules for a provider's list of extra trusted audiences. *)

let check audiences =
  if List.exists (fun audience -> String.trim audience = "") audiences then
    Error "has an empty entry"
  else if
    List.compare_lengths (List.sort_uniq String.compare audiences) audiences
    <> 0
  then Error "repeats an entry"
  else Ok ()

let parse raw =
  let audiences = List.map String.trim (String.split_on_char ',' raw) in
  if audiences = [ "" ] then Error "is blank"
  else Result.map (fun () -> audiences) (check audiences)
