let () =
  let atom = Csexp.Atom "spike-dev-ready" in
  print_endline (Csexp.to_string atom)
