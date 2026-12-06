(* Build-time generator packing tracked starter/ sources plus root .ocamlformat
   and LICENSE into a deterministic, lexicographically sorted OCaml manifest. *)

let excluded_dirs =
  [ "node_modules"; "dist"; "_build"; ".git"; "storage"; "build" ]

let excluded_files = [ ".DS_Store"; ".env"; ".merlin" ]

let is_excluded_file name =
  List.mem name excluded_files
  || Filename.check_suffix name ".sqlite"
  || Filename.check_suffix name ".sqlite3"
  || Filename.check_suffix name ".sqlite-wal"
  || Filename.check_suffix name ".sqlite-shm"
  || Filename.check_suffix name ".db-wal"
  || Filename.check_suffix name ".db-shm"

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () ->
      let len = in_channel_length ic in
      really_input_string ic len)

let rec walk ~root ~rel acc =
  let full = if rel = "" then root else Filename.concat root rel in
  let entries = Sys.readdir full in
  Array.sort String.compare entries;
  Array.fold_left
    (fun acc name ->
      let child_rel = if rel = "" then name else rel ^ "/" ^ name in
      let child_full = Filename.concat full name in
      let st = Unix.stat child_full in
      match st.st_kind with
      | Unix.S_DIR ->
          if List.mem name excluded_dirs then acc
          else if
            String.equal child_rel "public/build"
            || String.equal child_rel "test/cli"
          then acc
          else walk ~root ~rel:child_rel acc
      | Unix.S_REG ->
          if is_excluded_file name || String.equal child_rel "dune" then acc
          else (child_rel, read_file child_full) :: acc
      | _ -> acc)
    acc entries

let () =
  if Array.length Sys.argv <> 5 then (
    prerr_endline
      "usage: gen_starter_bundle <starter_dir> <ocamlformat_file> \
       <license_file> <output_ml>";
    exit 2);
  let starter_dir = Sys.argv.(1) in
  let ocamlformat_file = Sys.argv.(2) in
  let license_file = Sys.argv.(3) in
  let output_ml = Sys.argv.(4) in
  let entries =
    walk ~root:starter_dir ~rel:"" []
    |> List.cons (".ocamlformat", read_file ocamlformat_file)
    |> List.cons ("LICENSE", read_file license_file)
    |> List.sort (fun (a, _) (b, _) -> String.compare a b)
  in
  let oc = open_out_bin output_ml in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () ->
      output_string oc
        "type file_entry = { rel_path : string; contents : string }\n\n";
      output_string oc "let files : file_entry list =\n  [\n";
      List.iter
        (fun (rel_path, contents) ->
          Printf.fprintf oc "    { rel_path = %S; contents = %S };\n" rel_path
            contents)
        entries;
      output_string oc "  ]\n")
