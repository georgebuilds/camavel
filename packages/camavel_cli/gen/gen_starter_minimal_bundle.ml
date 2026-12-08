(* Build-time generator packing the opt-in minimal starter overlay. The overlay
   is applied to the existing Vue, React, or Melange bundle only for --minimal. *)

let excluded_dirs = [ "node_modules"; "dist"; "_build"; ".git"; "build" ]
let excluded_files = [ ".DS_Store"; ".env"; ".merlin" ]

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let rec walk ~root ~rel acc =
  let full = if rel = "" then root else Filename.concat root rel in
  let entries = Sys.readdir full in
  Array.sort String.compare entries;
  Array.fold_left
    (fun acc name ->
      let child_rel = if rel = "" then name else rel ^ "/" ^ name in
      let child_full = Filename.concat full name in
      match (Unix.stat child_full).st_kind with
      | Unix.S_DIR ->
          if List.mem name excluded_dirs then acc
          else walk ~root ~rel:child_rel acc
      | Unix.S_REG ->
          if List.mem name excluded_files then acc
          else (child_rel, read_file child_full) :: acc
      | _ -> acc)
    acc entries

let () =
  if Array.length Sys.argv <> 3 then (
    prerr_endline "usage: gen_starter_minimal_bundle <overlay_dir> <output_ml>";
    exit 2);
  let entries = walk ~root:Sys.argv.(1) ~rel:"" [] |> List.sort compare in
  let oc = open_out_bin Sys.argv.(2) in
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
