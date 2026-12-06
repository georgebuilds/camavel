(* MIT License. Vite production manifest and dev server asset resolution. *)

type resolved_assets = {
  asset_version : string;
  entry_js : string;
  entry_css : string list;
  dev_vite_origin : string option;
}

type error =
  | Invalid_dev_origin of string
  | Manifest_missing of { searched_paths : string list }
  | Manifest_malformed of { path : string; detail : string }
  | Entry_not_found of { path : string; entry_key : string }

let error_to_string = function
  | Invalid_dev_origin raw ->
      Printf.sprintf
        "Invalid Vite dev origin %S: expected http:// or https:// URL with a \
         host"
        raw
  | Manifest_missing { searched_paths } ->
      Printf.sprintf "Vite manifest not found (searched: %s)"
        (String.concat ", " searched_paths)
  | Manifest_malformed { path; detail } ->
      Printf.sprintf "Malformed Vite manifest at %s: %s" path detail
  | Entry_not_found { path; entry_key } ->
      Printf.sprintf "Vite manifest at %s does not contain entry %S" path
        entry_key

let pp_error fmt err = Format.pp_print_string fmt (error_to_string err)

let normalize_dev_origin raw =
  let trimmed = String.trim raw in
  if trimmed = "" then Error (Invalid_dev_origin raw)
  else
    let u = Uri.of_string trimmed in
    match (Uri.scheme u, Uri.host u) with
    | Some scheme, Some host when String.trim host <> "" ->
        let sch = String.lowercase_ascii scheme in
        if sch <> "http" && sch <> "https" then Error (Invalid_dev_origin raw)
        else
          let without_trailing =
            let len = String.length trimmed in
            if len > 0 && trimmed.[len - 1] = '/' then
              String.sub trimmed 0 (len - 1)
            else trimmed
          in
          Ok without_trailing
    | _ -> Error (Invalid_dev_origin raw)

let read_file_bytes path =
  try
    let content = In_channel.with_open_bin path In_channel.input_all in
    Ok content
  with Sys_error msg -> Error (Manifest_malformed { path; detail = msg })

let string_list_field ~path fields key =
  match List.assoc_opt key fields with
  | None -> Ok []
  | Some (`List items) ->
      let rec loop acc = function
        | [] -> Ok (List.rev acc)
        | `String s :: rest -> loop (s :: acc) rest
        | _ :: _ ->
            Error
              (Manifest_malformed
                 {
                   path;
                   detail = Printf.sprintf "field %S must be strings" key;
                 })
      in
      loop [] items
  | Some _ ->
      Error
        (Manifest_malformed
           { path; detail = Printf.sprintf "field %S must be a JSON array" key })

let collect_transitive_css ~path ~entries ~entry_key =
  let visited = Hashtbl.create 16 in
  let seen_css = Hashtbl.create 16 in
  let acc_css = ref [] in
  let add_css rel =
    let url = "/build/" ^ rel in
    if not (Hashtbl.mem seen_css url) then (
      Hashtbl.add seen_css url ();
      acc_css := url :: !acc_css)
  in
  let rec visit key =
    if Hashtbl.mem visited key then Ok ()
    else (
      Hashtbl.add visited key ();
      match List.assoc_opt key entries with
      | None -> Ok ()
      | Some (`Assoc fields) -> (
          match string_list_field ~path fields "css" with
          | Error _ as e -> e
          | Ok css_items -> (
              List.iter add_css css_items;
              match string_list_field ~path fields "imports" with
              | Error _ as e -> e
              | Ok import_keys ->
                  let rec visit_all = function
                    | [] -> Ok ()
                    | k :: rest -> (
                        match visit k with
                        | Ok () -> visit_all rest
                        | Error _ as e -> e)
                  in
                  visit_all import_keys))
      | Some _ ->
          Error
            (Manifest_malformed
               {
                 path;
                 detail =
                   Printf.sprintf "manifest entry %S must be an object" key;
               }))
  in
  match visit entry_key with
  | Ok () -> Ok (List.rev !acc_css)
  | Error _ as e -> e

let resolve ?(entry_key = "resources/js/app.ts") ~public_dir ~dev_vite_origin ()
    =
  match dev_vite_origin with
  | Some raw -> (
      match normalize_dev_origin raw with
      | Error _ as e -> e
      | Ok normalized ->
          Ok
            {
              asset_version = "dev:" ^ normalized;
              entry_js = entry_key;
              entry_css = [];
              dev_vite_origin = Some normalized;
            })
  | None -> (
      let searched_paths =
        [
          Filename.concat public_dir "build/.vite/manifest.json";
          Filename.concat public_dir "build/manifest.json";
        ]
      in
      match List.find_opt Sys.file_exists searched_paths with
      | None -> Error (Manifest_missing { searched_paths })
      | Some path -> (
          match read_file_bytes path with
          | Error _ as e -> e
          | Ok raw_bytes -> (
              let digest =
                Digestif.SHA256.(digest_string raw_bytes |> to_hex)
              in
              match Yojson.Safe.from_string raw_bytes with
              | exception Yojson.Json_error msg ->
                  Error (Manifest_malformed { path; detail = msg })
              | `Assoc entries -> (
                  match List.assoc_opt entry_key entries with
                  | None -> Error (Entry_not_found { path; entry_key })
                  | Some (`Assoc fields) -> (
                      match List.assoc_opt "file" fields with
                      | Some (`String file) when String.trim file <> "" -> (
                          match
                            collect_transitive_css ~path ~entries ~entry_key
                          with
                          | Error _ as e -> e
                          | Ok entry_css ->
                              Ok
                                {
                                  asset_version = "sha256:" ^ digest;
                                  entry_js = "/build/" ^ file;
                                  entry_css;
                                  dev_vite_origin = None;
                                })
                      | _ ->
                          Error
                            (Manifest_malformed
                               {
                                 path;
                                 detail =
                                   Printf.sprintf
                                     "entry %S is missing a non-empty 'file' \
                                      string"
                                     entry_key;
                               }))
                  | Some _ ->
                      Error
                        (Manifest_malformed
                           {
                             path;
                             detail =
                               Printf.sprintf "entry %S must be a JSON object"
                                 entry_key;
                           }))
              | _ ->
                  Error
                    (Manifest_malformed
                       { path; detail = "manifest root must be a JSON object" })
              )))

let test_stub ?(asset_version = "test-assets")
    ?(entry_js = "/build/assets/app.js") ?(entry_css = []) () =
  { asset_version; entry_js; entry_css; dev_vite_origin = None }
