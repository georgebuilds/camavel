type parse_error = { line : int; key_hint : string option; reason : string }

let is_valid_key s =
  let len = String.length s in
  if len = 0 then false
  else
    let first_ok =
      match s.[0] with 'A' .. 'Z' | 'a' .. 'z' | '_' -> true | _ -> false
    in
    if not first_ok then false
    else
      let ok = ref true in
      for i = 1 to len - 1 do
        match s.[i] with
        | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' -> ()
        | _ -> ok := false
      done;
      !ok

let strip_inline_comment s =
  let len = String.length s in
  let rec loop i =
    if i >= len then String.trim s
    else if s.[i] = '#' && i > 0 && (s.[i - 1] = ' ' || s.[i - 1] = '\t') then
      String.trim (String.sub s 0 i)
    else loop (i + 1)
  in
  loop 0

let parse_single_quoted ~line ~key raw =
  let len = String.length raw in
  match String.index_from_opt raw 1 '\'' with
  | None ->
      Error
        {
          line;
          key_hint = Some key;
          reason = "unterminated single-quoted value";
        }
  | Some close_idx ->
      let trailing =
        String.trim (String.sub raw (close_idx + 1) (len - close_idx - 1))
      in
      if trailing <> "" && trailing.[0] <> '#' then
        Error
          {
            line;
            key_hint = Some key;
            reason = "unexpected trailing characters after closing single quote";
          }
      else Ok (String.sub raw 1 (close_idx - 1))

let parse_double_quoted ~line ~key raw =
  let len = String.length raw in
  let buf = Buffer.create len in
  let rec loop i =
    if i >= len then
      Error
        {
          line;
          key_hint = Some key;
          reason = "unterminated double-quoted value";
        }
    else
      match raw.[i] with
      | '"' ->
          let trailing = String.trim (String.sub raw (i + 1) (len - i - 1)) in
          if trailing <> "" && trailing.[0] <> '#' then
            Error
              {
                line;
                key_hint = Some key;
                reason =
                  "unexpected trailing characters after closing double quote";
              }
          else Ok (Buffer.contents buf)
      | '\\' -> (
          if i + 1 >= len then
            Error
              {
                line;
                key_hint = Some key;
                reason = "unterminated escape sequence in double-quoted value";
              }
          else
            match raw.[i + 1] with
            | 'n' ->
                Buffer.add_char buf '\n';
                loop (i + 2)
            | 'r' ->
                Buffer.add_char buf '\r';
                loop (i + 2)
            | 't' ->
                Buffer.add_char buf '\t';
                loop (i + 2)
            | '"' ->
                Buffer.add_char buf '"';
                loop (i + 2)
            | '\\' ->
                Buffer.add_char buf '\\';
                loop (i + 2)
            | _ ->
                Error
                  {
                    line;
                    key_hint = Some key;
                    reason =
                      "unsupported escape sequence in double-quoted value";
                  })
      | c ->
          Buffer.add_char buf c;
          loop (i + 1)
  in
  loop 1

let parse_value ~line ~key raw =
  let trimmed = String.trim raw in
  if trimmed = "" then Ok ""
  else if trimmed.[0] = '\'' then parse_single_quoted ~line ~key trimmed
  else if trimmed.[0] = '"' then parse_double_quoted ~line ~key trimmed
  else Ok (strip_inline_comment trimmed)

let upsert_assoc k v xs =
  let rest = List.filter (fun (ek, _) -> not (String.equal ek k)) xs in
  rest @ [ (k, v) ]

let parse_string content =
  let lines = String.split_on_char '\n' content in
  let rec loop line_no entries errors = function
    | [] -> (
        match List.rev errors with [] -> Ok entries | errs -> Error errs)
    | raw_line :: rest -> (
        let line_no_cr =
          let l = String.length raw_line in
          if l > 0 && raw_line.[l - 1] = '\r' then String.sub raw_line 0 (l - 1)
          else raw_line
        in
        let trimmed = String.trim line_no_cr in
        if trimmed = "" || trimmed.[0] = '#' then
          loop (line_no + 1) entries errors rest
        else
          let body =
            if
              String.starts_with ~prefix:"export " trimmed
              || String.starts_with ~prefix:"export\t" trimmed
            then String.trim (String.sub trimmed 7 (String.length trimmed - 7))
            else trimmed
          in
          match String.index_opt body '=' with
          | None ->
              let err =
                {
                  line = line_no;
                  key_hint = None;
                  reason = "expected KEY=VALUE assignment";
                }
              in
              loop (line_no + 1) entries (err :: errors) rest
          | Some eq_idx -> (
              let key = String.trim (String.sub body 0 eq_idx) in
              let raw_val =
                String.sub body (eq_idx + 1) (String.length body - eq_idx - 1)
              in
              if not (is_valid_key key) then
                let err =
                  {
                    line = line_no;
                    key_hint = (if key = "" then None else Some key);
                    reason = "invalid environment variable name";
                  }
                in
                loop (line_no + 1) entries (err :: errors) rest
              else
                match parse_value ~line:line_no ~key raw_val with
                | Ok value ->
                    loop (line_no + 1)
                      (upsert_assoc key value entries)
                      errors rest
                | Error err -> loop (line_no + 1) entries (err :: errors) rest))
  in
  loop 1 [] [] lines

let load_optional_file ~fs ~path =
  let target = Eio.Path.(fs / path) in
  try
    let content = Eio.Path.load target in
    parse_string content
  with Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> Ok []

let pp_parse_error fmt err =
  match err.key_hint with
  | Some k -> Format.fprintf fmt ".env line %d (%s): %s" err.line k err.reason
  | None -> Format.fprintf fmt ".env line %d: %s" err.line err.reason
