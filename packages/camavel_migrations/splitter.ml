type tx_mode = Transactional | Non_transactional

let tx_mode_to_string = function
  | Transactional -> "transactional"
  | Non_transactional -> "non_transactional"

let is_whitespace c = c = ' ' || c = '\t' || c = '\r' || c = '\n'

let is_ident_char c =
  (c >= 'a' && c <= 'z')
  || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9')
  || c = '_' || c = '$'

let is_tag_start c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
let is_tag_char c = is_tag_start c || (c >= '0' && c <= '9')

let normalize_newlines s =
  let len = String.length s in
  let buf = Buffer.create len in
  let i = ref 0 in
  while !i < len do
    if s.[!i] = '\r' && !i + 1 < len && s.[!i + 1] = '\n' then (
      Buffer.add_char buf '\n';
      i := !i + 2)
    else (
      Buffer.add_char buf s.[!i];
      incr i)
  done;
  Buffer.contents buf

let checksum_sha256 sql =
  let normalized = normalize_newlines sql in
  Digestif.SHA256.(digest_string normalized |> to_hex)

let match_dollar_tag s pos =
  let len = String.length s in
  if pos >= len || s.[pos] <> '$' then None
  else if pos + 1 < len && s.[pos + 1] = '$' then Some "$$"
  else if pos + 1 < len && is_tag_start s.[pos + 1] then (
    let j = ref (pos + 2) in
    while !j < len && is_tag_char s.[!j] do
      incr j
    done;
    if !j < len && s.[!j] = '$' then Some (String.sub s pos (!j - pos + 1))
    else None)
  else None

let starts_with_ci ~prefix s =
  let plen = String.length prefix in
  String.length s >= plen
  && String.equal
       (String.lowercase_ascii (String.sub s 0 plen))
       (String.lowercase_ascii prefix)

type directive = Tx_mode of tx_mode | Sqlite_rebuild

let parse_camavel_directive ~path rest =
  let trimmed = String.trim rest in
  match String.index_opt trimmed '=' with
  | None ->
      Error
        (Printf.sprintf
           "%s: invalid '-- camavel:' directive %S (expected \
            'transaction=false', 'transaction=true' or 'sqlite-rebuild=true')"
           path trimmed)
  | Some eq_idx -> (
      let key = String.trim (String.sub trimmed 0 eq_idx) in
      let value =
        String.trim
          (String.sub trimmed (eq_idx + 1) (String.length trimmed - eq_idx - 1))
      in
      match (key, value) with
      | "transaction", "false" -> Ok (Tx_mode Non_transactional)
      | "transaction", "true" -> Ok (Tx_mode Transactional)
      | "sqlite-rebuild", "true" -> Ok Sqlite_rebuild
      | _ ->
          Error
            (Printf.sprintf
               "%s: unknown '-- camavel:' directive %S (expected \
                'transaction=false', 'transaction=true' or \
                'sqlite-rebuild=true')"
               path trimmed))

let parse_header ~path sql =
  let s = normalize_newlines sql in
  let len = String.length s in
  let i = ref 0 in
  let seen_sql = ref false in
  let tx_mode : tx_mode option ref = ref None in
  let sqlite_rebuild = ref false in
  let err : string option ref = ref None in
  let skip_single_quoted ~escape start_idx =
    let j = ref start_idx in
    let done_str = ref false in
    while !j < len && not !done_str do
      if escape && s.[!j] = '\\' && !j + 1 < len then j := !j + 2
      else if s.[!j] = '\'' then
        if !j + 1 < len && s.[!j + 1] = '\'' then j := !j + 2
        else (
          done_str := true;
          incr j)
      else incr j
    done;
    !j
  in
  let skip_double_quoted start_idx =
    let j = ref start_idx in
    let done_id = ref false in
    while !j < len && not !done_id do
      if s.[!j] = '"' then
        if !j + 1 < len && s.[!j + 1] = '"' then j := !j + 2
        else (
          done_id := true;
          incr j)
      else incr j
    done;
    !j
  in
  let skip_dollar_quoted tag start_idx =
    let tlen = String.length tag in
    let j = ref start_idx in
    let found = ref false in
    while !j < len && not !found do
      if !j + tlen <= len && String.sub s !j tlen = tag then (
        found := true;
        j := !j + tlen)
      else incr j
    done;
    !j
  in
  while !i < len && Option.is_none !err do
    let c = s.[!i] in
    if is_whitespace c then incr i
    else if c = '-' && !i + 1 < len && s.[!i + 1] = '-' then (
      let comment_start = !i + 2 in
      let j = ref comment_start in
      while !j < len && s.[!j] <> '\n' do
        incr j
      done;
      let comment_body =
        String.trim (String.sub s comment_start (!j - comment_start))
      in
      if starts_with_ci ~prefix:"laravel-ml:" comment_body then
        err :=
          Some
            (Printf.sprintf
               "%s: legacy '-- laravel-ml:' directive is unsupported; use '-- \
                camavel: transaction=false'"
               path)
      else if starts_with_ci ~prefix:"camavel:" comment_body then
        if !seen_sql then
          err :=
            Some
              (Printf.sprintf
                 "%s: '-- camavel:' directive must appear before the first SQL \
                  token"
                 path)
        else
          let rest =
            String.sub comment_body 8 (String.length comment_body - 8)
          in
          match parse_camavel_directive ~path rest with
          | Error msg -> err := Some msg
          | Ok Sqlite_rebuild -> sqlite_rebuild := true
          | Ok (Tx_mode m) -> (
              match !tx_mode with
              | None -> tx_mode := Some m
              | Some prev when prev = m -> ()
              | Some _ ->
                  err :=
                    Some
                      (Printf.sprintf
                         "%s: conflicting '-- camavel: transaction=...' \
                          directives"
                         path))
      else ();
      i := if !j < len then !j + 1 else !j)
    else if c = '/' && !i + 1 < len && s.[!i + 1] = '*' then (
      i := !i + 2;
      let depth = ref 1 in
      while !i < len && !depth > 0 do
        if s.[!i] = '/' && !i + 1 < len && s.[!i + 1] = '*' then (
          incr depth;
          i := !i + 2)
        else if s.[!i] = '*' && !i + 1 < len && s.[!i + 1] = '/' then (
          decr depth;
          i := !i + 2)
        else incr i
      done)
    else (
      seen_sql := true;
      if
        (c = 'E' || c = 'e')
        && !i + 1 < len
        && s.[!i + 1] = '\''
        && (!i = 0 || not (is_ident_char s.[!i - 1]))
      then i := skip_single_quoted ~escape:true (!i + 2)
      else if c = '\'' then i := skip_single_quoted ~escape:false (!i + 1)
      else if c = '"' then i := skip_double_quoted (!i + 1)
      else if c = '$' then
        match match_dollar_tag s !i with
        | Some tag -> i := skip_dollar_quoted tag (!i + String.length tag)
        | None -> incr i
      else incr i)
  done;
  match !err with
  | Some msg -> Error msg
  | None -> (
      match (!tx_mode, !sqlite_rebuild) with
      | Some Non_transactional, true ->
          Error
            (Printf.sprintf
               "%s: 'sqlite-rebuild=true' needs a transaction and cannot be \
                combined with 'transaction=false'"
               path)
      | mode, rebuild -> Ok (Option.value mode ~default:Transactional, rebuild))

let parse_directives ~path sql = Result.map fst (parse_header ~path sql)

let is_sqlite_rebuild sql =
  match parse_header ~path:"" sql with
  | Ok (_, rebuild) -> rebuild
  | Error _ -> false

let has_sql_token s =
  let len = String.length s in
  let i = ref 0 in
  let found = ref false in
  while !i < len && not !found do
    let c = s.[!i] in
    if is_whitespace c then incr i
    else if c = '-' && !i + 1 < len && s.[!i + 1] = '-' then (
      i := !i + 2;
      while !i < len && s.[!i] <> '\n' do
        incr i
      done)
    else if c = '/' && !i + 1 < len && s.[!i + 1] = '*' then (
      i := !i + 2;
      let depth = ref 1 in
      while !i < len && !depth > 0 do
        if s.[!i] = '/' && !i + 1 < len && s.[!i + 1] = '*' then (
          incr depth;
          i := !i + 2)
        else if s.[!i] = '*' && !i + 1 < len && s.[!i + 1] = '/' then (
          decr depth;
          i := !i + 2)
        else incr i
      done)
    else found := true
  done;
  !found

let split_statements sql =
  let s = normalize_newlines sql in
  let len = String.length s in
  let buf = Buffer.create 256 in
  let stmts = ref [] in
  let trigger = ref `Start in
  let keyword word =
    trigger :=
      match (!trigger, String.uppercase_ascii word) with
      | `Start, "CREATE" -> `Create
      | `Create, ("TEMP" | "TEMPORARY") -> `Create
      | `Create, "OR" -> `Or
      | `Or, "REPLACE" -> `Create
      | `Create, ("PROCEDURE" | "FUNCTION") -> `Routine
      | (`Routine | `Begin), "BEGIN" -> `Begin
      | `Begin, "ATOMIC" -> `Body
      | (`Routine | `Begin), _ -> `Routine
      | `Create, "TRIGGER" -> `Header
      | `Header, "BEGIN" -> `Body
      | `Header, _ -> `Header
      | `Between, "END" -> `Other
      | (`Body | `Between), _ -> `Body
      | _ -> `Other
  in
  let flush () =
    trigger := `Start;
    let raw = Buffer.contents buf in
    Buffer.clear buf;
    let trimmed = String.trim raw in
    if String.length trimmed > 0 && has_sql_token trimmed then
      stmts := trimmed :: !stmts
  in
  let i = ref 0 in
  while !i < len do
    let c = s.[!i] in
    if c = '-' && !i + 1 < len && s.[!i + 1] = '-' then (
      let start = !i in
      i := !i + 2;
      while !i < len && s.[!i] <> '\n' do
        incr i
      done;
      if !i < len && s.[!i] = '\n' then incr i;
      Buffer.add_substring buf s start (!i - start))
    else if c = '/' && !i + 1 < len && s.[!i + 1] = '*' then (
      let start = !i in
      i := !i + 2;
      let depth = ref 1 in
      while !i < len && !depth > 0 do
        if s.[!i] = '/' && !i + 1 < len && s.[!i + 1] = '*' then (
          incr depth;
          i := !i + 2)
        else if s.[!i] = '*' && !i + 1 < len && s.[!i + 1] = '/' then (
          decr depth;
          i := !i + 2)
        else incr i
      done;
      Buffer.add_substring buf s start (!i - start))
    else if
      (c = 'E' || c = 'e')
      && !i + 1 < len
      && s.[!i + 1] = '\''
      && (!i = 0 || not (is_ident_char s.[!i - 1]))
    then (
      let start = !i in
      i := !i + 2;
      let done_str = ref false in
      while !i < len && not !done_str do
        if s.[!i] = '\\' && !i + 1 < len then i := !i + 2
        else if s.[!i] = '\'' then
          if !i + 1 < len && s.[!i + 1] = '\'' then i := !i + 2
          else (
            done_str := true;
            incr i)
        else incr i
      done;
      Buffer.add_substring buf s start (!i - start))
    else if c = '\'' then (
      let start = !i in
      incr i;
      let done_str = ref false in
      while !i < len && not !done_str do
        if s.[!i] = '\'' then
          if !i + 1 < len && s.[!i + 1] = '\'' then i := !i + 2
          else (
            done_str := true;
            incr i)
        else incr i
      done;
      Buffer.add_substring buf s start (!i - start))
    else if c = '"' then (
      let start = !i in
      incr i;
      let done_id = ref false in
      while !i < len && not !done_id do
        if s.[!i] = '"' then
          if !i + 1 < len && s.[!i + 1] = '"' then i := !i + 2
          else (
            done_id := true;
            incr i)
        else incr i
      done;
      Buffer.add_substring buf s start (!i - start))
    else if c = '$' then (
      match match_dollar_tag s !i with
      | None ->
          Buffer.add_char buf c;
          incr i
      | Some tag ->
          let start = !i in
          let tlen = String.length tag in
          i := !i + tlen;
          let found = ref false in
          while !i < len && not !found do
            if !i + tlen <= len && String.sub s !i tlen = tag then (
              found := true;
              i := !i + tlen)
            else incr i
          done;
          Buffer.add_substring buf s start (!i - start))
    else if is_tag_start c then (
      let start = !i in
      while !i < len && is_ident_char s.[!i] do
        incr i
      done;
      if !trigger <> `Other then keyword (String.sub s start (!i - start));
      Buffer.add_substring buf s start (!i - start))
    else if c = ';' then (
      (match !trigger with
      | `Body | `Between ->
          Buffer.add_char buf c;
          trigger := `Between
      | _ -> flush ());
      incr i)
    else (
      Buffer.add_char buf c;
      incr i)
  done;
  flush ();
  List.rev !stmts
