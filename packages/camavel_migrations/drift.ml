type sort_dir = Asc | Desc
type fk_action = No_action | Restrict | Cascade | Set_null | Set_default

type column_snapshot = {
  name : string;
  physical_type : string;
  nullable : bool;
  pk_ordinal : int option;
  default_expr : string option;
}

type index_snapshot = {
  name : string;
  columns : (string * sort_dir) list;
  is_unique : bool;
  is_primary : bool;
  is_partial : bool;
  definition : string;
}

type fk_snapshot = {
  name : string;
  from_columns : string list;
  ref_table : string;
  to_columns : string list;
  on_delete : fk_action;
  on_update : fk_action;
}

type check_snapshot = { name : string; expression : string }

type table_snapshot = {
  name : string;
  columns : column_snapshot list;
  indexes : index_snapshot list;
  foreign_keys : fk_snapshot list;
  checks : check_snapshot list;
}

type catalog_snapshot = {
  dialect : Camavel_db.Dialect.t;
  tables : table_snapshot list;
}

type object_kind =
  | Table
  | Column
  | Primary_key
  | Unique_constraint
  | Index
  | Foreign_key
  | Check_constraint

type diff_item = {
  object_kind : object_kind;
  table_name : string;
  object_name : string;
  detail : string;
}

type parity_report = {
  checked : bool;
  matches : bool;
  postgres_logical_fingerprint : string option;
  sqlite_logical_fingerprint : string option;
  diffs : diff_item list;
}

type report = {
  dialect : Camavel_db.Dialect.t;
  matches : bool;
  live_matches : bool;
  live_fingerprint : string;
  expected_fingerprint : string;
  diffs : diff_item list;
  dialect_parity : parity_report;
}

let sort_dir_to_string = function Asc -> "asc" | Desc -> "desc"

let fk_action_to_string = function
  | No_action -> "no_action"
  | Restrict -> "restrict"
  | Cascade -> "cascade"
  | Set_null -> "set_null"
  | Set_default -> "set_default"

let object_kind_to_string = function
  | Table -> "table"
  | Column -> "column"
  | Primary_key -> "primary_key"
  | Unique_constraint -> "unique_constraint"
  | Index -> "index"
  | Foreign_key -> "foreign_key"
  | Check_constraint -> "check_constraint"

let is_whitespace c = c = ' ' || c = '\t' || c = '\r' || c = '\n'

let is_ident_char c =
  (c >= 'a' && c <= 'z')
  || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9')
  || c = '_'

let replace_all ~needle ~replacement haystack =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 || nlen > hlen then haystack
  else
    let buf = Buffer.create hlen in
    let i = ref 0 in
    while !i < hlen do
      if !i + nlen <= hlen && String.sub haystack !i nlen = needle then (
        Buffer.add_string buf replacement;
        i := !i + nlen)
      else (
        Buffer.add_char buf haystack.[!i];
        incr i)
    done;
    Buffer.contents buf

let normalize_whitespace s =
  let len = String.length s in
  let buf = Buffer.create len in
  let in_ws = ref true in
  for i = 0 to len - 1 do
    let c = s.[i] in
    if is_whitespace c then (
      if not !in_ws then (
        Buffer.add_char buf ' ';
        in_ws := true))
    else (
      Buffer.add_char buf c;
      in_ws := false)
  done;
  String.trim (Buffer.contents buf)

let normalize_pg_expr ~schema expr =
  let s = replace_all ~needle:("\"" ^ schema ^ "\".") ~replacement:"" expr in
  let s = replace_all ~needle:(schema ^ ".") ~replacement:"" s in
  let s = replace_all ~needle:"\"public\"." ~replacement:"" s in
  let s = replace_all ~needle:"public." ~replacement:"" s in
  normalize_whitespace s

let quote_pg_ident ident =
  "\"" ^ replace_all ~needle:"\"" ~replacement:"\"\"" ident ^ "\""

let scrub_secrets ~database_url msg =
  let raw_uri = Uri.to_string database_url in
  let redacted = Runner.redact_uri database_url in
  let msg = replace_all ~needle:raw_uri ~replacement:redacted msg in
  let msg =
    match Uri.password database_url with
    | Some pw when String.length pw > 0 ->
        replace_all ~needle:pw ~replacement:"<REDACTED>" msg
    | _ -> msg
  in
  Camavel_db.Database_url.redact_raw msg

let normalize_uri_for_driver uri =
  match Uri.scheme uri with
  | Some s when String.lowercase_ascii s = "sqlite" ->
      Uri.with_scheme uri (Some "sqlite3")
  | _ -> uri

let exec_oneshot (conn : Caqti_eio.connection) sql =
  let (module C : Caqti_eio.CONNECTION) = conn in
  let req =
    Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit) ~oneshot:true sql
  in
  C.exec req ()

let find_oneshot (conn : Caqti_eio.connection) pt rt sql arg =
  let (module C : Caqti_eio.CONNECTION) = conn in
  let req = Caqti_request.Infix.(pt ->! rt) ~oneshot:true sql in
  C.find req arg

let find_opt_oneshot (conn : Caqti_eio.connection) pt rt sql arg =
  let (module C : Caqti_eio.CONNECTION) = conn in
  let req = Caqti_request.Infix.(pt ->? rt) ~oneshot:true sql in
  C.find_opt req arg

let collect_oneshot (conn : Caqti_eio.connection) pt rt sql arg =
  let (module C : Caqti_eio.CONNECTION) = conn in
  let req = Caqti_request.Infix.(pt ->* rt) ~oneshot:true sql in
  C.collect_list req arg

let disconnect_safe ~clock (conn_ref : Caqti_eio.connection option ref) =
  match !conn_ref with
  | None -> false
  | Some conn ->
      conn_ref := None;
      let (module C : Caqti_eio.CONNECTION) = conn in
      let needs_gc = ref false in
      Eio.Cancel.protect (fun () ->
          try
            match
              Eio.Time.with_timeout clock 2.0 (fun () ->
                  C.disconnect ();
                  Ok ())
            with
            | Ok () -> ()
            | Error `Timeout -> needs_gc := true
          with
          | Failure _ -> needs_gc := true
          | _ -> ());
      !needs_gc

let with_connection ~sw ~env ~database_url f =
  let driver_uri = normalize_uri_for_driver database_url in
  match Caqti_eio_unix.connect ~sw ~stdenv:env driver_uri with
  | Error err ->
      Error
        (Runner.Connection_failed
           (scrub_secrets ~database_url (Caqti_error.show err)))
  | Ok conn ->
      let conn_ref = ref (Some conn) in
      let run () =
        match !conn_ref with Some c -> f c | None -> assert false
      in
      Fun.protect
        ~finally:(fun () ->
          if disconnect_safe ~clock:env#clock conn_ref then Gc.full_major ())
        run

let pg_fk_action_of_code = function
  | "r" -> Restrict
  | "c" -> Cascade
  | "n" -> Set_null
  | "d" -> Set_default
  | _ -> No_action

let sqlite_fk_action_of_string s =
  match String.uppercase_ascii (String.trim s) with
  | "RESTRICT" -> Restrict
  | "CASCADE" -> Cascade
  | "SET NULL" -> Set_null
  | "SET DEFAULT" -> Set_default
  | _ -> No_action

let compare_fk_canonical (a : fk_snapshot) (b : fk_snapshot) =
  let c = List.compare String.compare a.from_columns b.from_columns in
  if c <> 0 then c
  else
    let c = String.compare a.ref_table b.ref_table in
    if c <> 0 then c
    else
      let c = List.compare String.compare a.to_columns b.to_columns in
      if c <> 0 then c
      else
        let c = String.compare a.name b.name in
        if c <> 0 then c
        else
          let c =
            String.compare
              (fk_action_to_string a.on_delete)
              (fk_action_to_string b.on_delete)
          in
          if c <> 0 then c
          else
            String.compare
              (fk_action_to_string a.on_update)
              (fk_action_to_string b.on_update)

let inspect_postgres ~database_url conn ~schema =
  let fail_err err =
    Error
      (Runner.Connection_failed
         (scrub_secrets ~database_url (Caqti_error.show err)))
  in
  let tables_res =
    collect_oneshot conn Caqti_type.string Caqti_type.string
      "SELECT table_name::text FROM information_schema.tables WHERE \
       table_schema = $1 AND table_type = 'BASE TABLE' AND table_name <> \
       'schema_migrations' ORDER BY table_name ASC"
      schema
  in
  match tables_res with
  | Error err -> fail_err err
  | Ok table_names ->
      let rec build_tables acc = function
        | [] ->
            Ok { dialect = Camavel_db.Dialect.Postgres; tables = List.rev acc }
        | tname :: rest -> (
            let cols_res =
              collect_oneshot conn
                Caqti_type.(t2 string string)
                Caqti_type.(t4 string string string (option string))
                "SELECT column_name::text, udt_name::text, is_nullable::text, \
                 column_default::text FROM information_schema.columns WHERE \
                 table_schema = $1 AND table_name = $2 ORDER BY column_name \
                 ASC"
                (schema, tname)
            in
            let pk_res =
              collect_oneshot conn
                Caqti_type.(t2 string string)
                Caqti_type.(t2 string int)
                "SELECT a.attname::text, k.ord::int FROM \
                 pg_catalog.pg_constraint c JOIN pg_catalog.pg_class tc ON \
                 tc.oid = c.conrelid JOIN pg_catalog.pg_namespace ns ON ns.oid \
                 = tc.relnamespace JOIN LATERAL unnest(c.conkey) WITH \
                 ORDINALITY AS k(attnum, ord) ON true JOIN \
                 pg_catalog.pg_attribute a ON a.attrelid = tc.oid AND a.attnum \
                 = k.attnum WHERE ns.nspname = $1 AND tc.relname = $2 AND \
                 c.contype = 'p' ORDER BY k.ord ASC"
                (schema, tname)
            in
            let idxs_res =
              collect_oneshot conn
                Caqti_type.(t2 string string)
                Caqti_type.(t6 int64 string bool bool bool string)
                "SELECT ic.oid::int8, ic.relname::text, idx.indisunique, \
                 idx.indisprimary, (idx.indpred IS NOT NULL), \
                 pg_get_indexdef(idx.indexrelid)::text FROM \
                 pg_catalog.pg_index idx JOIN pg_catalog.pg_class tc ON tc.oid \
                 = idx.indrelid JOIN pg_catalog.pg_class ic ON ic.oid = \
                 idx.indexrelid JOIN pg_catalog.pg_namespace ns ON ns.oid = \
                 tc.relnamespace WHERE ns.nspname = $1 AND tc.relname = $2 \
                 ORDER BY ic.relname ASC"
                (schema, tname)
            in
            let fk_res =
              collect_oneshot conn
                Caqti_type.(t2 string string)
                Caqti_type.(t7 string string string string int string string)
                "SELECT c.conname::text, rc.relname::text, \
                 c.confdeltype::text, c.confupdtype::text, k.ord::int, \
                 la.attname::text, ra.attname::text FROM \
                 pg_catalog.pg_constraint c JOIN pg_catalog.pg_class tc ON \
                 tc.oid = c.conrelid JOIN pg_catalog.pg_namespace ns ON ns.oid \
                 = tc.relnamespace JOIN pg_catalog.pg_class rc ON rc.oid = \
                 c.confrelid JOIN LATERAL unnest(c.conkey, c.confkey) WITH \
                 ORDINALITY AS k(local_attnum, ref_attnum, ord) ON true JOIN \
                 pg_catalog.pg_attribute la ON la.attrelid = c.conrelid AND \
                 la.attnum = k.local_attnum JOIN pg_catalog.pg_attribute ra ON \
                 ra.attrelid = c.confrelid AND ra.attnum = k.ref_attnum WHERE \
                 ns.nspname = $1 AND tc.relname = $2 AND c.contype = 'f' ORDER \
                 BY c.conname ASC, k.ord ASC"
                (schema, tname)
            in
            let chk_res =
              collect_oneshot conn
                Caqti_type.(t2 string string)
                Caqti_type.(t2 string string)
                "SELECT c.conname::text, pg_get_constraintdef(c.oid, \
                 true)::text FROM pg_catalog.pg_constraint c JOIN \
                 pg_catalog.pg_class tc ON tc.oid = c.conrelid JOIN \
                 pg_catalog.pg_namespace ns ON ns.oid = tc.relnamespace WHERE \
                 ns.nspname = $1 AND tc.relname = $2 AND c.contype = 'c' ORDER \
                 BY c.conname ASC"
                (schema, tname)
            in
            match (cols_res, pk_res, idxs_res, fk_res, chk_res) with
            | Error err, _, _, _, _
            | _, Error err, _, _, _
            | _, _, Error err, _, _
            | _, _, _, Error err, _
            | _, _, _, _, Error err ->
                fail_err err
            | Ok cols_raw, Ok pk_raw, Ok idxs_raw, Ok fk_raw, Ok chk_raw -> (
                let pk_map = Hashtbl.create (List.length pk_raw + 2) in
                List.iter
                  (fun (col, ord) -> Hashtbl.replace pk_map col ord)
                  pk_raw;
                let columns =
                  List.map
                    (fun (name, udt_name, is_nullable, dflt) ->
                      {
                        name;
                        physical_type = String.lowercase_ascii udt_name;
                        nullable = String.equal is_nullable "YES";
                        pk_ordinal = Hashtbl.find_opt pk_map name;
                        default_expr =
                          Option.map (normalize_pg_expr ~schema) dflt;
                      })
                    cols_raw
                  |> List.sort
                       (fun (a : column_snapshot) (b : column_snapshot) ->
                         String.compare a.name b.name)
                in
                let rec build_indexes idx_acc = function
                  | [] ->
                      Ok
                        (List.sort
                           (fun (a : index_snapshot) (b : index_snapshot) ->
                             String.compare a.name b.name)
                           idx_acc)
                  | (oid, iname, is_unique, is_primary, is_partial, def)
                    :: irest -> (
                      let key_cols_res =
                        collect_oneshot conn Caqti_type.int64
                          Caqti_type.(t2 string bool)
                          "SELECT COALESCE(a.attname::text, \
                           pg_get_indexdef(idx.indexrelid, k.ord::int, \
                           true)::text), \
                           COALESCE(pg_index_column_has_property(idx.indexrelid, \
                           k.ord::int, 'desc'), false) FROM \
                           pg_catalog.pg_index idx JOIN LATERAL \
                           unnest(idx.indkey) WITH ORDINALITY AS k(attnum, \
                           ord) ON k.ord <= idx.indnkeyatts LEFT JOIN \
                           pg_catalog.pg_attribute a ON a.attrelid = \
                           idx.indrelid AND a.attnum = k.attnum AND k.attnum > \
                           0 WHERE idx.indexrelid = $1::oid ORDER BY k.ord ASC"
                          oid
                      in
                      match key_cols_res with
                      | Error err -> fail_err err
                      | Ok kcols ->
                          let columns =
                            List.map
                              (fun (cname, is_desc) ->
                                (cname, if is_desc then Desc else Asc))
                              kcols
                          in
                          let idx : index_snapshot =
                            {
                              name = iname;
                              columns;
                              is_unique;
                              is_primary;
                              is_partial;
                              definition = normalize_pg_expr ~schema def;
                            }
                          in
                          build_indexes (idx :: idx_acc) irest)
                in
                match build_indexes [] idxs_raw with
                | Error _ as e -> e
                | Ok indexes ->
                    let fk_groups :
                        ( string,
                          string
                          * fk_action
                          * fk_action
                          * (int * string * string) list )
                        Hashtbl.t =
                      Hashtbl.create 4
                    in
                    List.iter
                      (fun (conname, ref_tbl, del_c, upd_c, ord, lcol, rcol) ->
                        let on_del = pg_fk_action_of_code del_c in
                        let on_upd = pg_fk_action_of_code upd_c in
                        match Hashtbl.find_opt fk_groups conname with
                        | None ->
                            Hashtbl.replace fk_groups conname
                              (ref_tbl, on_del, on_upd, [ (ord, lcol, rcol) ])
                        | Some (rt, od, ou, cols) ->
                            Hashtbl.replace fk_groups conname
                              (rt, od, ou, (ord, lcol, rcol) :: cols))
                      fk_raw;
                    let foreign_keys =
                      Hashtbl.fold
                        (fun conname (ref_table, on_delete, on_update, cols) acc
                           ->
                          let sorted =
                            List.sort
                              (fun (o1, _, _) (o2, _, _) -> Int.compare o1 o2)
                              cols
                          in
                          let from_columns =
                            List.map (fun (_, l, _) -> l) sorted
                          in
                          let to_columns =
                            List.map (fun (_, _, r) -> r) sorted
                          in
                          {
                            name = conname;
                            from_columns;
                            ref_table;
                            to_columns;
                            on_delete;
                            on_update;
                          }
                          :: acc)
                        fk_groups []
                      |> List.sort compare_fk_canonical
                    in
                    let checks =
                      List.map
                        (fun (name, expr) ->
                          { name; expression = normalize_pg_expr ~schema expr })
                        chk_raw
                      |> List.sort
                           (fun (a : check_snapshot) (b : check_snapshot) ->
                             String.compare a.name b.name)
                    in
                    let ti : table_snapshot =
                      { name = tname; columns; indexes; foreign_keys; checks }
                    in
                    build_tables (ti :: acc) rest))
      in
      build_tables [] table_names

let extract_sqlite_checks create_sql =
  let len = String.length create_sql in
  let upper = String.uppercase_ascii create_sql in
  let checks = ref [] in
  let i = ref 0 in
  while !i < len do
    let c = create_sql.[!i] in
    if c = '-' && !i + 1 < len && create_sql.[!i + 1] = '-' then (
      i := !i + 2;
      while !i < len && create_sql.[!i] <> '\n' do
        incr i
      done)
    else if c = '/' && !i + 1 < len && create_sql.[!i + 1] = '*' then (
      i := !i + 2;
      while
        !i + 1 < len && not (create_sql.[!i] = '*' && create_sql.[!i + 1] = '/')
      do
        incr i
      done;
      i := min len (!i + 2))
    else if c = '\'' then (
      incr i;
      let done_sq = ref false in
      while !i < len && not !done_sq do
        if create_sql.[!i] = '\'' then
          if !i + 1 < len && create_sql.[!i + 1] = '\'' then i := !i + 2
          else (
            done_sq := true;
            incr i)
        else incr i
      done)
    else if c = '"' then (
      incr i;
      let done_dq = ref false in
      while !i < len && not !done_dq do
        if create_sql.[!i] = '"' then
          if !i + 1 < len && create_sql.[!i + 1] = '"' then i := !i + 2
          else (
            done_dq := true;
            incr i)
        else incr i
      done)
    else if
      !i + 5 <= len
      && String.sub upper !i 5 = "CHECK"
      && (!i = 0 || not (is_ident_char create_sql.[!i - 1]))
      && (!i + 5 = len || not (is_ident_char create_sql.[!i + 5]))
    then (
      let j = ref (!i + 5) in
      while !j < len && is_whitespace create_sql.[!j] do
        incr j
      done;
      if !j < len && create_sql.[!j] = '(' then (
        let start_p = !j in
        let depth = ref 1 in
        incr j;
        let in_sq = ref false in
        let in_dq = ref false in
        while !j < len && !depth > 0 do
          let ch = create_sql.[!j] in
          if !in_sq then
            if ch = '\'' then
              if !j + 1 < len && create_sql.[!j + 1] = '\'' then j := !j + 2
              else (
                in_sq := false;
                incr j)
            else incr j
          else if !in_dq then
            if ch = '"' then
              if !j + 1 < len && create_sql.[!j + 1] = '"' then j := !j + 2
              else (
                in_dq := false;
                incr j)
            else incr j
          else if ch = '\'' then (
            in_sq := true;
            incr j)
          else if ch = '"' then (
            in_dq := true;
            incr j)
          else if ch = '(' then (
            incr depth;
            incr j)
          else if ch = ')' then (
            decr depth;
            incr j)
          else incr j
        done;
        let expr =
          String.sub create_sql start_p (!j - start_p) |> normalize_whitespace
        in
        checks := expr :: !checks;
        i := !j)
      else i := !i + 5)
    else incr i
  done;
  List.sort String.compare !checks
  |> List.mapi (fun idx expression ->
      { name = Printf.sprintf "check_%d" (idx + 1); expression })

let sqlite_skip_ws_and_comments s i =
  let len = String.length s in
  let rec loop i =
    if i >= len then i
    else if is_whitespace s.[i] then loop (i + 1)
    else if i + 1 < len && s.[i] = '-' && s.[i + 1] = '-' then (
      let j = ref (i + 2) in
      while !j < len && s.[!j] <> '\n' do
        incr j
      done;
      loop !j)
    else if i + 1 < len && s.[i] = '/' && s.[i + 1] = '*' then (
      let j = ref (i + 2) in
      while !j + 1 < len && not (s.[!j] = '*' && s.[!j + 1] = '/') do
        incr j
      done;
      loop (if !j + 1 < len then !j + 2 else len))
    else i
  in
  loop i

let sqlite_read_ident s i =
  let len = String.length s in
  if i >= len then (None, i)
  else
    let quoted close_char =
      let buf = Buffer.create 16 in
      let j = ref (i + 1) in
      let closed = ref false in
      while !j < len && not !closed do
        let c = s.[!j] in
        if c = close_char then
          if !j + 1 < len && s.[!j + 1] = close_char then (
            Buffer.add_char buf close_char;
            j := !j + 2)
          else (
            closed := true;
            incr j)
        else (
          Buffer.add_char buf c;
          incr j)
      done;
      ((if !closed then Some (Buffer.contents buf) else None), !j)
    in
    match s.[i] with
    | '"' -> quoted '"'
    | '\'' -> quoted '\''
    | '`' -> quoted '`'
    | '[' ->
        let j = ref (i + 1) in
        while !j < len && s.[!j] <> ']' do
          incr j
        done;
        if !j < len then (Some (String.sub s (i + 1) (!j - i - 1)), !j + 1)
        else (None, !j)
    | _ ->
        let j = ref i in
        let stop = ref false in
        while
          !j < len && (not !stop)
          && (not (is_whitespace s.[!j]))
          && s.[!j] <> '('
          && s.[!j] <> ')'
        do
          if
            !j + 1 < len
            && ((s.[!j] = '-' && s.[!j + 1] = '-')
               || (s.[!j] = '/' && s.[!j + 1] = '*'))
          then stop := true
          else incr j
        done;
        if !j = i then (None, i) else (Some (String.sub s i (!j - i)), !j)

let sqlite_is_virtual_table_sql sql =
  let prefix = "CREATE VIRTUAL TABLE" in
  let plen = String.length prefix in
  let len = String.length sql in
  len >= plen
  && String.equal (String.uppercase_ascii (String.sub sql 0 plen)) prefix
  && (len = plen
     || is_whitespace sql.[plen]
     || plen + 1 < len
        && ((sql.[plen] = '-' && sql.[plen + 1] = '-')
           || (sql.[plen] = '/' && sql.[plen + 1] = '*')))

let sqlite_virtual_table_module sql =
  if not (sqlite_is_virtual_table_sql sql) then None
  else
    let prefix = "CREATE VIRTUAL TABLE" in
    let len = String.length sql in
    let i = sqlite_skip_ws_and_comments sql (String.length prefix) in
    match sqlite_read_ident sql i with
    | None, _ -> None
    | Some _, i -> (
        let i = sqlite_skip_ws_and_comments sql i in
        let using = "USING" in
        let ulen = String.length using in
        if
          i + ulen > len
          || (not
                (String.equal
                   (String.uppercase_ascii (String.sub sql i ulen))
                   using))
          || (i + ulen < len && is_ident_char sql.[i + ulen])
        then None
        else
          let i = sqlite_skip_ws_and_comments sql (i + ulen) in
          match sqlite_read_ident sql i with
          | Some module_name, _ -> Some (String.lowercase_ascii module_name)
          | None, _ -> None)

(* SQLite 3.37 added [PRAGMA table_list], which reports virtual tables and
   their module shadow tables separately. Reconstruct that view from
   [sqlite_schema] so SQLite 3.35+ remains supported. *)
let sqlite_shadow_suffixes module_name =
  match module_name with
  | "fts5" -> [ "config"; "content"; "data"; "docsize"; "idx" ]
  | "fts3" | "fts4" -> [ "content"; "segments"; "segdir"; "docsize"; "stat" ]
  | "rtree" | "rtree_i32" -> [ "node"; "parent"; "rowid" ]
  | _ -> []

let sqlite_is_shadow_table ~virtual_tables name =
  List.exists
    (fun (vtab_name, module_name) ->
      let prefix = vtab_name ^ "_" in
      String.length name > String.length prefix
      && String.starts_with ~prefix name
      && List.mem
           (String.sub name (String.length prefix)
              (String.length name - String.length prefix))
           (sqlite_shadow_suffixes module_name))
    virtual_tables

let inspect_sqlite ~database_url conn =
  let fail_err err =
    Error
      (Runner.Connection_failed
         (scrub_secrets ~database_url (Caqti_error.show err)))
  in
  let tables_res =
    collect_oneshot conn Caqti_type.unit
      Caqti_type.(t2 string (option string))
      "SELECT name, sql FROM sqlite_schema WHERE type = 'table' AND name NOT \
       LIKE 'sqlite_%' AND name <> 'schema_migrations' ORDER BY name ASC"
      ()
  in
  match tables_res with
  | Error err -> fail_err err
  | Ok table_rows ->
      let virtual_tables, candidate_tables =
        List.fold_left
          (fun (virtuals, tables) (name, sql_opt) ->
            match sql_opt with
            | Some sql when sqlite_is_virtual_table_sql sql ->
                let module_name =
                  Option.value (sqlite_virtual_table_module sql) ~default:""
                in
                ((name, module_name) :: virtuals, tables)
            | _ -> (virtuals, name :: tables))
          ([], []) table_rows
      in
      let table_names =
        List.rev candidate_tables
        |> List.filter (fun name ->
            not (sqlite_is_shadow_table ~virtual_tables name))
      in
      let rec build_tables acc = function
        | [] ->
            Ok { dialect = Camavel_db.Dialect.Sqlite; tables = List.rev acc }
        | tname :: rest -> (
            let ddl_res =
              find_opt_oneshot conn Caqti_type.string
                Caqti_type.(option string)
                "SELECT sql FROM sqlite_schema WHERE type = 'table' AND name = \
                 ?"
                tname
            in
            let cols_res =
              collect_oneshot conn Caqti_type.string
                Caqti_type.(t6 int string string int (option string) int)
                "SELECT cid, name, type, \"notnull\", dflt_value, pk FROM \
                 pragma_table_info(?) ORDER BY cid ASC"
                tname
            in
            let idx_list_res =
              collect_oneshot conn Caqti_type.string
                Caqti_type.(t5 int string int string int)
                "SELECT seq, name, \"unique\", origin, partial FROM \
                 pragma_index_list(?) ORDER BY seq ASC"
                tname
            in
            let fk_list_res =
              collect_oneshot conn Caqti_type.string
                Caqti_type.(
                  t7 int int string string (option string) string string)
                "SELECT id, seq, \"table\", \"from\", \"to\", on_update, \
                 on_delete FROM pragma_foreign_key_list(?) ORDER BY id ASC, \
                 seq ASC"
                tname
            in
            match (ddl_res, cols_res, idx_list_res, fk_list_res) with
            | Error err, _, _, _
            | _, Error err, _, _
            | _, _, Error err, _
            | _, _, _, Error err ->
                fail_err err
            | Ok ddl_opt, Ok cols_raw, Ok idx_list_raw, Ok fk_list_raw -> (
                let create_sql =
                  match ddl_opt with Some (Some s) -> s | _ -> ""
                in
                let columns =
                  List.map
                    (fun (_cid, name, ctype, notnull, dflt, pk) ->
                      {
                        name;
                        physical_type =
                          String.uppercase_ascii (String.trim ctype);
                        nullable = notnull = 0 && pk = 0;
                        pk_ordinal = (if pk > 0 then Some pk else None);
                        default_expr = Option.map normalize_whitespace dflt;
                      })
                    cols_raw
                  |> List.sort
                       (fun (a : column_snapshot) (b : column_snapshot) ->
                         String.compare a.name b.name)
                in
                let rec build_indexes idx_acc = function
                  | [] ->
                      Ok
                        (List.sort
                           (fun (a : index_snapshot) (b : index_snapshot) ->
                             String.compare a.name b.name)
                           idx_acc)
                  | (_seq, iname, is_uniq, origin, is_part) :: irest -> (
                      let info_res =
                        collect_oneshot conn Caqti_type.string
                          Caqti_type.(t3 int int (option string))
                          "SELECT seqno, cid, name FROM pragma_index_info(?) \
                           ORDER BY seqno ASC"
                          iname
                      in
                      let xinfo_res =
                        collect_oneshot conn Caqti_type.string
                          Caqti_type.(t6 int int (option string) int string int)
                          "SELECT seqno, cid, name, \"desc\", coll, key FROM \
                           pragma_index_xinfo(?) ORDER BY seqno ASC"
                          iname
                      in
                      match (info_res, xinfo_res) with
                      | Error err, _ | _, Error err -> fail_err err
                      | Ok _info_cols, Ok xcols ->
                          let key_cols =
                            xcols
                            |> List.filter_map
                                 (fun
                                   (_seqno, _cid, cname_opt, desc, _coll, key)
                                 ->
                                   if key <> 0 then
                                     let cn =
                                       Option.value cname_opt ~default:"<expr>"
                                     in
                                     Some (cn, if desc <> 0 then Desc else Asc)
                                   else None)
                          in
                          let cols_str =
                            key_cols
                            |> List.map (fun (cn, d) ->
                                match d with Asc -> cn | Desc -> cn ^ " DESC")
                            |> String.concat ", "
                          in
                          let is_primary = String.equal origin "pk" in
                          let is_unique = is_uniq <> 0 in
                          let is_partial = is_part <> 0 in
                          let canonical_name =
                            if String.equal origin "c" then iname
                            else Printf.sprintf "auto:%s:(%s)" origin cols_str
                          in
                          let definition =
                            Printf.sprintf
                              "unique=%b primary=%b partial=%b cols=(%s)"
                              is_unique is_primary is_partial cols_str
                          in
                          let idx : index_snapshot =
                            {
                              name = canonical_name;
                              columns = key_cols;
                              is_unique;
                              is_primary;
                              is_partial;
                              definition;
                            }
                          in
                          build_indexes (idx :: idx_acc) irest)
                in
                match build_indexes [] idx_list_raw with
                | Error _ as e -> e
                | Ok indexes ->
                    let fk_groups :
                        ( int,
                          (int * string * string * string * string * string)
                          list )
                        Hashtbl.t =
                      Hashtbl.create 4
                    in
                    List.iter
                      (fun (id, seq, ref_tbl, from_c, to_c_opt, on_upd, on_del)
                         ->
                        let to_c = Option.value to_c_opt ~default:"id" in
                        let cur =
                          Option.value
                            (Hashtbl.find_opt fk_groups id)
                            ~default:[]
                        in
                        Hashtbl.replace fk_groups id
                          ((seq, ref_tbl, from_c, to_c, on_upd, on_del) :: cur))
                      fk_list_raw;
                    let foreign_keys =
                      Hashtbl.fold
                        (fun _ items acc ->
                          let sorted =
                            List.sort
                              (fun (s1, _, _, _, _, _) (s2, _, _, _, _, _) ->
                                Int.compare s1 s2)
                              items
                          in
                          match sorted with
                          | [] -> acc
                          | (_, ref_table, _, _, on_upd, on_del) :: _ ->
                              let from_columns =
                                List.map (fun (_, _, f, _, _, _) -> f) sorted
                              in
                              let to_columns =
                                List.map (fun (_, _, _, t, _, _) -> t) sorted
                              in
                              let name =
                                Printf.sprintf "fk_%s_%s"
                                  (String.concat "_" from_columns)
                                  ref_table
                              in
                              {
                                name;
                                from_columns;
                                ref_table;
                                to_columns;
                                on_delete = sqlite_fk_action_of_string on_del;
                                on_update = sqlite_fk_action_of_string on_upd;
                              }
                              :: acc)
                        fk_groups []
                      |> List.sort compare_fk_canonical
                    in
                    let checks = extract_sqlite_checks create_sql in
                    let ti : table_snapshot =
                      { name = tname; columns; indexes; foreign_keys; checks }
                    in
                    build_tables (ti :: acc) rest))
      in
      build_tables [] table_names

let inspect_catalog_on_conn ~dialect ~database_url ?target_schema conn =
  match dialect with
  | Camavel_db.Dialect.Postgres -> (
      let schema_res =
        match target_schema with
        | Some s -> Ok s
        | None -> (
            match
              find_oneshot conn Caqti_type.unit Caqti_type.string
                "SELECT COALESCE(current_schema(), 'public')::text" ()
            with
            | Ok s -> Ok s
            | Error err ->
                Error
                  (Runner.Connection_failed
                     (scrub_secrets ~database_url (Caqti_error.show err))))
      in
      match schema_res with
      | Error _ as e -> e
      | Ok schema -> inspect_postgres ~database_url conn ~schema)
  | Camavel_db.Dialect.Sqlite -> inspect_sqlite ~database_url conn

let inspect_catalog ~sw ~env ~database_url ?target_schema () =
  match Runner.dialect_of_uri database_url with
  | Error _ as e -> e
  | Ok dialect ->
      with_connection ~sw ~env ~database_url (fun conn ->
          inspect_catalog_on_conn ~dialect ~database_url ?target_schema conn)

(* -------------------------------------------------------------------------- *)
(* Fingerprinting and single-dialect catalog diffing                          *)
(* -------------------------------------------------------------------------- *)

let opt_string = function None -> `Null | Some s -> `String s
let opt_int = function None -> `Null | Some n -> `Int n

let col_dir_to_yojson (col, dir) =
  `Assoc [ ("column", `String col); ("dir", `String (sort_dir_to_string dir)) ]

let column_to_yojson (c : column_snapshot) =
  `Assoc
    [
      ("name", `String c.name);
      ("physicalType", `String c.physical_type);
      ("nullable", `Bool c.nullable);
      ("pkOrdinal", opt_int c.pk_ordinal);
      ("defaultExpr", opt_string c.default_expr);
    ]

let index_to_yojson (idx : index_snapshot) =
  `Assoc
    [
      ("name", `String idx.name);
      ("columns", `List (List.map col_dir_to_yojson idx.columns));
      ("isUnique", `Bool idx.is_unique);
      ("isPrimary", `Bool idx.is_primary);
      ("isPartial", `Bool idx.is_partial);
      ("definition", `String idx.definition);
    ]

let fk_to_yojson (fk : fk_snapshot) =
  `Assoc
    [
      ("name", `String fk.name);
      ("fromColumns", `List (List.map (fun s -> `String s) fk.from_columns));
      ("refTable", `String fk.ref_table);
      ("toColumns", `List (List.map (fun s -> `String s) fk.to_columns));
      ("onDelete", `String (fk_action_to_string fk.on_delete));
      ("onUpdate", `String (fk_action_to_string fk.on_update));
    ]

let check_to_yojson (chk : check_snapshot) =
  `Assoc [ ("name", `String chk.name); ("expression", `String chk.expression) ]

let table_to_yojson (t : table_snapshot) =
  `Assoc
    [
      ("name", `String t.name);
      ("columns", `List (List.map column_to_yojson t.columns));
      ("indexes", `List (List.map index_to_yojson t.indexes));
      ("foreignKeys", `List (List.map fk_to_yojson t.foreign_keys));
      ("checks", `List (List.map check_to_yojson t.checks));
    ]

let catalog_to_yojson (snap : catalog_snapshot) =
  `Assoc
    [
      ("dialect", `String (Camavel_db.Dialect.to_string snap.dialect));
      ("tables", `List (List.map table_to_yojson snap.tables));
    ]

let sha256_json json =
  Digestif.SHA256.(digest_string (Yojson.Safe.to_string json) |> to_hex)

let catalog_fingerprint snap = sha256_json (catalog_to_yojson snap)

let diff_named_list ~object_kind ~table_name ~name_of ~equal_item ~describe_diff
    ~live_items ~expected_items =
  let live_tbl = Hashtbl.create (List.length live_items + 4) in
  let exp_tbl = Hashtbl.create (List.length expected_items + 4) in
  List.iter (fun x -> Hashtbl.replace live_tbl (name_of x) x) live_items;
  List.iter (fun x -> Hashtbl.replace exp_tbl (name_of x) x) expected_items;
  let all_names =
    let seen = Hashtbl.create 16 in
    List.iter (fun x -> Hashtbl.replace seen (name_of x) ()) live_items;
    List.iter (fun x -> Hashtbl.replace seen (name_of x) ()) expected_items;
    Hashtbl.fold (fun k () acc -> k :: acc) seen [] |> List.sort String.compare
  in
  List.filter_map
    (fun name ->
      match (Hashtbl.find_opt live_tbl name, Hashtbl.find_opt exp_tbl name) with
      | Some _, None ->
          Some
            {
              object_kind;
              table_name;
              object_name = name;
              detail = "Unexpected object in live database (not in migrations).";
            }
      | None, Some _ ->
          Some
            {
              object_kind;
              table_name;
              object_name = name;
              detail =
                "Missing object in live database (expected by migrations).";
            }
      | Some l, Some e ->
          if equal_item l e then None
          else
            Some
              {
                object_kind;
                table_name;
                object_name = name;
                detail = describe_diff l e;
              }
      | None, None -> None)
    all_names

let diff_catalogs ~(live : catalog_snapshot) ~(expected : catalog_snapshot) =
  let live_tbl = Hashtbl.create (List.length live.tables + 4) in
  let exp_tbl = Hashtbl.create (List.length expected.tables + 4) in
  List.iter
    (fun (t : table_snapshot) -> Hashtbl.replace live_tbl t.name t)
    live.tables;
  List.iter
    (fun (t : table_snapshot) -> Hashtbl.replace exp_tbl t.name t)
    expected.tables;
  let all_tables =
    let seen = Hashtbl.create 16 in
    List.iter
      (fun (t : table_snapshot) -> Hashtbl.replace seen t.name ())
      live.tables;
    List.iter
      (fun (t : table_snapshot) -> Hashtbl.replace seen t.name ())
      expected.tables;
    Hashtbl.fold (fun k () acc -> k :: acc) seen [] |> List.sort String.compare
  in
  List.concat_map
    (fun tname ->
      match
        (Hashtbl.find_opt live_tbl tname, Hashtbl.find_opt exp_tbl tname)
      with
      | Some _, None ->
          [
            {
              object_kind = Table;
              table_name = tname;
              object_name = tname;
              detail = "Unexpected table in live database.";
            };
          ]
      | None, Some _ ->
          [
            {
              object_kind = Table;
              table_name = tname;
              object_name = tname;
              detail = "Missing table in live database.";
            };
          ]
      | Some lt, Some et ->
          let col_diffs =
            diff_named_list ~object_kind:Column ~table_name:tname
              ~name_of:(fun (c : column_snapshot) -> c.name)
              ~equal_item:( = )
              ~describe_diff:(fun l e ->
                Printf.sprintf
                  "live=(%s, nullable=%b, pk=%s, default=%s) vs expected=(%s, \
                   nullable=%b, pk=%s, default=%s)"
                  l.physical_type l.nullable
                  (Option.fold ~none:"none" ~some:string_of_int l.pk_ordinal)
                  (Option.value l.default_expr ~default:"none")
                  e.physical_type e.nullable
                  (Option.fold ~none:"none" ~some:string_of_int e.pk_ordinal)
                  (Option.value e.default_expr ~default:"none"))
              ~live_items:lt.columns ~expected_items:et.columns
          in
          let idx_diffs =
            diff_named_list ~object_kind:Index ~table_name:tname
              ~name_of:(fun (i : index_snapshot) -> i.name)
              ~equal_item:( = )
              ~describe_diff:(fun l e ->
                Printf.sprintf "live=(%s) vs expected=(%s)" l.definition
                  e.definition)
              ~live_items:lt.indexes ~expected_items:et.indexes
          in
          let fk_diffs =
            diff_named_list ~object_kind:Foreign_key ~table_name:tname
              ~name_of:(fun (f : fk_snapshot) -> f.name)
              ~equal_item:( = )
              ~describe_diff:(fun l e ->
                Printf.sprintf
                  "live=(%s -> %s(%s) ON DELETE %s ON UPDATE %s) vs \
                   expected=(%s -> %s(%s) ON DELETE %s ON UPDATE %s)"
                  (String.concat "," l.from_columns)
                  l.ref_table
                  (String.concat "," l.to_columns)
                  (fk_action_to_string l.on_delete)
                  (fk_action_to_string l.on_update)
                  (String.concat "," e.from_columns)
                  e.ref_table
                  (String.concat "," e.to_columns)
                  (fk_action_to_string e.on_delete)
                  (fk_action_to_string e.on_update))
              ~live_items:lt.foreign_keys ~expected_items:et.foreign_keys
          in
          let chk_diffs =
            diff_named_list ~object_kind:Check_constraint ~table_name:tname
              ~name_of:(fun (c : check_snapshot) -> c.name)
              ~equal_item:( = )
              ~describe_diff:(fun l e ->
                Printf.sprintf "live=(%s) vs expected=(%s)" l.expression
                  e.expression)
              ~live_items:lt.checks ~expected_items:et.checks
          in
          col_diffs @ idx_diffs @ fk_diffs @ chk_diffs
      | None, None -> [])
    all_tables

(* -------------------------------------------------------------------------- *)
(* Cross-dialect logical schema projection and parity verification            *)
(* -------------------------------------------------------------------------- *)

type logical_type =
  | Text_like
  | Integer_like
  | Bool_or_int
  | Real_like
  | Blob_like
  | Other of string

let logical_type_to_string = function
  | Text_like -> "text_like"
  | Integer_like -> "integer_like"
  | Bool_or_int -> "bool_or_int"
  | Real_like -> "real_like"
  | Blob_like -> "blob_like"
  | Other s -> "other:" ^ s

let logical_types_compatible a b =
  a = b
  || (a = Bool_or_int && b = Integer_like)
  || (a = Integer_like && b = Bool_or_int)

let strip_type_parens s =
  match String.index_opt s '(' with
  | Some idx -> String.trim (String.sub s 0 idx)
  | None -> String.trim s

let logical_type_of_postgres udt =
  match String.lowercase_ascii (strip_type_parens udt) with
  | "uuid" | "text" | "varchar" | "bpchar" | "timestamptz" | "timestamp"
  | "jsonb" | "json" ->
      Text_like
  | "int2" | "int4" | "int8" -> Integer_like
  | "bool" -> Bool_or_int
  | "float4" | "float8" | "numeric" -> Real_like
  | "bytea" -> Blob_like
  | other -> Other other

let logical_type_of_sqlite decl =
  match String.uppercase_ascii (strip_type_parens decl) with
  | "TEXT" | "VARCHAR" | "CHAR" | "CHARACTER" | "CLOB" -> Text_like
  | "INTEGER" | "INT" | "BIGINT" | "SMALLINT" | "TINYINT" | "MEDIUMINT" ->
      Integer_like
  | "BOOLEAN" | "BOOL" -> Bool_or_int
  | "REAL" | "FLOAT" | "DOUBLE" | "DOUBLE PRECISION" | "NUMERIC" | "DECIMAL" ->
      Real_like
  | "BLOB" -> Blob_like
  | other -> Other (String.lowercase_ascii other)

type logical_column = {
  lcol_name : string;
  lcol_type : logical_type;
  lcol_nullable : bool;
}

type logical_secondary_index = {
  lidx_name : string;
  lidx_columns : (string * sort_dir) list;
  lidx_is_partial : bool;
}

type logical_fk = {
  lfk_from : string list;
  lfk_ref_table : string;
  lfk_to : string list;
  lfk_on_delete : fk_action;
  lfk_on_update : fk_action;
}

type logical_table = {
  ltbl_name : string;
  ltbl_columns : logical_column list;
  ltbl_pk_columns : string list;
  ltbl_unique_sets : (string * sort_dir) list list;
  ltbl_secondary_indexes : logical_secondary_index list;
  ltbl_foreign_keys : logical_fk list;
}

let compare_col_dir (c1, d1) (c2, d2) =
  let c = String.compare c1 c2 in
  if c <> 0 then c
  else String.compare (sort_dir_to_string d1) (sort_dir_to_string d2)

let compare_col_dir_list a b = List.compare compare_col_dir a b

let compare_logical_fk a b =
  let c = List.compare String.compare a.lfk_from b.lfk_from in
  if c <> 0 then c
  else
    let c = String.compare a.lfk_ref_table b.lfk_ref_table in
    if c <> 0 then c
    else
      let c = List.compare String.compare a.lfk_to b.lfk_to in
      if c <> 0 then c
      else
        let c =
          String.compare
            (fk_action_to_string a.lfk_on_delete)
            (fk_action_to_string b.lfk_on_delete)
        in
        if c <> 0 then c
        else
          String.compare
            (fk_action_to_string a.lfk_on_update)
            (fk_action_to_string b.lfk_on_update)

let format_col_dir_list cols =
  "("
  ^ String.concat ", "
      (List.map
         (fun (c, d) -> match d with Asc -> c | Desc -> c ^ " DESC")
         cols)
  ^ ")"

let format_logical_fk fk =
  Printf.sprintf "(%s) -> %s(%s) ON DELETE %s ON UPDATE %s"
    (String.concat ", " fk.lfk_from)
    fk.lfk_ref_table
    (String.concat ", " fk.lfk_to)
    (fk_action_to_string fk.lfk_on_delete)
    (fk_action_to_string fk.lfk_on_update)

let dedup_sorted cmp xs =
  let rec loop acc = function
    | [] -> List.rev acc
    | [ x ] -> List.rev (x :: acc)
    | x :: (y :: _ as rest) ->
        if cmp x y = 0 then loop acc rest else loop (x :: acc) rest
  in
  loop [] (List.sort cmp xs)

let project_logical (snap : catalog_snapshot) : logical_table list =
  let map_type =
    match snap.dialect with
    | Camavel_db.Dialect.Postgres -> logical_type_of_postgres
    | Camavel_db.Dialect.Sqlite -> logical_type_of_sqlite
  in
  snap.tables
  |> List.map (fun (t : table_snapshot) ->
      let ltbl_columns =
        t.columns
        |> List.map (fun (c : column_snapshot) ->
            {
              lcol_name = c.name;
              lcol_type = map_type c.physical_type;
              lcol_nullable = c.nullable;
            })
        |> List.sort (fun a b -> String.compare a.lcol_name b.lcol_name)
      in
      let ltbl_pk_columns =
        t.columns
        |> List.filter_map (fun (c : column_snapshot) ->
            Option.map (fun ord -> (ord, c.name)) c.pk_ordinal)
        |> List.sort (fun (o1, _) (o2, _) -> Int.compare o1 o2)
        |> List.map snd
      in
      let ltbl_unique_sets =
        t.indexes
        |> List.filter_map (fun (idx : index_snapshot) ->
            if idx.is_unique && not idx.is_primary then Some idx.columns
            else None)
        |> dedup_sorted compare_col_dir_list
      in
      let ltbl_secondary_indexes =
        t.indexes
        |> List.filter_map (fun (idx : index_snapshot) ->
            if (not idx.is_unique) && not idx.is_primary then
              Some
                {
                  lidx_name = idx.name;
                  lidx_columns = idx.columns;
                  lidx_is_partial = idx.is_partial;
                }
            else None)
        |> List.sort (fun a b -> String.compare a.lidx_name b.lidx_name)
      in
      let ltbl_foreign_keys =
        t.foreign_keys
        |> List.map (fun (fk : fk_snapshot) ->
            {
              lfk_from = fk.from_columns;
              lfk_ref_table = fk.ref_table;
              lfk_to = fk.to_columns;
              lfk_on_delete = fk.on_delete;
              lfk_on_update = fk.on_update;
            })
        |> dedup_sorted compare_logical_fk
      in
      {
        ltbl_name = t.name;
        ltbl_columns;
        ltbl_pk_columns;
        ltbl_unique_sets;
        ltbl_secondary_indexes;
        ltbl_foreign_keys;
      })
  |> List.sort (fun a b -> String.compare a.ltbl_name b.ltbl_name)

let logical_schema_to_yojson (tables : logical_table list) =
  `List
    (List.map
       (fun t ->
         `Assoc
           [
             ("name", `String t.ltbl_name);
             ( "columns",
               `List
                 (List.map
                    (fun c ->
                      `Assoc
                        [
                          ("name", `String c.lcol_name);
                          ( "typeFamily",
                            `String (logical_type_to_string c.lcol_type) );
                          ("nullable", `Bool c.lcol_nullable);
                        ])
                    t.ltbl_columns) );
             ( "primaryKey",
               `List (List.map (fun s -> `String s) t.ltbl_pk_columns) );
             ( "uniqueConstraints",
               `List
                 (List.map
                    (fun cols -> `List (List.map col_dir_to_yojson cols))
                    t.ltbl_unique_sets) );
             ( "secondaryIndexes",
               `List
                 (List.map
                    (fun idx ->
                      `Assoc
                        [
                          ("name", `String idx.lidx_name);
                          ( "columns",
                            `List (List.map col_dir_to_yojson idx.lidx_columns)
                          );
                          ("isPartial", `Bool idx.lidx_is_partial);
                        ])
                    t.ltbl_secondary_indexes) );
             ( "foreignKeys",
               `List
                 (List.map
                    (fun fk ->
                      `Assoc
                        [
                          ( "fromColumns",
                            `List (List.map (fun s -> `String s) fk.lfk_from) );
                          ("refTable", `String fk.lfk_ref_table);
                          ( "toColumns",
                            `List (List.map (fun s -> `String s) fk.lfk_to) );
                          ( "onDelete",
                            `String (fk_action_to_string fk.lfk_on_delete) );
                          ( "onUpdate",
                            `String (fk_action_to_string fk.lfk_on_update) );
                        ])
                    t.ltbl_foreign_keys) );
           ])
       tables)

let compare_dialect_parity ~(postgres : catalog_snapshot)
    ~(sqlite : catalog_snapshot) : parity_report =
  let pg_logical = project_logical postgres in
  let sq_logical = project_logical sqlite in
  let pg_fp = sha256_json (logical_schema_to_yojson pg_logical) in
  let sq_fp = sha256_json (logical_schema_to_yojson sq_logical) in
  let pg_tbl = Hashtbl.create (List.length pg_logical + 4) in
  let sq_tbl = Hashtbl.create (List.length sq_logical + 4) in
  List.iter (fun t -> Hashtbl.replace pg_tbl t.ltbl_name t) pg_logical;
  List.iter (fun t -> Hashtbl.replace sq_tbl t.ltbl_name t) sq_logical;
  let all_tables =
    let seen = Hashtbl.create 16 in
    List.iter (fun t -> Hashtbl.replace seen t.ltbl_name ()) pg_logical;
    List.iter (fun t -> Hashtbl.replace seen t.ltbl_name ()) sq_logical;
    Hashtbl.fold (fun k () acc -> k :: acc) seen [] |> List.sort String.compare
  in
  let diffs =
    List.concat_map
      (fun tname ->
        match
          (Hashtbl.find_opt pg_tbl tname, Hashtbl.find_opt sq_tbl tname)
        with
        | Some _, None ->
            [
              {
                object_kind = Table;
                table_name = tname;
                object_name = tname;
                detail =
                  "Table exists in PostgreSQL 16 but is missing in SQLite 3.";
              };
            ]
        | None, Some _ ->
            [
              {
                object_kind = Table;
                table_name = tname;
                object_name = tname;
                detail =
                  "Table exists in SQLite 3 but is missing in PostgreSQL 16.";
              };
            ]
        | Some pt, Some st ->
            let col_diffs =
              let pmap = Hashtbl.create 16 in
              let smap = Hashtbl.create 16 in
              List.iter
                (fun c -> Hashtbl.replace pmap c.lcol_name c)
                pt.ltbl_columns;
              List.iter
                (fun c -> Hashtbl.replace smap c.lcol_name c)
                st.ltbl_columns;
              let cnames =
                let seen = Hashtbl.create 16 in
                List.iter
                  (fun c -> Hashtbl.replace seen c.lcol_name ())
                  pt.ltbl_columns;
                List.iter
                  (fun c -> Hashtbl.replace seen c.lcol_name ())
                  st.ltbl_columns;
                Hashtbl.fold (fun k () acc -> k :: acc) seen []
                |> List.sort String.compare
              in
              List.filter_map
                (fun cname ->
                  match
                    (Hashtbl.find_opt pmap cname, Hashtbl.find_opt smap cname)
                  with
                  | Some _, None ->
                      Some
                        {
                          object_kind = Column;
                          table_name = tname;
                          object_name = cname;
                          detail =
                            "Column exists in PostgreSQL 16 but is missing in \
                             SQLite 3.";
                        }
                  | None, Some _ ->
                      Some
                        {
                          object_kind = Column;
                          table_name = tname;
                          object_name = cname;
                          detail =
                            "Column exists in SQLite 3 but is missing in \
                             PostgreSQL 16.";
                        }
                  | Some pc, Some sc ->
                      if
                        pc.lcol_nullable = sc.lcol_nullable
                        && logical_types_compatible pc.lcol_type sc.lcol_type
                      then None
                      else
                        Some
                          {
                            object_kind = Column;
                            table_name = tname;
                            object_name = cname;
                            detail =
                              Printf.sprintf
                                "PostgreSQL=(%s, nullable=%b) vs SQLite=(%s, \
                                 nullable=%b)"
                                (logical_type_to_string pc.lcol_type)
                                pc.lcol_nullable
                                (logical_type_to_string sc.lcol_type)
                                sc.lcol_nullable;
                          }
                  | None, None -> None)
                cnames
            in
            let pk_diffs =
              if pt.ltbl_pk_columns = st.ltbl_pk_columns then []
              else
                [
                  {
                    object_kind = Primary_key;
                    table_name = tname;
                    object_name = tname ^ "_pkey";
                    detail =
                      Printf.sprintf "PostgreSQL PK=(%s) vs SQLite PK=(%s)"
                        (String.concat ", " pt.ltbl_pk_columns)
                        (String.concat ", " st.ltbl_pk_columns);
                  };
                ]
            in
            let uniq_diffs =
              let pset = List.map format_col_dir_list pt.ltbl_unique_sets in
              let sset = List.map format_col_dir_list st.ltbl_unique_sets in
              let missing_in_sqlite =
                List.filter (fun u -> not (List.mem u sset)) pset
                |> List.map (fun u ->
                    {
                      object_kind = Unique_constraint;
                      table_name = tname;
                      object_name = u;
                      detail =
                        "Unique constraint exists in PostgreSQL 16 but is \
                         missing in SQLite 3.";
                    })
              in
              let missing_in_pg =
                List.filter (fun u -> not (List.mem u pset)) sset
                |> List.map (fun u ->
                    {
                      object_kind = Unique_constraint;
                      table_name = tname;
                      object_name = u;
                      detail =
                        "Unique constraint exists in SQLite 3 but is missing \
                         in PostgreSQL 16.";
                    })
              in
              missing_in_sqlite @ missing_in_pg
            in
            let idx_diffs =
              let pmap = Hashtbl.create 8 in
              let smap = Hashtbl.create 8 in
              List.iter
                (fun i -> Hashtbl.replace pmap i.lidx_name i)
                pt.ltbl_secondary_indexes;
              List.iter
                (fun i -> Hashtbl.replace smap i.lidx_name i)
                st.ltbl_secondary_indexes;
              let inames =
                let seen = Hashtbl.create 8 in
                List.iter
                  (fun i -> Hashtbl.replace seen i.lidx_name ())
                  pt.ltbl_secondary_indexes;
                List.iter
                  (fun i -> Hashtbl.replace seen i.lidx_name ())
                  st.ltbl_secondary_indexes;
                Hashtbl.fold (fun k () acc -> k :: acc) seen []
                |> List.sort String.compare
              in
              List.filter_map
                (fun iname ->
                  match
                    (Hashtbl.find_opt pmap iname, Hashtbl.find_opt smap iname)
                  with
                  | Some _, None ->
                      Some
                        {
                          object_kind = Index;
                          table_name = tname;
                          object_name = iname;
                          detail =
                            "Secondary index exists in PostgreSQL 16 but is \
                             missing in SQLite 3.";
                        }
                  | None, Some _ ->
                      Some
                        {
                          object_kind = Index;
                          table_name = tname;
                          object_name = iname;
                          detail =
                            "Secondary index exists in SQLite 3 but is missing \
                             in PostgreSQL 16.";
                        }
                  | Some pi, Some si ->
                      if pi = si then None
                      else
                        Some
                          {
                            object_kind = Index;
                            table_name = tname;
                            object_name = iname;
                            detail =
                              Printf.sprintf
                                "PostgreSQL=(cols=%s, partial=%b) vs \
                                 SQLite=(cols=%s, partial=%b)"
                                (format_col_dir_list pi.lidx_columns)
                                pi.lidx_is_partial
                                (format_col_dir_list si.lidx_columns)
                                si.lidx_is_partial;
                          }
                  | None, None -> None)
                inames
            in
            let fk_diffs =
              let fk_key fk =
                Printf.sprintf "(%s)->%s(%s)"
                  (String.concat "," fk.lfk_from)
                  fk.lfk_ref_table
                  (String.concat "," fk.lfk_to)
              in
              let pmap = Hashtbl.create 4 in
              let smap = Hashtbl.create 4 in
              List.iter
                (fun fk -> Hashtbl.replace pmap (fk_key fk) fk)
                pt.ltbl_foreign_keys;
              List.iter
                (fun fk -> Hashtbl.replace smap (fk_key fk) fk)
                st.ltbl_foreign_keys;
              let keys =
                let seen = Hashtbl.create 8 in
                List.iter
                  (fun fk -> Hashtbl.replace seen (fk_key fk) ())
                  pt.ltbl_foreign_keys;
                List.iter
                  (fun fk -> Hashtbl.replace seen (fk_key fk) ())
                  st.ltbl_foreign_keys;
                Hashtbl.fold (fun k () acc -> k :: acc) seen []
                |> List.sort String.compare
              in
              List.filter_map
                (fun k ->
                  match (Hashtbl.find_opt pmap k, Hashtbl.find_opt smap k) with
                  | Some _, None ->
                      Some
                        {
                          object_kind = Foreign_key;
                          table_name = tname;
                          object_name = k;
                          detail =
                            "Foreign key exists in PostgreSQL 16 but is \
                             missing in SQLite 3.";
                        }
                  | None, Some _ ->
                      Some
                        {
                          object_kind = Foreign_key;
                          table_name = tname;
                          object_name = k;
                          detail =
                            "Foreign key exists in SQLite 3 but is missing in \
                             PostgreSQL 16.";
                        }
                  | Some pf, Some sf ->
                      if pf = sf then None
                      else
                        Some
                          {
                            object_kind = Foreign_key;
                            table_name = tname;
                            object_name = k;
                            detail =
                              Printf.sprintf "PostgreSQL=(%s) vs SQLite=(%s)"
                                (format_logical_fk pf) (format_logical_fk sf);
                          }
                  | None, None -> None)
                keys
            in
            col_diffs @ pk_diffs @ uniq_diffs @ idx_diffs @ fk_diffs
        | None, None -> [])
      all_tables
  in
  {
    checked = true;
    matches = diffs = [];
    postgres_logical_fingerprint = Some pg_fp;
    sqlite_logical_fingerprint = Some sq_fp;
    diffs;
  }

(* -------------------------------------------------------------------------- *)
(* Disposable reference migration + full Drift.check                          *)
(* -------------------------------------------------------------------------- *)

let ref_counter = Atomic.make 0

let next_ref_suffix () =
  let n = Atomic.fetch_and_add ref_counter 1 + 1 in
  Printf.sprintf "%d_%d_%d" (Unix.getpid ())
    (int_of_float (Unix.gettimeofday () *. 1000.0) mod 1_000_000)
    n

let remove_if_exists path =
  if Sys.file_exists path then try Sys.remove path with _ -> ()

let build_pg_reference_snapshot ~sw ~env ~database_url ~(config : Runner.config)
    ~migrations =
  let ref_schema = "camavel_drift_ref_" ^ next_ref_suffix () in
  let create_sql =
    Printf.sprintf "CREATE SCHEMA %s" (quote_pg_ident ref_schema)
  in
  let drop_sql =
    Printf.sprintf "DROP SCHEMA IF EXISTS %s CASCADE"
      (quote_pg_ident ref_schema)
  in
  with_connection ~sw ~env ~database_url (fun admin_conn ->
      match exec_oneshot admin_conn create_sql with
      | Error err ->
          Error
            (Runner.Connection_failed
               (scrub_secrets ~database_url (Caqti_error.show err)))
      | Ok () ->
          Fun.protect
            ~finally:(fun () ->
              Eio.Cancel.protect (fun () ->
                  ignore (exec_oneshot admin_conn drop_sql)))
            (fun () ->
              let ref_config =
                {
                  config with
                  target_schema = Some ref_schema;
                  advisory_lock_obj_id = None;
                }
              in
              match
                Runner.up_migrations ~sw ~env ~database_url ~config:ref_config
                  ~migrations
              with
              | Error _ as e -> e
              | Ok _ ->
                  inspect_catalog ~sw ~env ~database_url
                    ~target_schema:ref_schema ()))

let build_sqlite_reference_snapshot ~sw ~env ~(config : Runner.config)
    ~migrations =
  let tmp_path =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_drift_ref_%s.sqlite3" (next_ref_suffix ()))
  in
  let tmp_uri = Uri.of_string ("sqlite3://" ^ tmp_path) in
  Fun.protect
    ~finally:(fun () ->
      remove_if_exists tmp_path;
      remove_if_exists (tmp_path ^ "-wal");
      remove_if_exists (tmp_path ^ "-shm");
      remove_if_exists (tmp_path ^ ".migrate.lock"))
    (fun () ->
      let ref_config =
        { config with target_schema = None; advisory_lock_obj_id = None }
      in
      match
        Runner.up_migrations ~sw ~env ~database_url:tmp_uri ~config:ref_config
          ~migrations
      with
      | Error _ as e -> e
      | Ok _ -> inspect_catalog ~sw ~env ~database_url:tmp_uri ())

let validate_ledger_for_drift ~(ledger : Ledger.row list)
    ~(files : Runner.migration_file list) =
  let file_map = Hashtbl.create (List.length files + 4) in
  List.iter
    (fun (mf : Runner.migration_file) -> Hashtbl.replace file_map mf.version mf)
    files;
  let applied_rows =
    List.filter (fun (r : Ledger.row) -> r.state = Ledger.Applied) ledger
  in
  let nontx_rows =
    List.filter (fun (r : Ledger.row) -> r.state = Ledger.Failed_nontx) ledger
  in
  let rec check_applied acc = function
    | [] -> Ok (List.rev acc)
    | (row : Ledger.row) :: rest -> (
        match Hashtbl.find_opt file_map row.version with
        | None ->
            Error
              (Runner.Missing_applied_file
                 {
                   version = row.version;
                   name = row.name;
                   recorded_checksum = row.checksum_sha256;
                 })
        | Some mf ->
            if not (String.equal mf.checksum_sha256 row.checksum_sha256) then
              Error
                (Runner.Checksum_mismatch
                   {
                     version = row.version;
                     name = row.name;
                     expected = row.checksum_sha256;
                     actual = mf.checksum_sha256;
                   })
            else check_applied (mf :: acc) rest)
  in
  match check_applied [] applied_rows with
  | Error _ as e -> e
  | Ok applied_mfs -> (
      match nontx_rows with
      | [] -> Ok applied_mfs
      | row :: _ ->
          Error
            (Runner.Blocked_by_failed_nontx
               {
                 version = row.version;
                 name = row.name;
                 applied_at = row.applied_at;
                 recovery_commands =
                   Runner.recovery_commands_for ~version:row.version;
               }))

let filter_versions_matching ~(applied : Runner.migration_file list)
    (candidates : Runner.migration_file list) =
  let set = Hashtbl.create (List.length applied + 4) in
  List.iter
    (fun (mf : Runner.migration_file) -> Hashtbl.replace set mf.version ())
    applied;
  List.filter
    (fun (mf : Runner.migration_file) -> Hashtbl.mem set mf.version)
    candidates

let check ~sw ~env ~database_url ?postgres_parity_url ?(check_parity = true)
    ~(config : Runner.config) () =
  match Runner.dialect_of_uri database_url with
  | Error _ as e -> e
  | Ok dialect -> (
      match Runner.discover ~dialect ~migrations_dir:config.migrations_dir with
      | Error _ as e -> e
      | Ok disk_files -> (
          let ledger_and_live =
            with_connection ~sw ~env ~database_url (fun conn ->
                let schema_setup =
                  match (dialect, config.target_schema) with
                  | Camavel_db.Dialect.Postgres, Some s -> (
                      match
                        exec_oneshot conn
                          (Printf.sprintf "SET search_path TO %s"
                             (quote_pg_ident s))
                      with
                      | Ok () -> Ok ()
                      | Error err ->
                          Error
                            (Runner.Connection_failed
                               (scrub_secrets ~database_url
                                  (Caqti_error.show err))))
                  | _ -> Ok ()
                in
                match schema_setup with
                | Error _ as e -> e
                | Ok () -> (
                    match Ledger.exists ~dialect conn with
                    | Error msg ->
                        Error
                          (Runner.Connection_failed
                             (scrub_secrets ~database_url msg))
                    | Ok has_ledger -> (
                        let ledger_res =
                          if has_ledger then
                            match Ledger.list_rows ~dialect conn with
                            | Ok rows -> Ok rows
                            | Error msg ->
                                Error
                                  (Runner.Connection_failed
                                     (scrub_secrets ~database_url msg))
                          else Ok []
                        in
                        match ledger_res with
                        | Error _ as e -> e
                        | Ok ledger -> (
                            match
                              validate_ledger_for_drift ~ledger
                                ~files:disk_files
                            with
                            | Error _ as e -> e
                            | Ok applied_mfs -> (
                                match
                                  inspect_catalog_on_conn ~dialect ~database_url
                                    ?target_schema:config.target_schema conn
                                with
                                | Error _ as e -> e
                                | Ok live_snap -> Ok (applied_mfs, live_snap))))
                    ))
          in
          match ledger_and_live with
          | Error _ as e -> e
          | Ok (applied_mfs, live_snap) -> (
              let expected_res =
                match dialect with
                | Camavel_db.Dialect.Postgres ->
                    build_pg_reference_snapshot ~sw ~env ~database_url ~config
                      ~migrations:applied_mfs
                | Camavel_db.Dialect.Sqlite ->
                    build_sqlite_reference_snapshot ~sw ~env ~config
                      ~migrations:applied_mfs
              in
              match expected_res with
              | Error _ as e -> e
              | Ok expected_snap -> (
                  let live_fingerprint = catalog_fingerprint live_snap in
                  let expected_fingerprint =
                    catalog_fingerprint expected_snap
                  in
                  let diffs =
                    diff_catalogs ~live:live_snap ~expected:expected_snap
                  in
                  let live_matches =
                    diffs = []
                    && String.equal live_fingerprint expected_fingerprint
                  in
                  let skipped_parity : parity_report =
                    {
                      checked = false;
                      matches = true;
                      postgres_logical_fingerprint = None;
                      sqlite_logical_fingerprint = None;
                      diffs = [];
                    }
                  in
                  let parity_res =
                    if not check_parity then Ok skipped_parity
                    else
                      match dialect with
                      | Camavel_db.Dialect.Postgres -> (
                          match
                            Runner.discover ~dialect:Camavel_db.Dialect.Sqlite
                              ~migrations_dir:config.migrations_dir
                          with
                          | Error _ as e -> e
                          | Ok sqlite_files -> (
                              let sqlite_applied =
                                filter_versions_matching ~applied:applied_mfs
                                  sqlite_files
                              in
                              match
                                build_sqlite_reference_snapshot ~sw ~env ~config
                                  ~migrations:sqlite_applied
                              with
                              | Error _ as e -> e
                              | Ok sqlite_snap ->
                                  Ok
                                    (compare_dialect_parity
                                       ~postgres:expected_snap
                                       ~sqlite:sqlite_snap)))
                      | Camavel_db.Dialect.Sqlite -> (
                          match postgres_parity_url with
                          | None -> Ok skipped_parity
                          | Some pg_url -> (
                              match Runner.dialect_of_uri pg_url with
                              | Error _ as e -> e
                              | Ok Camavel_db.Dialect.Sqlite ->
                                  Error
                                    (Runner.Invalid_database_url
                                       (Printf.sprintf
                                          "--postgres-parity-url must be a \
                                           PostgreSQL URI (%s)"
                                          (Runner.redact_uri pg_url)))
                              | Ok Camavel_db.Dialect.Postgres -> (
                                  match
                                    Runner.discover
                                      ~dialect:Camavel_db.Dialect.Postgres
                                      ~migrations_dir:config.migrations_dir
                                  with
                                  | Error _ as e -> e
                                  | Ok pg_files -> (
                                      let pg_applied =
                                        filter_versions_matching
                                          ~applied:applied_mfs pg_files
                                      in
                                      match
                                        build_pg_reference_snapshot ~sw ~env
                                          ~database_url:pg_url ~config
                                          ~migrations:pg_applied
                                      with
                                      | Error _ as e -> e
                                      | Ok pg_snap ->
                                          Ok
                                            (compare_dialect_parity
                                               ~postgres:pg_snap
                                               ~sqlite:expected_snap)))))
                  in
                  match parity_res with
                  | Error _ as e -> e
                  | Ok dialect_parity ->
                      let matches =
                        live_matches
                        && ((not dialect_parity.checked)
                           || dialect_parity.matches)
                      in
                      Ok
                        {
                          dialect;
                          matches;
                          live_matches;
                          live_fingerprint;
                          expected_fingerprint;
                          diffs;
                          dialect_parity;
                        }))))

(* -------------------------------------------------------------------------- *)
(* JSON serialization                                                         *)
(* -------------------------------------------------------------------------- *)

let diff_item_to_yojson (d : diff_item) : Yojson.Safe.t =
  `Assoc
    [
      ("objectKind", `String (object_kind_to_string d.object_kind));
      ("tableName", `String d.table_name);
      ("objectName", `String d.object_name);
      ("detail", `String d.detail);
    ]

let parity_report_to_yojson (p : parity_report) : Yojson.Safe.t =
  `Assoc
    [
      ("checked", `Bool p.checked);
      ("matches", `Bool p.matches);
      ("postgresLogicalFingerprint", opt_string p.postgres_logical_fingerprint);
      ("sqliteLogicalFingerprint", opt_string p.sqlite_logical_fingerprint);
      ("diffs", `List (List.map diff_item_to_yojson p.diffs));
    ]

let report_data_to_yojson (r : report) : Yojson.Safe.t =
  `Assoc
    [
      ("dialect", `String (Camavel_db.Dialect.to_string r.dialect));
      ("matches", `Bool r.matches);
      ("liveMatches", `Bool r.live_matches);
      ("liveFingerprint", `String r.live_fingerprint);
      ("expectedFingerprint", `String r.expected_fingerprint);
      ("diffs", `List (List.map diff_item_to_yojson r.diffs));
      ("dialectParity", parity_report_to_yojson r.dialect_parity);
    ]
