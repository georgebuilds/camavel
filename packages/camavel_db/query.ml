let pg_notify_req =
  Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_db.Query.pg_notify"
    ~module_path:"packages/camavel_db/query.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->! Caqti_type.string)
      @@ "SELECT pg_notify(?, ?)::text")

let exec ?name tx req param =
  let op = Option.value name ~default:"Camavel_db.Query.exec" in
  Tx.Internal.run_call tx ~op ?name (fun (module C) -> C.exec req param)

let find ?name tx req param =
  let op = Option.value name ~default:"Camavel_db.Query.find" in
  Tx.Internal.run_call tx ~op ?name (fun (module C) -> C.find req param)

let find_opt ?name tx req param =
  let op = Option.value name ~default:"Camavel_db.Query.find_opt" in
  Tx.Internal.run_call tx ~op ?name (fun (module C) -> C.find_opt req param)

let find_or_fail ?name ~resource ~id tx req param =
  match find_opt ?name tx req param with
  | Some row -> Ok row
  | None -> Error (`Not_found { Error.resource; id })

let find_or_fail_exn ?name ~resource ~id tx req param =
  match find_opt ?name tx req param with
  | Some row -> row
  | None -> raise (Error.Record_not_found { Error.resource; id })

let collect_list ?name tx req param =
  let op = Option.value name ~default:"Camavel_db.Query.collect_list" in
  Tx.Internal.run_call tx ~op ?name (fun (module C) -> C.collect_list req param)

let count_rows ?name tx req param =
  let op = Option.value name ~default:"Camavel_db.Query.count_rows" in
  Tx.Internal.run_call tx ~op ?name (fun (module C) ->
      C.fold req (fun _ n -> n + 1) param 0)

let notify tx ~channel ~payload =
  match Tx.dialect tx with
  | Dialect.Postgres ->
      ignore
        (find ~name:"Camavel_db.Query.pg_notify" tx pg_notify_req
           (channel, payload))
  | Dialect.Sqlite -> ()

module On_pool = struct
  let run_single ?name (pool : Pool.t) ~attempted_op
      (call : (module Caqti_eio.CONNECTION) -> ('a, [< Caqti_error.t ]) result)
      : 'a =
    Pool.Internal.check_nested_guard pool ~attempted_op;
    Pool.Internal.with_slot pool (fun conn poison_slot ->
        let (module C : Caqti_eio.CONNECTION) = conn in
        let t0 = Unix.gettimeofday () in
        let query_name = Option.value name ~default:attempted_op in
        let dialect = Pool.dialect pool in
        let emit ~outcome =
          let duration_ms =
            Float.max 0.0 ((Unix.gettimeofday () -. t0) *. 1000.0)
          in
          (match outcome with
          | Observer.Succeeded | Observer.Failed _ ->
              Observer.emit
                {
                  Observer.query_name;
                  dialect;
                  duration_ms;
                  in_transaction = false;
                }
          | Observer.Cancelled -> ());
          Observer.emit_telemetry
            {
              Observer.query_name;
              op = attempted_op;
              dialect;
              duration_ms;
              in_transaction = false;
              tx_id = None;
              outcome;
              trace_context = Trace_context.current ();
            }
        in
        match call (module C) with
        | Ok v ->
            emit ~outcome:Observer.Succeeded;
            v
        | Error err ->
            emit ~outcome:(Observer.Failed (Caqti_error.show err));
            Error.raise_caqti ?query_name:name err
        | exception (Eio.Cancel.Cancelled _ as exn) ->
            poison_slot := true;
            emit ~outcome:Observer.Cancelled;
            raise exn
        | exception exn ->
            poison_slot := true;
            emit ~outcome:(Observer.Failed (Printexc.to_string exn));
            raise exn)

  let exec ?name pool req param =
    run_single ?name pool ~attempted_op:"Camavel_db.Query.On_pool.exec"
      (fun (module C) -> C.exec req param)

  let find ?name pool req param =
    run_single ?name pool ~attempted_op:"Camavel_db.Query.On_pool.find"
      (fun (module C) -> C.find req param)

  let find_opt ?name pool req param =
    run_single ?name pool ~attempted_op:"Camavel_db.Query.On_pool.find_opt"
      (fun (module C) -> C.find_opt req param)

  let find_or_fail ?name ~resource ~id pool req param =
    match find_opt ?name pool req param with
    | Some row -> Ok row
    | None -> Error (`Not_found { Error.resource; id })

  let find_or_fail_exn ?name ~resource ~id pool req param =
    match find_opt ?name pool req param with
    | Some row -> row
    | None -> raise (Error.Record_not_found { Error.resource; id })

  let collect_list ?name pool req param =
    run_single ?name pool ~attempted_op:"Camavel_db.Query.On_pool.collect_list"
      (fun (module C) -> C.collect_list req param)
end

let is_ident_start = function
  | 'A' .. 'Z' | 'a' .. 'z' | '_' -> true
  | _ -> false

let is_ident_char = function
  | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' -> true
  | _ -> false

let validate_sql_identifier ~context name =
  let len = String.length name in
  if len = 0 then
    invalid_arg (Printf.sprintf "%s: identifier cannot be empty" context);
  let segments = String.split_on_char '.' name in
  List.iter
    (fun seg ->
      let slen = String.length seg in
      if slen = 0 || not (is_ident_start seg.[0]) then
        invalid_arg (Printf.sprintf "%s: unsafe SQL identifier %S" context name);
      for i = 1 to slen - 1 do
        if not (is_ident_char seg.[i]) then
          invalid_arg
            (Printf.sprintf "%s: unsafe SQL identifier %S" context name)
      done)
    segments

let validate_from_table ~context raw =
  let trimmed = String.trim raw in
  if trimmed = "" then
    invalid_arg (Printf.sprintf "%s: table name cannot be empty" context);
  let tokens =
    String.split_on_char ' ' trimmed
    |> List.filter (fun s -> String.length s > 0)
  in
  let check_single_ident tok =
    if String.contains tok '.' then
      invalid_arg (Printf.sprintf "%s: unsafe table alias %S" context raw);
    validate_sql_identifier ~context tok
  in
  match tokens with
  | [ tbl ] -> validate_sql_identifier ~context tbl
  | [ tbl; alias ] ->
      validate_sql_identifier ~context tbl;
      check_single_ident alias
  | [ tbl; as_kw; alias ] when String.uppercase_ascii as_kw = "AS" ->
      validate_sql_identifier ~context tbl;
      check_single_ident alias
  | _ ->
      invalid_arg
        (Printf.sprintf "%s: unsafe SQL table expression %S" context raw)

let validate_pg_cast ~context cast =
  let len = String.length cast in
  if len = 0 then
    invalid_arg (Printf.sprintf "%s: cast cannot be empty" context);
  let rec split_double_colon start i acc =
    if i >= len then List.rev (String.sub cast start (len - start) :: acc)
    else if i + 1 < len && cast.[i] = ':' && cast.[i + 1] = ':' then
      split_double_colon (i + 2) (i + 2)
        (String.sub cast start (i - start) :: acc)
    else split_double_colon start (i + 1) acc
  in
  let parts = split_double_colon 0 0 [] in
  List.iter
    (fun part ->
      let plen = String.length part in
      if plen = 0 then
        invalid_arg (Printf.sprintf "%s: unsafe SQL cast %S" context cast);
      let base =
        if plen >= 2 && String.ends_with ~suffix:"[]" part then
          String.sub part 0 (plen - 2)
        else part
      in
      validate_sql_identifier ~context base)
    parts

module Scope = struct
  type direction = Asc | Desc
  type param_pack = No_param | Some_param : 'a Caqti_type.t * 'a -> param_pack
  type predicate = { sql : string; param : param_pack }
  type order_clause = { column : string; direction : direction }
  type t = { predicates : predicate list; orders : order_clause list }

  let empty = { predicates = []; orders = [] }

  let where sql typ value =
    { predicates = [ { sql; param = Some_param (typ, value) } ]; orders = [] }

  let where_raw sql =
    let trimmed = String.trim sql in
    if trimmed = "" then empty
    else { predicates = [ { sql = trimmed; param = No_param } ]; orders = [] }

  let where_opt fn = function None -> empty | Some v -> fn v

  let and_ a b =
    { predicates = a.predicates @ b.predicates; orders = a.orders @ b.orders }

  let all scopes = List.fold_left and_ empty scopes

  let order_by ~column direction scope =
    validate_sql_identifier ~context:"Camavel_db.Query.Scope.order_by" column;
    { scope with orders = scope.orders @ [ { column; direction } ] }

  type compiled =
    | Compiled : {
        where_sql : string;
        order_sql : string;
        param_type : 'p Caqti_type.t;
        param_value : 'p;
      }
        -> compiled

  let combine_packs a b =
    match (a, b) with
    | No_param, x | x, No_param -> x
    | Some_param (t1, v1), Some_param (t2, v2) ->
        Some_param (Caqti_type.t2 t1 t2, (v1, v2))

  let direction_to_sql = function Asc -> "ASC" | Desc -> "DESC"

  let compile (scope : t) : compiled =
    let where_sql =
      match scope.predicates with
      | [] -> ""
      | [ p ] -> p.sql
      | ps ->
          ps |> List.map (fun p -> "(" ^ p.sql ^ ")") |> String.concat " AND "
    in
    let order_sql =
      scope.orders
      |> List.map (fun o -> o.column ^ " " ^ direction_to_sql o.direction)
      |> String.concat ", "
    in
    let pack =
      List.fold_left
        (fun acc p -> combine_packs acc p.param)
        No_param scope.predicates
    in
    match pack with
    | No_param ->
        Compiled
          {
            where_sql;
            order_sql;
            param_type = Caqti_type.unit;
            param_value = ();
          }
    | Some_param (param_type, param_value) ->
        Compiled { where_sql; order_sql; param_type; param_value }
end

module Base64url = struct
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"

  let encode s =
    let len = String.length s in
    let buf = Buffer.create ((len + 2) / 3 * 4) in
    let rec loop i =
      if i >= len then ()
      else
        let b0 = Char.code s.[i] in
        if i + 1 >= len then (
          Buffer.add_char buf alphabet.[b0 lsr 2];
          Buffer.add_char buf alphabet.[(b0 land 0x03) lsl 4])
        else
          let b1 = Char.code s.[i + 1] in
          if i + 2 >= len then (
            Buffer.add_char buf alphabet.[b0 lsr 2];
            Buffer.add_char buf alphabet.[((b0 land 0x03) lsl 4) lor (b1 lsr 4)];
            Buffer.add_char buf alphabet.[(b1 land 0x0f) lsl 2])
          else
            let b2 = Char.code s.[i + 2] in
            Buffer.add_char buf alphabet.[b0 lsr 2];
            Buffer.add_char buf alphabet.[((b0 land 0x03) lsl 4) lor (b1 lsr 4)];
            Buffer.add_char buf alphabet.[((b1 land 0x0f) lsl 2) lor (b2 lsr 6)];
            Buffer.add_char buf alphabet.[b2 land 0x3f];
            loop (i + 3)
    in
    loop 0;
    Buffer.contents buf

  let decode_char = function
    | 'A' .. 'Z' as c -> Some (Char.code c - Char.code 'A')
    | 'a' .. 'z' as c -> Some (Char.code c - Char.code 'a' + 26)
    | '0' .. '9' as c -> Some (Char.code c - Char.code '0' + 52)
    | '-' -> Some 62
    | '_' -> Some 63
    | _ -> None

  let decode raw =
    let s =
      let len = ref (String.length raw) in
      while !len > 0 && raw.[!len - 1] = '=' do
        decr len
      done;
      String.sub raw 0 !len
    in
    let len = String.length s in
    if len mod 4 = 1 then Error "Invalid base64url cursor length"
    else
      let buf = Buffer.create (len * 3 / 4) in
      let rec loop i =
        if i >= len then Ok (Buffer.contents buf)
        else
          match decode_char s.[i] with
          | None -> Error "Invalid base64url character in cursor"
          | Some v0 -> (
              match decode_char s.[i + 1] with
              | None -> Error "Invalid base64url character in cursor"
              | Some v1 -> (
                  Buffer.add_char buf (Char.chr ((v0 lsl 2) lor (v1 lsr 4)));
                  if i + 2 >= len then Ok (Buffer.contents buf)
                  else
                    match decode_char s.[i + 2] with
                    | None -> Error "Invalid base64url character in cursor"
                    | Some v2 -> (
                        Buffer.add_char buf
                          (Char.chr (((v1 land 0x0f) lsl 4) lor (v2 lsr 2)));
                        if i + 3 >= len then Ok (Buffer.contents buf)
                        else
                          match decode_char s.[i + 3] with
                          | None ->
                              Error "Invalid base64url character in cursor"
                          | Some v3 ->
                              Buffer.add_char buf
                                (Char.chr (((v2 land 0x03) lsl 6) lor v3));
                              loop (i + 4))))
      in
      loop 0
end

module Page = struct
  type 'a offset = {
    items : 'a list;
    page : int;
    per_page : int;
    total_count : int;
    total_pages : int;
    has_prev : bool;
    has_next : bool;
  }

  module Cursor = struct
    type t = { sort_value : string; tie_breaker_id : string; encoded : string }

    let encode ~sort_value ~tie_breaker_id =
      let json =
        `Assoc [ ("s", `String sort_value); ("id", `String tie_breaker_id) ]
      in
      let encoded = Base64url.encode (Yojson.Safe.to_string json) in
      { sort_value; tie_breaker_id; encoded }

    let decode raw =
      match Base64url.decode (String.trim raw) with
      | Error _ as e -> e
      | Ok decoded -> (
          match Yojson.Safe.from_string decoded with
          | `Assoc kvs -> (
              match (List.assoc_opt "s" kvs, List.assoc_opt "id" kvs) with
              | Some (`String s), Some (`String id) -> Ok (s, id)
              | _ -> Error "Cursor JSON must contain string fields 's' and 'id'"
              )
          | _ -> Error "Cursor JSON must be an object"
          | exception Yojson.Json_error msg ->
              Error ("Malformed cursor JSON: " ^ msg))

    let to_string t = t.encoded

    let of_string raw =
      match decode raw with
      | Ok (sort_value, tie_breaker_id) ->
          Ok { sort_value; tie_breaker_id; encoded = String.trim raw }
      | Error _ as e -> e

    let values t = (t.sort_value, t.tie_breaker_id)
  end

  type 'a keyset = {
    items : 'a list;
    per_page : int;
    has_more : bool;
    next_cursor : Cursor.t option;
  }

  let clamp_per_page n = max 1 (min 100 n)

  let rec take n lst =
    if n <= 0 then []
    else match lst with [] -> [] | hd :: tl -> hd :: take (n - 1) tl

  let rec last_opt = function
    | [] -> None
    | [ x ] -> Some x
    | _ :: tl -> last_opt tl

  type exec_target = Target_pool of Pool.t | Target_tx of Tx.t

  let target_dialect = function
    | Target_pool p -> Pool.dialect p
    | Target_tx tx -> Tx.dialect tx

  let target_find ~name target req param =
    match target with
    | Target_pool p -> On_pool.find ~name p req param
    | Target_tx tx -> find ~name tx req param

  let target_collect ~name target req param =
    match target with
    | Target_pool p -> On_pool.collect_list ~name p req param
    | Target_tx tx -> collect_list ~name tx req param

  let paginate_offset_impl ~name ~target ~select_columns ~from_table ~decode
      ~scope ~page ~per_page ~row_type =
    validate_from_table ~context:"Camavel_db.Query.Page.paginate_offset"
      from_table;
    let page = max 1 page in
    let per_page = clamp_per_page per_page in
    (* No row can exist beyond the largest offset that an [int] can hold. *)
    let offset =
      if page - 1 > max_int / per_page then None
      else Some ((page - 1) * per_page)
    in
    let (Scope.Compiled { where_sql; order_sql; param_type; param_value }) =
      Scope.compile scope
    in
    let where_clause = if where_sql = "" then "" else " WHERE " ^ where_sql in
    let order_clause =
      if order_sql = "" then "" else " ORDER BY " ^ order_sql
    in
    let count_sql =
      Printf.sprintf "SELECT COUNT(*) FROM %s%s" from_table where_clause
    in
    let count_req =
      Caqti_request.Infix.(param_type ->! Caqti_type.int64)
        ~oneshot:true count_sql
    in
    let total_count =
      Int64.to_int
        (target_find ~name:(name ^ ".count") target count_req param_value)
    in
    let rows_sql =
      Printf.sprintf "SELECT %s FROM %s%s%s LIMIT ? OFFSET ?" select_columns
        from_table where_clause order_clause
    in
    let rows_param_t = Caqti_type.(t2 param_type (t2 int int)) in
    let rows_req =
      Caqti_request.Infix.(rows_param_t ->* row_type) ~oneshot:true rows_sql
    in
    let raw_rows =
      match offset with
      | None -> []
      | Some offset ->
          target_collect ~name:(name ^ ".rows") target rows_req
            (param_value, (per_page, offset))
    in
    let items = List.filter_map decode raw_rows in
    let total_pages =
      if total_count = 0 then 0 else (total_count + per_page - 1) / per_page
    in
    {
      items;
      page;
      per_page;
      total_count;
      total_pages;
      has_prev = page > 1;
      has_next = page < total_pages;
    }

  let paginate_keyset_impl ~name ~target ~id_pg_cast ~sort_pg_cast
      ~cursor_of_raw ~select_columns ~from_table ~sort_column ~id_column
      ~direction ~row_type ~decode ~cursor_of_item ~scope ~after ~per_page =
    validate_from_table
      ~context:"Camavel_db.Query.Page.paginate_keyset(from_table)" from_table;
    validate_sql_identifier
      ~context:"Camavel_db.Query.Page.paginate_keyset(sort_column)" sort_column;
    validate_sql_identifier
      ~context:"Camavel_db.Query.Page.paginate_keyset(id_column)" id_column;
    Option.iter
      (validate_pg_cast
         ~context:"Camavel_db.Query.Page.paginate_keyset(sort_pg_cast)")
      sort_pg_cast;
    Option.iter
      (validate_pg_cast
         ~context:"Camavel_db.Query.Page.paginate_keyset(id_pg_cast)")
      id_pg_cast;
    let per_page = clamp_per_page per_page in
    let is_pg = Dialect.equal (target_dialect target) Dialect.Postgres in
    let sort_ph =
      match (is_pg, sort_pg_cast) with
      | true, Some cast -> "?::" ^ cast
      | _ -> "?"
    in
    let id_ph =
      match (is_pg, id_pg_cast) with
      | true, Some cast -> "?::" ^ cast
      | _ -> "?"
    in
    let op, dir_sql =
      match direction with
      | Scope.Desc -> ("<", "DESC")
      | Scope.Asc -> (">", "ASC")
    in
    let effective_scope =
      match after with
      | None -> scope
      | Some cursor ->
          let sort_val, id_val = Cursor.values cursor in
          let pred_sql =
            Printf.sprintf "(%s %s %s OR (%s = %s AND %s %s %s))" sort_column op
              sort_ph sort_column sort_ph id_column op id_ph
          in
          let cursor_scope =
            Scope.where pred_sql
              Caqti_type.(t3 string string string)
              (sort_val, sort_val, id_val)
          in
          Scope.and_ scope cursor_scope
    in
    let (Scope.Compiled { where_sql; param_type; param_value; _ }) =
      Scope.compile effective_scope
    in
    let where_clause = if where_sql = "" then "" else " WHERE " ^ where_sql in
    let sql =
      Printf.sprintf "SELECT %s FROM %s%s ORDER BY %s %s, %s %s LIMIT ?"
        select_columns from_table where_clause sort_column dir_sql id_column
        dir_sql
    in
    let rows_param_t = Caqti_type.(t2 param_type int) in
    let req =
      Caqti_request.Infix.(rows_param_t ->* row_type) ~oneshot:true sql
    in
    let raw_rows =
      target_collect ~name target req (param_value, per_page + 1)
    in
    let has_more = List.length raw_rows > per_page in
    let raw_page = if has_more then take per_page raw_rows else raw_rows in
    let items = List.filter_map decode raw_page in
    let next_cursor =
      if not has_more then None
      else
        match (cursor_of_raw, last_opt raw_page, last_opt items) with
        | Some of_raw, Some last_raw, _ ->
            let sort_value, tie_breaker_id = of_raw last_raw in
            Some (Cursor.encode ~sort_value ~tie_breaker_id)
        | None, _, Some item ->
            let sort_value, tie_breaker_id = cursor_of_item item in
            Some (Cursor.encode ~sort_value ~tie_breaker_id)
        | _ -> None
    in
    { items; per_page; has_more; next_cursor }

  module On_tx = struct
    let paginate_offset ?(name = "Camavel_db.Query.Page.On_tx.paginate_offset")
        tx ~select_columns ~from_table ~row_type ~decode ~scope ~page ~per_page
        =
      paginate_offset_impl ~name ~target:(Target_tx tx) ~select_columns
        ~from_table ~row_type ~decode ~scope ~page ~per_page

    let paginate_keyset ?(name = "Camavel_db.Query.Page.On_tx.paginate_keyset")
        ?id_pg_cast ?sort_pg_cast ?cursor_of_raw tx ~select_columns ~from_table
        ~sort_column ~id_column ~direction ~row_type ~decode ~cursor_of_item
        ~scope ~after ~per_page =
      paginate_keyset_impl ~name ~target:(Target_tx tx) ~id_pg_cast
        ~sort_pg_cast ~cursor_of_raw ~select_columns ~from_table ~sort_column
        ~id_column ~direction ~row_type ~decode ~cursor_of_item ~scope ~after
        ~per_page
  end

  let paginate_offset ?(name = "Camavel_db.Query.Page.paginate_offset") pool
      ~select_columns ~from_table ~row_type ~decode ~scope ~page ~per_page =
    match
      Tx.transaction ~sqlite_mode:`Deferred pool (fun tx ->
          Ok
            (On_tx.paginate_offset ~name tx ~select_columns ~from_table
               ~row_type ~decode ~scope ~page ~per_page))
    with
    | Ok page_res -> page_res
    | Error () -> assert false

  let paginate_keyset ?(name = "Camavel_db.Query.Page.paginate_keyset")
      ?id_pg_cast ?sort_pg_cast ?cursor_of_raw pool ~select_columns ~from_table
      ~sort_column ~id_column ~direction ~row_type ~decode ~cursor_of_item
      ~scope ~after ~per_page =
    paginate_keyset_impl ~name ~target:(Target_pool pool) ~id_pg_cast
      ~sort_pg_cast ~cursor_of_raw ~select_columns ~from_table ~sort_column
      ~id_column ~direction ~row_type ~decode ~cursor_of_item ~scope ~after
      ~per_page
end

module Batch_loader = struct
  type 'row in_clause_query =
    | In_clause :
        ('p, 'row, [ `Many | `One | `Zero ]) Caqti_request.t * 'p
        -> 'row in_clause_query

  let dedupe_ordered ids =
    let seen = Hashtbl.create (List.length ids + 4) in
    let acc = ref [] in
    List.iter
      (fun id ->
        if not (Hashtbl.mem seen id) then (
          Hashtbl.add seen id ();
          acc := id :: !acc))
      ids;
    List.rev !acc

  let chunk_list ~size lst =
    let size = max 1 size in
    let rec go acc cur count = function
      | [] ->
          let acc = if cur = [] then acc else List.rev cur :: acc in
          List.rev acc
      | hd :: tl ->
          if count >= size then go (List.rev cur :: acc) [ hd ] 1 tl
          else go acc (hd :: cur) (count + 1) tl
    in
    go [] [] 0 lst

  let load_many ?(chunk_size = 500) ~key ~key_id ~fetch parents =
    match parents with
    | [] -> []
    | _ ->
        let unique_ids =
          parents |> List.map (fun p -> key_id (key p)) |> dedupe_ordered
        in
        let tbl = Hashtbl.create (List.length unique_ids + 4) in
        List.iter
          (fun chunk ->
            let fetched = fetch chunk in
            List.iter (fun (id, child) -> Hashtbl.replace tbl id child) fetched)
          (chunk_list ~size:chunk_size unique_ids);
        List.map
          (fun p ->
            let id = key_id (key p) in
            (p, Hashtbl.find_opt tbl id))
          parents

  let load_has_many ?(chunk_size = 500) ~key ~key_id ~fetch parents =
    match parents with
    | [] -> []
    | _ ->
        let unique_ids =
          parents |> List.map (fun p -> key_id (key p)) |> dedupe_ordered
        in
        let tbl : (string, _ list ref) Hashtbl.t =
          Hashtbl.create (List.length unique_ids + 4)
        in
        List.iter
          (fun chunk ->
            let fetched = fetch chunk in
            List.iter
              (fun (id, child) ->
                match Hashtbl.find_opt tbl id with
                | Some r -> r := child :: !r
                | None -> Hashtbl.add tbl id (ref [ child ]))
              fetched)
          (chunk_list ~size:chunk_size unique_ids);
        List.map
          (fun p ->
            let id = key_id (key p) in
            let children =
              match Hashtbl.find_opt tbl id with
              | Some r -> List.rev !r
              | None -> []
            in
            (p, children))
          parents

  type packed_strings =
    | Packed_strings : 'p Caqti_type.t * 'p -> packed_strings

  let pack_string_array arr =
    let rec build lo hi =
      if lo = hi then Packed_strings (Caqti_type.string, arr.(lo))
      else
        let mid = lo + ((hi - lo) / 2) in
        let (Packed_strings (t1, v1)) = build lo mid in
        let (Packed_strings (t2, v2)) = build (mid + 1) hi in
        Packed_strings (Caqti_type.t2 t1 t2, (v1, v2))
    in
    build 0 (Array.length arr - 1)

  let in_clause_request ?pg_elem_cast ~select_prefix ~in_column ?order_suffix
      ~row_type ids () =
    validate_sql_identifier
      ~context:"Camavel_db.Query.Batch_loader.in_clause_request" in_column;
    Option.iter
      (validate_pg_cast
         ~context:
           "Camavel_db.Query.Batch_loader.in_clause_request(pg_elem_cast)")
      pg_elem_cast;
    let unique_ids = dedupe_ordered ids in
    match unique_ids with
    | [] -> None
    | _ ->
        let arr = Array.of_list unique_ids in
        let n = Array.length arr in
        let (Packed_strings (param_type, param_val)) = pack_string_array arr in
        let suffix =
          match order_suffix with
          | None -> ""
          | Some s when String.trim s = "" -> ""
          | Some s -> " " ^ String.trim s
        in
        let req =
          Caqti.Template.Request.create Caqti.Template.Request.Direct
            (param_type, row_type, Caqti.Template.Row_mult.zero_or_more)
            (fun dialect ->
              let module Q = Caqti.Template.Query in
              let is_pg =
                match dialect with
                | Caqti.Template.Dialect.Pgsql _ -> true
                | _ -> false
              in
              let placeholders =
                List.init n (fun i ->
                    match (is_pg, pg_elem_cast) with
                    | true, Some cast -> Q.cat (Q.param i) (Q.lit ("::" ^ cast))
                    | _ -> Q.param i)
              in
              Q.concat
                [
                  Q.lit (select_prefix ^ " WHERE " ^ in_column ^ " IN (");
                  Q.concat ~sep:", " placeholders;
                  Q.lit (")" ^ suffix);
                ])
        in
        Some (In_clause (req, param_val))
end
