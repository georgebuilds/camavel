(** Composable SQL execution helpers, reusable query scopes, pagination, and
    explicit N+1-free batch loaders. *)

(** {1 API} *)

val exec :
  ?name:string -> Tx.t -> ('a, unit, [< `Zero ]) Caqti_request.t -> 'a -> unit

val find :
  ?name:string -> Tx.t -> ('a, 'b, [< `One ]) Caqti_request.t -> 'a -> 'b

val find_opt :
  ?name:string ->
  Tx.t ->
  ('a, 'b, [< `Zero | `One ]) Caqti_request.t ->
  'a ->
  'b option

val find_or_fail :
  ?name:string ->
  resource:string ->
  id:string ->
  Tx.t ->
  ('a, 'b, [< `Zero | `One ]) Caqti_request.t ->
  'a ->
  ('b, [> `Not_found of Error.not_found ]) result

val find_or_fail_exn :
  ?name:string ->
  resource:string ->
  id:string ->
  Tx.t ->
  ('a, 'b, [< `Zero | `One ]) Caqti_request.t ->
  'a ->
  'b

val collect_list :
  ?name:string ->
  Tx.t ->
  ('a, 'b, [< `Zero | `One | `Many ]) Caqti_request.t ->
  'a ->
  'b list

val count_rows :
  ?name:string ->
  Tx.t ->
  ('a, 'b, [< `Zero | `One | `Many ]) Caqti_request.t ->
  'a ->
  int

val notify : Tx.t -> channel:string -> payload:string -> unit

module On_pool : sig
  val exec :
    ?name:string ->
    Pool.t ->
    ('a, unit, [< `Zero ]) Caqti_request.t ->
    'a ->
    unit

  val find :
    ?name:string -> Pool.t -> ('a, 'b, [< `One ]) Caqti_request.t -> 'a -> 'b

  val find_opt :
    ?name:string ->
    Pool.t ->
    ('a, 'b, [< `Zero | `One ]) Caqti_request.t ->
    'a ->
    'b option

  val find_or_fail :
    ?name:string ->
    resource:string ->
    id:string ->
    Pool.t ->
    ('a, 'b, [< `Zero | `One ]) Caqti_request.t ->
    'a ->
    ('b, [> `Not_found of Error.not_found ]) result

  val find_or_fail_exn :
    ?name:string ->
    resource:string ->
    id:string ->
    Pool.t ->
    ('a, 'b, [< `Zero | `One ]) Caqti_request.t ->
    'a ->
    'b

  val collect_list :
    ?name:string ->
    Pool.t ->
    ('a, 'b, [< `Zero | `One | `Many ]) Caqti_request.t ->
    'a ->
    'b list
end

module Scope : sig
  type direction = Asc | Desc
  type t

  val empty : t

  val where : string -> 'a Caqti_type.t -> 'a -> t
  (** [where "posts.team_slug = ?" Caqti_type.string slug] binds one typed
      parameter to a predicate fragment. *)

  val where_raw : string -> t
  (** Parameter-free static SQL predicate such as
      ["posts.published_at IS NOT NULL"]. *)

  val where_opt : ('a -> t) -> 'a option -> t
  val and_ : t -> t -> t
  val all : t list -> t

  val order_by : column:string -> direction -> t -> t
  (** Validates [column] against [^[A-Za-z_][A-Za-z0-9_.]*$]; raises
      [Invalid_argument] on invalid characters. *)

  type compiled =
    | Compiled : {
        where_sql : string;
        order_sql : string;
        param_type : 'p Caqti_type.t;
        param_value : 'p;
      }
        -> compiled

  val compile : t -> compiled
end

module Page : sig
  type 'a offset = {
    items : 'a list;
    page : int;
    per_page : int;
    total_count : int;
    total_pages : int;
    has_prev : bool;
    has_next : bool;
  }

  module Cursor : sig
    type t

    val encode : sort_value:string -> tie_breaker_id:string -> t
    val decode : string -> (string * string, string) result
    val to_string : t -> string
    val of_string : string -> (t, string) result
  end

  type 'a keyset = {
    items : 'a list;
    per_page : int;
    has_more : bool;
    next_cursor : Cursor.t option;
  }

  val paginate_offset :
    ?name:string ->
    Pool.t ->
    select_columns:string ->
    from_table:string ->
    row_type:'row Caqti_type.t ->
    decode:('row -> 'a option) ->
    scope:Scope.t ->
    page:int ->
    per_page:int ->
    'a offset

  val paginate_keyset :
    ?name:string ->
    ?id_pg_cast:string ->
    ?sort_pg_cast:string ->
    ?cursor_of_raw:('row -> string * string) ->
    Pool.t ->
    select_columns:string ->
    from_table:string ->
    sort_column:string ->
    id_column:string ->
    direction:Scope.direction ->
    row_type:'row Caqti_type.t ->
    decode:('row -> 'a option) ->
    cursor_of_item:('a -> string * string) ->
    scope:Scope.t ->
    after:Cursor.t option ->
    per_page:int ->
    'a keyset

  module On_tx : sig
    val paginate_offset :
      ?name:string ->
      Tx.t ->
      select_columns:string ->
      from_table:string ->
      row_type:'row Caqti_type.t ->
      decode:('row -> 'a option) ->
      scope:Scope.t ->
      page:int ->
      per_page:int ->
      'a offset

    val paginate_keyset :
      ?name:string ->
      ?id_pg_cast:string ->
      ?sort_pg_cast:string ->
      ?cursor_of_raw:('row -> string * string) ->
      Tx.t ->
      select_columns:string ->
      from_table:string ->
      sort_column:string ->
      id_column:string ->
      direction:Scope.direction ->
      row_type:'row Caqti_type.t ->
      decode:('row -> 'a option) ->
      cursor_of_item:('a -> string * string) ->
      scope:Scope.t ->
      after:Cursor.t option ->
      per_page:int ->
      'a keyset
  end
end

module Batch_loader : sig
  type 'row in_clause_query =
    | In_clause :
        ('p, 'row, [ `Many | `One | `Zero ]) Caqti_request.t * 'p
        -> 'row in_clause_query

  val load_many :
    ?chunk_size:int ->
    key:('parent -> 'k) ->
    key_id:('k -> string) ->
    fetch:(string list -> (string * 'child) list) ->
    'parent list ->
    ('parent * 'child option) list

  val load_has_many :
    ?chunk_size:int ->
    key:('parent -> 'k) ->
    key_id:('k -> string) ->
    fetch:(string list -> (string * 'child) list) ->
    'parent list ->
    ('parent * 'child list) list

  val in_clause_request :
    ?pg_elem_cast:string ->
    select_prefix:string ->
    in_column:string ->
    ?order_suffix:string ->
    row_type:'row Caqti_type.t ->
    string list ->
    unit ->
    'row in_clause_query option
  (** Builds a parameterized [WHERE col IN (?, ?, ...)] oneshot Caqti request
      for a non-empty deduplicated ID chunk (applying [?::<pg_elem_cast>] on
      PostgreSQL when provided). Returns [None] when the list is empty. *)
end
