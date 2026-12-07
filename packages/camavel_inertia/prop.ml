(* MIT License. Typed Inertia v3 prop wrappers for Camavel_inertia. *)

type merge_strategy = Append | Prepend
type scroll_page = Int of int | Cursor of string

type scroll_meta = {
  page_name : string;
  previous_page : scroll_page option;
  next_page : scroll_page option;
  current_page : scroll_page option;
  reset : bool;
}

module Internal = struct
  type kind =
    | Always of Yojson.Safe.t
    | Optional of (unit -> Yojson.Safe.t)
    | Defer of { group : string; thunk : unit -> Yojson.Safe.t }
    | Merge of {
        strategy : merge_strategy;
        match_on : string list;
        defer_group : string option;
        thunk : unit -> Yojson.Safe.t;
      }
    | Deep_merge of {
        match_on : string list;
        defer_group : string option;
        thunk : unit -> Yojson.Safe.t;
      }
    | Scroll of {
        match_on : string list;
        defer_group : string option;
        meta : reset:bool -> scroll_meta;
        thunk : unit -> Yojson.Safe.t;
      }

  type prop = { kind : kind; uses_bigint : bool }

  let kind p = p.kind

  let scroll_page_to_yojson = function
    | None -> `Null
    | Some (Int n) -> `Int n
    | Some (Cursor s) -> `String s

  let scroll_meta_to_yojson (m : scroll_meta) : Yojson.Safe.t =
    `Assoc
      [
        ("pageName", `String m.page_name);
        ("previousPage", scroll_page_to_yojson m.previous_page);
        ("nextPage", scroll_page_to_yojson m.next_page);
        ("currentPage", scroll_page_to_yojson m.current_page);
        ("reset", `Bool m.reset);
      ]
end

type t = Internal.prop

let normalize_group g =
  let trimmed = String.trim g in
  if String.length trimmed = 0 then "default" else trimmed

let normalize_defer_group = function
  | None -> None
  | Some g -> Some (normalize_group g)

let always json = { Internal.kind = Always json; uses_bigint = false }

let always_contract contract value =
  let json = Camavel_http.Contract_yojson.encode contract value in
  {
    Internal.kind = Always json;
    uses_bigint = Camavel_shared.Contract.uses_bigint contract;
  }

let optional thunk = { Internal.kind = Optional thunk; uses_bigint = false }

let optional_contract contract thunk =
  {
    Internal.kind =
      Optional
        (fun () -> Camavel_http.Contract_yojson.encode contract (thunk ()));
    uses_bigint = Camavel_shared.Contract.uses_bigint contract;
  }

let defer ?(group = "default") thunk =
  {
    Internal.kind = Defer { group = normalize_group group; thunk };
    uses_bigint = false;
  }

let defer_contract ?(group = "default") contract thunk =
  {
    Internal.kind =
      Defer
        {
          group = normalize_group group;
          thunk =
            (fun () -> Camavel_http.Contract_yojson.encode contract (thunk ()));
        };
    uses_bigint = Camavel_shared.Contract.uses_bigint contract;
  }

let merge ?(strategy = Append) ?(match_on = []) ?defer_group thunk =
  {
    Internal.kind =
      Merge
        {
          strategy;
          match_on;
          defer_group = normalize_defer_group defer_group;
          thunk;
        };
    uses_bigint = false;
  }

let merge_contract ?(strategy = Append) ?(match_on = []) ?defer_group contract
    thunk =
  {
    Internal.kind =
      Merge
        {
          strategy;
          match_on;
          defer_group = normalize_defer_group defer_group;
          thunk =
            (fun () -> Camavel_http.Contract_yojson.encode contract (thunk ()));
        };
    uses_bigint = Camavel_shared.Contract.uses_bigint contract;
  }

let deep_merge ?(match_on = []) ?defer_group thunk =
  {
    Internal.kind =
      Deep_merge
        { match_on; defer_group = normalize_defer_group defer_group; thunk };
    uses_bigint = false;
  }

let deep_merge_contract ?(match_on = []) ?defer_group contract thunk =
  {
    Internal.kind =
      Deep_merge
        {
          match_on;
          defer_group = normalize_defer_group defer_group;
          thunk =
            (fun () -> Camavel_http.Contract_yojson.encode contract (thunk ()));
        };
    uses_bigint = Camavel_shared.Contract.uses_bigint contract;
  }

let scroll ?(match_on = []) ?defer_group ~meta thunk =
  {
    Internal.kind =
      Scroll
        {
          match_on;
          defer_group = normalize_defer_group defer_group;
          meta;
          thunk;
        };
    uses_bigint = false;
  }

let scroll_contract ?(match_on = []) ?defer_group ~meta contract thunk =
  {
    Internal.kind =
      Scroll
        {
          match_on;
          defer_group = normalize_defer_group defer_group;
          meta;
          thunk =
            (fun () -> Camavel_http.Contract_yojson.encode contract (thunk ()));
        };
    uses_bigint = Camavel_shared.Contract.uses_bigint contract;
  }

let uses_bigint (p : t) = p.Internal.uses_bigint
