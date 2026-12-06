type dialect_scope = [ `Both | `Postgres_only | `Sqlite_only ]

type entry =
  | Entry : {
      name : string;
      module_path : string;
      dialects : dialect_scope;
      request : ('a, 'b, 'm) Caqti_request.t;
    }
      -> entry

let entries_rev : entry list Atomic.t = Atomic.make []

let rec register ?(dialects = `Both) ~name ~module_path request =
  let cur = Atomic.get entries_rev in
  let filtered =
    List.filter (fun (Entry e) -> not (String.equal e.name name)) cur
  in
  let updated = Entry { name; module_path; dialects; request } :: filtered in
  if Atomic.compare_and_set entries_rev cur updated then request
  else register ~dialects ~name ~module_path request

let all () = List.rev (Atomic.get entries_rev)
let clear_for_test () = Atomic.set entries_rev []
let restore_for_test entries = Atomic.set entries_rev (List.rev entries)
