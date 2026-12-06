let schema_version = 1

type error_item = {
  code : string;
  message : string;
  details : Yojson.Safe.t option;
}

type envelope = {
  schema_version : int;
  ok : bool;
  command : string;
  data : Yojson.Safe.t;
  errors : error_item list;
}

let ok_envelope ~command ~data =
  { schema_version; ok = true; command; data; errors = [] }

let error_envelope ~command ?(data = `Null) ~errors () =
  { schema_version; ok = false; command; data; errors }

let error_item_to_yojson item =
  let details = match item.details with Some d -> d | None -> `Null in
  `Assoc
    [
      ("code", `String item.code);
      ("message", `String item.message);
      ("details", details);
    ]

let to_yojson env =
  `Assoc
    [
      ("schemaVersion", `Int env.schema_version);
      ("ok", `Bool env.ok);
      ("command", `String env.command);
      ("data", env.data);
      ("errors", `List (List.map error_item_to_yojson env.errors));
    ]

let to_string_deterministic env = Yojson.Safe.to_string (to_yojson env)

let emit_stdout env =
  output_string stdout (to_string_deterministic env);
  output_char stdout '\n';
  flush stdout

let emit_stderr_lines lines =
  List.iter
    (fun line ->
      output_string stderr line;
      output_char stderr '\n')
    lines;
  flush stderr
