type t = {
  component : string;
  props : Yojson.Safe.t;
  url : string;
  version : string;
}

let make ~component ~props ~url ~version = { component; props; url; version }

let to_yojson t =
  `Assoc
    [
      ("component", `String t.component);
      ("props", t.props);
      ("url", `String t.url);
      ("version", `String t.version);
      ("bigIntegers", `Bool true);
      ("preserveBigIntegers", `Bool true);
    ]
