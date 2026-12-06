type node = Text of string | Raw of string

let escape_text s =
  let buf = Buffer.create (String.length s + 16) in
  String.iter
    (function
      | '&' -> Buffer.add_string buf "&amp;"
      | '<' -> Buffer.add_string buf "&lt;"
      | '>' -> Buffer.add_string buf "&gt;"
      | '"' -> Buffer.add_string buf "&quot;"
      | '\'' -> Buffer.add_string buf "&#39;"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let text s = Text s
let raw s = Raw s
let to_string = function Text s -> escape_text s | Raw s -> s
