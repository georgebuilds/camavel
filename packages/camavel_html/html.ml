(* MIT License. Core zero-PPX HTML5 DOM, escaping, route, and CSRF primitives. *)

type attr = Empty_attr | Bool_attr of string | Value_attr of string * string

type node =
  | Empty
  | Text of string
  | Raw of string
  | Void of string * attr list
  | Element of string * attr list * node list
  | Fragment of node list

let is_void_tag = function
  | "area" | "base" | "br" | "col" | "embed" | "hr" | "img" | "input" | "link"
  | "meta" | "source" | "track" | "wbr" ->
      true
  | _ -> false

let escape_html_buf (buf : Buffer.t) (s : string) : unit =
  let len = String.length s in
  let flush start stop =
    if stop > start then Buffer.add_substring buf s start (stop - start)
  in
  let rec loop start i =
    if i >= len then flush start len
    else
      match String.unsafe_get s i with
      | '&' ->
          flush start i;
          Buffer.add_string buf "&amp;";
          loop (i + 1) (i + 1)
      | '<' ->
          flush start i;
          Buffer.add_string buf "&lt;";
          loop (i + 1) (i + 1)
      | '>' ->
          flush start i;
          Buffer.add_string buf "&gt;";
          loop (i + 1) (i + 1)
      | '"' ->
          flush start i;
          Buffer.add_string buf "&quot;";
          loop (i + 1) (i + 1)
      | '\'' ->
          flush start i;
          Buffer.add_string buf "&#39;";
          loop (i + 1) (i + 1)
      | _ -> loop start (i + 1)
  in
  loop 0 0

let escape_html s =
  let buf = Buffer.create (String.length s + 16) in
  escape_html_buf buf s;
  Buffer.contents buf

let escape_attr_buf = escape_html_buf
let escape_attr = escape_html

let escape_json_for_script (s : string) : string =
  let len = String.length s in
  let buf = Buffer.create (len + 16) in
  let flush start stop =
    if stop > start then Buffer.add_substring buf s start (stop - start)
  in
  let rec loop start i =
    if i >= len then flush start len
    else
      let c = String.unsafe_get s i in
      if c = '<' && i + 1 < len && String.unsafe_get s (i + 1) = '/' then (
        flush start i;
        Buffer.add_string buf "<\\/";
        loop (i + 2) (i + 2))
      else if
        c = '<'
        && i + 3 < len
        && String.unsafe_get s (i + 1) = '!'
        && String.unsafe_get s (i + 2) = '-'
        && String.unsafe_get s (i + 3) = '-'
      then (
        flush start i;
        Buffer.add_string buf "\\u003c!--";
        loop (i + 4) (i + 4))
      else if
        c = '\xe2'
        && i + 2 < len
        && String.unsafe_get s (i + 1) = '\x80'
        && (String.unsafe_get s (i + 2) = '\xa8'
           || String.unsafe_get s (i + 2) = '\xa9')
      then (
        flush start i;
        let esc =
          if String.unsafe_get s (i + 2) = '\xa8' then "\\u2028" else "\\u2029"
        in
        Buffer.add_string buf esc;
        loop (i + 3) (i + 3))
      else loop start (i + 1)
  in
  loop 0 0;
  Buffer.contents buf

let is_safe_script_json (s : string) : bool =
  let len = String.length s in
  let rec loop i =
    if i >= len then true
    else
      let c = String.unsafe_get s i in
      if c = '<' && i + 1 < len && String.unsafe_get s (i + 1) = '/' then false
      else if
        c = '<'
        && i + 3 < len
        && String.unsafe_get s (i + 1) = '!'
        && String.unsafe_get s (i + 2) = '-'
        && String.unsafe_get s (i + 3) = '-'
      then false
      else if
        c = '\xe2'
        && i + 2 < len
        && String.unsafe_get s (i + 1) = '\x80'
        && (String.unsafe_get s (i + 2) = '\xa8'
           || String.unsafe_get s (i + 2) = '\xa9')
      then false
      else loop (i + 1)
  in
  loop 0

let validate_attr_name (name : string) : unit =
  let len = String.length name in
  if len = 0 then invalid_arg "Camavel_html.attr: empty attribute name";
  for i = 0 to len - 1 do
    match String.unsafe_get name i with
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | ':' -> ()
    | _ -> invalid_arg ("Camavel_html.attr: invalid attribute name: " ^ name)
  done

let write_attr (buf : Buffer.t) = function
  | Empty_attr -> ()
  | Bool_attr name ->
      Buffer.add_char buf ' ';
      Buffer.add_string buf name
  | Value_attr (name, value) ->
      Buffer.add_char buf ' ';
      Buffer.add_string buf name;
      Buffer.add_string buf "=\"";
      escape_attr_buf buf value;
      Buffer.add_char buf '"'

let rec write (buf : Buffer.t) = function
  | Empty -> ()
  | Text s -> escape_html_buf buf s
  | Raw s -> Buffer.add_string buf s
  | Fragment children -> List.iter (write buf) children
  | Void (tag, attrs) ->
      Buffer.add_char buf '<';
      Buffer.add_string buf tag;
      List.iter (write_attr buf) attrs;
      Buffer.add_char buf '>'
  | Element (tag, attrs, children) ->
      Buffer.add_char buf '<';
      Buffer.add_string buf tag;
      List.iter (write_attr buf) attrs;
      Buffer.add_char buf '>';
      List.iter (write buf) children;
      Buffer.add_string buf "</";
      Buffer.add_string buf tag;
      Buffer.add_char buf '>'

let to_string ?(buf_size = 4096) (node : node) : string =
  let buf = Buffer.create buf_size in
  write buf node;
  Buffer.contents buf

let document ?(buf_size = 4096) (node : node) : string =
  let buf = Buffer.create buf_size in
  Buffer.add_string buf "<!DOCTYPE html>";
  write buf node;
  Buffer.contents buf

let empty = Empty
let txt s = Text s
let text s = Text s
let int n = Text (Int.to_string n)
let int32 n = Text (Int32.to_string n)
let int64 n = Text (Int64.to_string n)
let fragment children = Fragment children
let when_ cond f = if cond then f () else Empty
let of_option f = function Some x -> f x | None -> Empty
let map_list f xs = Fragment (List.map f xs)
let raw_trusted s = Raw s

let attr name value =
  validate_attr_name name;
  Value_attr (name, value)

let bool_attr name enabled =
  validate_attr_name name;
  if enabled then Bool_attr name else Empty_attr

let opt_attr name = function
  | Some value -> attr name value
  | None -> Empty_attr

let attr_if cond a = if cond then a else Empty_attr
let no_attr = Empty_attr

let classes xs =
  match List.filter (fun s -> String.length s > 0) xs with
  | [] -> Empty_attr
  | non_empty -> Value_attr ("class", String.concat " " non_empty)

let class_if cond cls = if cond then Value_attr ("class", cls) else Empty_attr

let validate_tag_name tag =
  let len = String.length tag in
  if len = 0 then invalid_arg "Camavel_html: tag name cannot be empty";
  let first = tag.[0] in
  if not ((first >= 'a' && first <= 'z') || (first >= 'A' && first <= 'Z')) then
    invalid_arg ("Camavel_html: invalid tag name: " ^ tag);
  for i = 1 to len - 1 do
    match tag.[i] with
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' -> ()
    | _ -> invalid_arg ("Camavel_html: invalid tag name: " ^ tag)
  done

let el tag attrs children =
  validate_tag_name tag;
  if is_void_tag tag then
    invalid_arg ("Camavel_html.el: void element cannot take children: " ^ tag);
  Element (tag, attrs, children)

let void_el tag attrs =
  validate_tag_name tag;
  if not (is_void_tag tag) then
    invalid_arg
      ("Camavel_html.void_el: element is not an HTML5 void tag: " ^ tag);
  Void (tag, attrs)

let preescaped_json_script ?id ?(attrs = []) ~escaped_json () =
  if not (is_safe_script_json escaped_json) then
    invalid_arg
      "Camavel_html.preescaped_json_script: unsafe sequence inside script JSON";
  let id_attr = match id with Some v -> [ attr "id" v ] | None -> [] in
  Element
    ( "script",
      attr "type" "application/json" :: (id_attr @ attrs),
      [ Raw escaped_json ] )

let json_script ?id ?attrs ~raw_json () =
  preescaped_json_script ?id ?attrs
    ~escaped_json:(escape_json_for_script raw_json)
    ()

(* Standard typed attributes *)
let id v = Value_attr ("id", v)
let class_ v = Value_attr ("class", v)
let style v = Value_attr ("style", v)
let title_attr v = Value_attr ("title", v)
let role v = Value_attr ("role", v)
let lang v = Value_attr ("lang", v)
let charset v = Value_attr ("charset", v)
let content v = Value_attr ("content", v)
let name v = Value_attr ("name", v)
let value v = Value_attr ("value", v)
let type_ v = Value_attr ("type", v)
let for_ v = Value_attr ("for", v)
let placeholder v = Value_attr ("placeholder", v)
let rows n = Value_attr ("rows", Int.to_string n)
let cols n = Value_attr ("cols", Int.to_string n)
let maxlength n = Value_attr ("maxlength", Int.to_string n)
let minlength n = Value_attr ("minlength", Int.to_string n)

let method_ = function
  | `Get -> Value_attr ("method", "get")
  | `Post -> Value_attr ("method", "post")

let rel v = Value_attr ("rel", v)
let src v = Value_attr ("src", v)
let alt v = Value_attr ("alt", v)
let aria suffix v = attr ("aria-" ^ suffix) v
let data suffix v = attr ("data-" ^ suffix) v
let disabled b = bool_attr "disabled" b
let required b = bool_attr "required" b
let checked b = bool_attr "checked" b
let readonly b = bool_attr "readonly" b
let novalidate b = bool_attr "novalidate" b
let autofocus b = bool_attr "autofocus" b
let defer b = bool_attr "defer" b

(* Typed route links, forms, and CSRF *)
let href_route route params =
  Value_attr ("href", Camavel_shared.Route.url route params)

let action_route route params =
  Value_attr ("action", Camavel_shared.Route.url route params)

let absolute_href_route ~base_url route params =
  let trimmed =
    let n = String.length base_url in
    if n > 0 && base_url.[n - 1] = '/' then String.sub base_url 0 (n - 1)
    else base_url
  in
  Value_attr ("href", trimmed ^ Camavel_shared.Route.url route params)

let normalize_scheme_probe url =
  let buf = Buffer.create (String.length url) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if code > 0x20 then Buffer.add_char buf (Char.lowercase_ascii c))
    url;
  Buffer.contents buf

let unsafe_external_href url =
  let normalized = normalize_scheme_probe url in
  if
    String.starts_with ~prefix:"javascript:" normalized
    || String.starts_with ~prefix:"data:" normalized
    || String.starts_with ~prefix:"vbscript:" normalized
  then invalid_arg "Camavel_html.unsafe_external_href: forbidden URI scheme";
  Value_attr ("href", url)

let a_route ?(attrs = []) route params children =
  Element ("a", href_route route params :: attrs, children)

let csrf_input token =
  Void
    ( "input",
      [
        type_ "hidden";
        name Camavel_http.Csrf.form_field_name;
        value (Camavel_http.Csrf.token_to_string token);
      ] )

let form_route ?csrf ?(attrs = []) route params children =
  let route_meth = Camavel_shared.Route.meth route in
  let form_meth =
    match route_meth with Camavel_shared.Route.Method.GET -> `Get | _ -> `Post
  in
  let hidden_method =
    match route_meth with
    | PUT -> [ Void ("input", [ type_ "hidden"; name "_method"; value "PUT" ]) ]
    | PATCH ->
        [ Void ("input", [ type_ "hidden"; name "_method"; value "PATCH" ]) ]
    | DELETE ->
        [ Void ("input", [ type_ "hidden"; name "_method"; value "DELETE" ]) ]
    | _ -> []
  in
  let hidden_csrf =
    match (route_meth, csrf) with
    | GET, _ | _, None -> []
    | _, Some tok -> [ csrf_input tok ]
  in
  Element
    ( "form",
      method_ form_meth :: action_route route params :: attrs,
      hidden_csrf @ hidden_method @ children )

let encode_json_string (buf : Buffer.t) (s : string) : unit =
  Buffer.add_char buf '"';
  String.iter
    (function
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\b' -> Buffer.add_string buf "\\b"
      | '\012' -> Buffer.add_string buf "\\f"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 0x20 ->
          Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.add_char buf '"'

(* Standard HTML5 element constructors *)
let html a c = Element ("html", a, c)
let head a c = Element ("head", a, c)
let title a c = Element ("title", a, c)
let meta a = Void ("meta", a)
let link a = Void ("link", a)
let script a c = Element ("script", a, c)
let body a c = Element ("body", a, c)
let main a c = Element ("main", a, c)
let header a c = Element ("header", a, c)
let footer a c = Element ("footer", a, c)
let nav a c = Element ("nav", a, c)
let section a c = Element ("section", a, c)
let article a c = Element ("article", a, c)
let aside a c = Element ("aside", a, c)
let div a c = Element ("div", a, c)
let span a c = Element ("span", a, c)
let p a c = Element ("p", a, c)
let h1 a c = Element ("h1", a, c)
let h2 a c = Element ("h2", a, c)
let h3 a c = Element ("h3", a, c)
let h4 a c = Element ("h4", a, c)
let a attrs c = Element ("a", attrs, c)
let ul a c = Element ("ul", a, c)
let ol a c = Element ("ol", a, c)
let li a c = Element ("li", a, c)
let dl a c = Element ("dl", a, c)
let dt a c = Element ("dt", a, c)
let dd a c = Element ("dd", a, c)
let form a c = Element ("form", a, c)
let fieldset a c = Element ("fieldset", a, c)
let legend a c = Element ("legend", a, c)
let label a c = Element ("label", a, c)
let input a = Void ("input", a)
let textarea a c = Element ("textarea", a, c)
let select a c = Element ("select", a, c)
let option_ a c = Element ("option", a, c)
let button a c = Element ("button", a, c)
let table a c = Element ("table", a, c)
let thead a c = Element ("thead", a, c)
let tbody a c = Element ("tbody", a, c)
let tr a c = Element ("tr", a, c)
let th a c = Element ("th", a, c)
let td a c = Element ("td", a, c)
let strong a c = Element ("strong", a, c)
let em a c = Element ("em", a, c)
let code a c = Element ("code", a, c)
let pre a c = Element ("pre", a, c)
let small a c = Element ("small", a, c)
let br a = Void ("br", a)
let hr a = Void ("hr", a)
let img a = Void ("img", a)
