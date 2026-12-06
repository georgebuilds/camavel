(* MIT License. In-process stateful HTTP, Inertia v3, and HTMX 2 test client. *)

module Http = Camavel_http
module Route = Camavel_shared.Route

type t = {
  sw : Eio.Switch.t;
  base_origin : string;
  base_host : string;
  handler : Http.Request.t -> Http.Response.t;
  cookies : (string, string) Hashtbl.t;
}

type inertia_page = {
  component : string;
  props : Yojson.Safe.t;
  shared_props : string list;
  url : string;
  version : string;
  flash : Yojson.Safe.t option;
  big_integers : bool;
  preserve_big_integers : bool;
}

type test_response = {
  status : int;
  headers : (string * string) list;
  body : string;
}

let host_of_origin origin =
  let u = Uri.of_string origin in
  match (Uri.host u, Uri.port u) with
  | Some h, Some p -> Printf.sprintf "%s:%d" h p
  | Some h, None -> h
  | None, _ -> "127.0.0.1:8000"

let make ~sw ?(base_origin = "http://127.0.0.1:8000") handler =
  {
    sw;
    base_origin;
    base_host = host_of_origin base_origin;
    handler;
    cookies = Hashtbl.create 8;
  }

let set_cookie t ~name ~value = Hashtbl.replace t.cookies name value
let cookie t name = Hashtbl.find_opt t.cookies name

let xsrf_token t =
  match cookie t Http.Csrf.xsrf_cookie_name with
  | Some raw -> Some (Uri.pct_decode raw)
  | None -> None

let clear_cookies t = Hashtbl.clear t.cookies

let header_mem headers name =
  let target = String.lowercase_ascii name in
  List.exists
    (fun (k, _) -> String.equal (String.lowercase_ascii k) target)
    headers

let header_opt headers name =
  let target = String.lowercase_ascii name in
  List.find_map
    (fun (k, v) ->
      if String.equal (String.lowercase_ascii k) target then Some v else None)
    headers

let contains_substring ~haystack ~needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec scan i =
    if i + nlen > hlen then false
    else if String.sub haystack i nlen = needle then true
    else scan (i + 1)
  in
  nlen = 0 || scan 0

let absorb_set_cookies t resp_headers =
  List.iter
    (fun (k, v) ->
      if String.equal (String.lowercase_ascii k) "set-cookie" then
        let parts = String.split_on_char ';' v |> List.map String.trim in
        match parts with
        | [] -> ()
        | pair :: attrs -> (
            match String.index_opt pair '=' with
            | None -> ()
            | Some eq ->
                let name = String.trim (String.sub pair 0 eq) in
                let value =
                  String.trim
                    (String.sub pair (eq + 1) (String.length pair - eq - 1))
                in
                let expired =
                  List.exists
                    (fun a ->
                      let low = String.lowercase_ascii a in
                      String.equal low "max-age=0"
                      || String.starts_with ~prefix:"max-age=-" low)
                    attrs
                in
                if expired || value = "" then Hashtbl.remove t.cookies name
                else Hashtbl.replace t.cookies name value))
    resp_headers

let cookie_header_value t =
  let pairs =
    Hashtbl.fold (fun k v acc -> (k, v) :: acc) t.cookies []
    |> List.sort (fun (a, _) (b, _) -> String.compare a b)
  in
  match pairs with
  | [] -> None
  | xs ->
      Some
        (String.concat "; "
           (List.map (fun (k, v) -> Printf.sprintf "%s=%s" k v) xs))

let request t ?(headers = []) ?(body = "") ?with_csrf meth target =
  let use_csrf =
    match with_csrf with
    | Some b -> b
    | None -> Route.Method.is_state_changing meth
  in
  let extra = ref [] in
  if not (header_mem headers "Host") then
    extra := ("Host", t.base_host) :: !extra;
  (match cookie_header_value t with
  | Some ck when not (header_mem headers "Cookie") ->
      extra := ("Cookie", ck) :: !extra
  | _ -> ());
  if use_csrf then (
    if not (header_mem headers "Origin") then
      extra := ("Origin", t.base_origin) :: !extra;
    if
      (not (header_mem headers Http.Csrf.xsrf_header_name))
      && not (header_mem headers Http.Csrf.header_name)
    then
      match xsrf_token t with
      | Some decoded_xsrf ->
          extra := (Http.Csrf.xsrf_header_name, decoded_xsrf) :: !extra
      | None -> ());
  let final_headers = List.rev !extra @ headers in
  let req =
    Http.Request.make_test ~sw:t.sw ~headers:final_headers ~body meth target
  in
  let resp = t.handler req in
  let resp_headers = Http.Headers.to_list (Http.Response.headers resp) in
  absorb_set_cookies t resp_headers;
  {
    status = Http.Response.status resp;
    headers = resp_headers;
    body = Http.Response.body_string resp;
  }

let get t ?headers target =
  request t ?headers ~with_csrf:false Route.Method.GET target

let post_json t ?(headers = []) ?with_csrf target json =
  let hdrs =
    if header_mem headers "Content-Type" then headers
    else ("Content-Type", "application/json") :: headers
  in
  request t ~headers:hdrs
    ~body:(Yojson.Safe.to_string json)
    ?with_csrf Route.Method.POST target

let patch_json t ?(headers = []) ?with_csrf target json =
  let hdrs =
    if header_mem headers "Content-Type" then headers
    else ("Content-Type", "application/json") :: headers
  in
  request t ~headers:hdrs
    ~body:(Yojson.Safe.to_string json)
    ?with_csrf Route.Method.PATCH target

let encode_form fields =
  Uri.encoded_of_query (List.map (fun (k, v) -> (k, [ v ])) fields)

let post_form t ?(headers = []) ?with_csrf target fields =
  let hdrs =
    if header_mem headers "Content-Type" then headers
    else ("Content-Type", "application/x-www-form-urlencoded") :: headers
  in
  request t ~headers:hdrs ~body:(encode_form fields) ?with_csrf
    Route.Method.POST target

let patch_form t ?(headers = []) ?with_csrf target fields =
  let hdrs =
    if header_mem headers "Content-Type" then headers
    else ("Content-Type", "application/x-www-form-urlencoded") :: headers
  in
  request t ~headers:hdrs ~body:(encode_form fields) ?with_csrf
    Route.Method.PATCH target

let add_opt_header k v_opt acc =
  match v_opt with Some v -> (k, v) :: acc | None -> acc

let add_csv_header k xs_opt acc =
  match xs_opt with
  | Some (_ :: _ as xs) -> (k, String.concat "," xs) :: acc
  | _ -> acc

let get_inertia t ?version ?partial_component ?partial_data ?partial_except
    ?reset target =
  let headers =
    [ ("X-Inertia", "true"); ("Accept", "text/html, application/xhtml+xml") ]
    |> add_opt_header "X-Inertia-Version" version
    |> add_opt_header "X-Inertia-Partial-Component" partial_component
    |> add_csv_header "X-Inertia-Partial-Data" partial_data
    |> add_csv_header "X-Inertia-Partial-Except" partial_except
    |> add_csv_header "X-Inertia-Reset" reset
  in
  request t ~headers ~with_csrf:false Route.Method.GET target

let send_inertia_json t meth ?version ?error_bag ?with_csrf target json =
  let headers =
    [
      ("X-Inertia", "true");
      ("Content-Type", "application/json");
      ("Accept", "text/html, application/xhtml+xml, application/json");
    ]
    |> add_opt_header "X-Inertia-Version" version
    |> add_opt_header "X-Inertia-Error-Bag" error_bag
  in
  request t ~headers ~body:(Yojson.Safe.to_string json) ?with_csrf meth target

let patch_inertia t ?version ?error_bag ?with_csrf target json =
  send_inertia_json t Route.Method.PATCH ?version ?error_bag ?with_csrf target
    json

let post_inertia t ?version ?error_bag ?with_csrf target json =
  send_inertia_json t Route.Method.POST ?version ?error_bag ?with_csrf target
    json

let htmx_headers t ?target ?(include_csrf = false) () =
  let base = [ ("HX-Request", "true") ] |> add_opt_header "HX-Target" target in
  if include_csrf then
    match xsrf_token t with
    | Some tok -> (Http.Csrf.header_name, tok) :: base
    | None -> base
  else base

let get_htmx t ?target path =
  let headers = htmx_headers t ?target ~include_csrf:false () in
  request t ~headers ~with_csrf:false Route.Method.GET path

let post_htmx_form t ?target ?(with_csrf = true) path fields =
  let headers =
    ("Content-Type", "application/x-www-form-urlencoded")
    :: htmx_headers t ?target ~include_csrf:with_csrf ()
  in
  request t ~headers ~body:(encode_form fields) ~with_csrf Route.Method.POST
    path

let patch_htmx_form t ?target ?(with_csrf = true) path fields =
  let headers =
    ("Content-Type", "application/x-www-form-urlencoded")
    :: htmx_headers t ?target ~include_csrf:with_csrf ()
  in
  request t ~headers ~body:(encode_form fields) ~with_csrf Route.Method.PATCH
    path

type multipart_part =
  | Field_part of { name : string; value : string }
  | File_part of {
      name : string;
      filename : string;
      content_type : string option;
      content : string;
    }

let escape_quoted_param s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (function
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\r' | '\n' -> ()
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let sanitize_header_value s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (function '\r' | '\n' | '\x00' -> () | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let encode_multipart ?(boundary = "----CamavelTestBoundary7MA4YWxkTrZu0gW")
    parts =
  let buf = Buffer.create 1024 in
  List.iter
    (fun part ->
      Buffer.add_string buf "--";
      Buffer.add_string buf boundary;
      Buffer.add_string buf "\r\n";
      match part with
      | Field_part { name; value } ->
          Buffer.add_string buf
            (Printf.sprintf
               "Content-Disposition: form-data; name=\"%s\"\r\n\r\n"
               (escape_quoted_param name));
          Buffer.add_string buf value;
          Buffer.add_string buf "\r\n"
      | File_part { name; filename; content_type; content } ->
          Buffer.add_string buf
            (Printf.sprintf
               "Content-Disposition: form-data; name=\"%s\"; filename=\"%s\"\r\n"
               (escape_quoted_param name)
               (escape_quoted_param filename));
          (match content_type with
          | Some ct ->
              Buffer.add_string buf
                (Printf.sprintf "Content-Type: %s\r\n"
                   (sanitize_header_value ct))
          | None -> ());
          Buffer.add_string buf "\r\n";
          Buffer.add_string buf content;
          Buffer.add_string buf "\r\n")
    parts;
  Buffer.add_string buf "--";
  Buffer.add_string buf boundary;
  Buffer.add_string buf "--\r\n";
  ( Printf.sprintf "multipart/form-data; boundary=%s" boundary,
    Buffer.contents buf )

let post_multipart t ?(headers = []) ?boundary ?with_csrf target parts =
  let ct, body = encode_multipart ?boundary parts in
  let hdrs =
    if header_mem headers "Content-Type" then headers
    else ("Content-Type", ct) :: headers
  in
  request t ~headers:hdrs ~body ?with_csrf Route.Method.POST target

let post_inertia_multipart t ?version ?error_bag ?boundary ?with_csrf target
    parts =
  let ct, body = encode_multipart ?boundary parts in
  let headers =
    [
      ("X-Inertia", "true");
      ("Content-Type", ct);
      ("Accept", "text/html, application/xhtml+xml, application/json");
    ]
    |> add_opt_header "X-Inertia-Version" version
    |> add_opt_header "X-Inertia-Error-Bag" error_bag
  in
  request t ~headers ~body ?with_csrf Route.Method.POST target

let post_htmx_multipart t ?target ?boundary ?(with_csrf = true) path parts =
  let ct, body = encode_multipart ?boundary parts in
  let headers =
    ("Content-Type", ct) :: htmx_headers t ?target ~include_csrf:with_csrf ()
  in
  request t ~headers ~body ~with_csrf Route.Method.POST path

let delete t ?(headers = []) ?with_csrf target =
  request t ~headers ~body:"" ?with_csrf Route.Method.DELETE target

let delete_inertia t ?version ?with_csrf target =
  let headers =
    [
      ("X-Inertia", "true");
      ("Accept", "text/html, application/xhtml+xml, application/json");
    ]
    |> add_opt_header "X-Inertia-Version" version
  in
  request t ~headers ~body:"" ?with_csrf Route.Method.DELETE target

let delete_htmx t ?target ?(with_csrf = true) path =
  let headers = htmx_headers t ?target ~include_csrf:with_csrf () in
  request t ~headers ~body:"" ~with_csrf Route.Method.DELETE path

let get_route t ?headers route params = get t ?headers (Route.url route params)

let post_route_json t ?headers ?with_csrf route params json =
  post_json t ?headers ?with_csrf (Route.url route params) json

let patch_route_json t ?headers ?with_csrf route params json =
  patch_json t ?headers ?with_csrf (Route.url route params) json

let post_route_form t ?headers ?with_csrf route params fields =
  post_form t ?headers ?with_csrf (Route.url route params) fields

let patch_route_form t ?headers ?with_csrf route params fields =
  patch_form t ?headers ?with_csrf (Route.url route params) fields

let delete_route t ?headers ?with_csrf route params =
  delete t ?headers ?with_csrf (Route.url route params)

let get_route_inertia t ?version ?partial_component ?partial_data
    ?partial_except ?reset route params =
  get_inertia t ?version ?partial_component ?partial_data ?partial_except ?reset
    (Route.url route params)

let post_route_inertia t ?version ?error_bag ?with_csrf route params json =
  post_inertia t ?version ?error_bag ?with_csrf (Route.url route params) json

let patch_route_inertia t ?version ?error_bag ?with_csrf route params json =
  patch_inertia t ?version ?error_bag ?with_csrf (Route.url route params) json

let delete_route_inertia t ?version ?with_csrf route params =
  delete_inertia t ?version ?with_csrf (Route.url route params)

let is_redirect_status = function
  | 301 | 302 | 303 | 307 | 308 -> true
  | _ -> false

let follow_redirect t ?(as_inertia = false) ?version ?(max_hops = 5) resp =
  let rec loop hops cur =
    if hops <= 0 || not (is_redirect_status cur.status) then cur
    else
      match header_opt cur.headers "Location" with
      | None -> cur
      | Some loc ->
          let next =
            if as_inertia then get_inertia t ?version loc else get t loc
          in
          loop (hops - 1) next
  in
  loop max_hops resp

let extract_embedded_page_json html =
  let prefix = "<script type=\"application/json\" data-page=\"" in
  let plen = String.length prefix in
  let hlen = String.length html in
  let rec find_tag i =
    if i + plen > hlen then None
    else if String.sub html i plen = prefix then
      match String.index_from_opt html (i + plen) '>' with
      | None -> None
      | Some gt ->
          let start = gt + 1 in
          let closing = "</script>" in
          let clen = String.length closing in
          let rec find_end j =
            if j + clen > hlen then None
            else if String.sub html j clen = closing then
              Some (String.sub html start (j - start))
            else find_end (j + 1)
          in
          find_end start
    else find_tag (i + 1)
  in
  find_tag 0

let parse_inertia_page resp =
  let is_json =
    (match header_opt resp.headers "X-Inertia" with
      | Some v -> String.equal (String.lowercase_ascii (String.trim v)) "true"
      | None -> false)
    ||
    match header_opt resp.headers "Content-Type" with
    | Some ct ->
        contains_substring
          ~haystack:(String.lowercase_ascii ct)
          ~needle:"application/json"
    | None -> false
  in
  let raw_json_res =
    if is_json then Ok resp.body
    else
      match extract_embedded_page_json resp.body with
      | Some raw -> Ok raw
      | None ->
          Error
            "Response does not contain an Inertia JSON body or embedded \
             <script type=\"application/json\" data-page=\"...\"> payload"
  in
  match raw_json_res with
  | Error _ as e -> e
  | Ok raw -> (
      match Yojson.Safe.from_string raw with
      | exception Yojson.Json_error msg ->
          Error ("Invalid Inertia page JSON: " ^ msg)
      | `Assoc fields -> (
          let str_field k =
            match List.assoc_opt k fields with
            | Some (`String s) -> Ok s
            | _ -> Error ("Missing string field in Inertia page: " ^ k)
          in
          let bool_field k =
            match List.assoc_opt k fields with
            | Some (`Bool b) -> b
            | _ -> false
          in
          let shared_props =
            match List.assoc_opt "sharedProps" fields with
            | Some (`List items) ->
                List.filter_map
                  (function `String s -> Some s | _ -> None)
                  items
            | _ -> []
          in
          let flash = List.assoc_opt "flash" fields in
          let props =
            Option.value ~default:(`Assoc []) (List.assoc_opt "props" fields)
          in
          match
            (str_field "component", str_field "url", str_field "version")
          with
          | Ok component, Ok url, Ok version ->
              Ok
                {
                  component;
                  props;
                  shared_props;
                  url;
                  version;
                  flash;
                  big_integers = bool_field "bigIntegers";
                  preserve_big_integers = bool_field "preserveBigIntegers";
                }
          | Error e, _, _ | _, Error e, _ | _, _, Error e -> Error e)
      | _ -> Error "Inertia page payload must be a JSON object")

let assert_status expected resp =
  Alcotest.(check int)
    (Printf.sprintf "HTTP status %d (body: %s)" expected
       (String.sub resp.body 0 (min 160 (String.length resp.body))))
    expected resp.status

let assert_header name expected resp =
  Alcotest.(check (option string))
    ("header " ^ name) (Some expected)
    (header_opt resp.headers name)

let assert_inertia_component expected resp =
  match parse_inertia_page resp with
  | Error msg -> Alcotest.fail msg
  | Ok page ->
      Alcotest.(check string) "Inertia component" expected page.component;
      page

let assert_inertia_error ?bag ~field ~substring resp =
  match parse_inertia_page resp with
  | Error msg -> Alcotest.fail msg
  | Ok page -> (
      let errs_obj =
        match page.props with
        | `Assoc kvs -> List.assoc_opt "errors" kvs
        | _ -> None
      in
      let bag_obj =
        match (errs_obj, bag) with
        | Some (`Assoc kvs), Some bag_name -> List.assoc_opt bag_name kvs
        | Some (`Assoc _ as obj), None -> Some obj
        | _ -> None
      in
      match bag_obj with
      | Some (`Assoc kvs) -> (
          match List.assoc_opt field kvs with
          | Some (`String msg) ->
              if not (contains_substring ~haystack:msg ~needle:substring) then
                Alcotest.fail
                  (Printf.sprintf
                     "Expected error for field %S to contain %S, got %S" field
                     substring msg)
          | _ ->
              Alcotest.fail
                (Printf.sprintf
                   "Missing Inertia error for field %S (errors: %s)" field
                   (Yojson.Safe.to_string (`Assoc kvs))))
      | _ ->
          Alcotest.fail
            (Printf.sprintf "Missing Inertia errors bag %s in page props: %s"
               (Option.value ~default:"default" bag)
               (Yojson.Safe.to_string page.props)))

let assert_inertia_flash ~key ~expected resp =
  match parse_inertia_page resp with
  | Error msg -> Alcotest.fail msg
  | Ok page -> (
      match page.flash with
      | Some (`Assoc kvs) -> (
          match List.assoc_opt key kvs with
          | Some (`String actual) ->
              Alcotest.(check string) ("flash." ^ key) expected actual
          | other ->
              Alcotest.fail
                (Printf.sprintf "Expected string flash.%s = %S, got %s" key
                   expected
                   (match other with
                   | None -> "missing"
                   | Some j -> Yojson.Safe.to_string j)))
      | _ ->
          Alcotest.fail
            (Printf.sprintf "Expected top-level flash.%s = %S, but flash absent"
               key expected))

let assert_html_contains needle resp =
  if not (contains_substring ~haystack:resp.body ~needle) then
    Alcotest.fail
      (Printf.sprintf "Expected HTML response to contain %S, got:\n%s" needle
         resp.body)

let assert_html_not_contains needle resp =
  if contains_substring ~haystack:resp.body ~needle then
    Alcotest.fail
      (Printf.sprintf "Expected HTML response NOT to contain %S, got:\n%s"
         needle resp.body)
