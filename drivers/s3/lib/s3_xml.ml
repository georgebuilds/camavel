(* MIT License. Bounded S3 XML error envelope decoder without external XML dependencies. *)

type error_envelope = {
  code : string;
  message : string;
  resource : string option;
  request_id : string option;
}

let find_substring ~from ~needle haystack =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 then Some from
  else if from < 0 || from + nlen > hlen then None
  else
    let rec loop i =
      if i + nlen > hlen then None
      else
        let rec match_at j =
          if j >= nlen then true
          else if haystack.[i + j] = needle.[j] then match_at (j + 1)
          else false
        in
        if match_at 0 then Some i else loop (i + 1)
    in
    loop from

let unescape_xml s =
  let len = String.length s in
  let buf = Buffer.create len in
  let starts_with_at i sub =
    let slen = String.length sub in
    if i + slen > len then false
    else
      let rec loop j =
        if j >= slen then true
        else if s.[i + j] = sub.[j] then loop (j + 1)
        else false
      in
      loop 0
  in
  let rec loop i =
    if i >= len then ()
    else if s.[i] = '&' then
      if starts_with_at i "&lt;" then (
        Buffer.add_char buf '<';
        loop (i + 4))
      else if starts_with_at i "&gt;" then (
        Buffer.add_char buf '>';
        loop (i + 4))
      else if starts_with_at i "&amp;" then (
        Buffer.add_char buf '&';
        loop (i + 5))
      else if starts_with_at i "&quot;" then (
        Buffer.add_char buf '"';
        loop (i + 6))
      else if starts_with_at i "&apos;" then (
        Buffer.add_char buf '\'';
        loop (i + 6))
      else (
        Buffer.add_char buf '&';
        loop (i + 1))
    else (
      Buffer.add_char buf s.[i];
      loop (i + 1))
  in
  loop 0;
  Buffer.contents buf

let extract_tag body tag =
  let open_tag = "<" ^ tag ^ ">" in
  let close_tag = "</" ^ tag ^ ">" in
  match find_substring ~from:0 ~needle:open_tag body with
  | None -> None
  | Some start -> (
      let content_start = start + String.length open_tag in
      match find_substring ~from:content_start ~needle:close_tag body with
      | None -> None
      | Some stop ->
          let raw = String.sub body content_start (stop - content_start) in
          Some (unescape_xml (String.trim raw)))

let parse_error_xml ~max_bytes raw =
  let limit = max 0 max_bytes in
  let bounded =
    if String.length raw > limit then String.sub raw 0 limit else raw
  in
  match find_substring ~from:0 ~needle:"<Error" bounded with
  | None -> None
  | Some _ -> (
      match extract_tag bounded "Code" with
      | None | Some "" -> None
      | Some code ->
          let message =
            Option.value (extract_tag bounded "Message") ~default:""
          in
          let resource =
            match extract_tag bounded "Resource" with
            | Some "" | None -> None
            | Some r -> Some r
          in
          let request_id =
            match extract_tag bounded "RequestId" with
            | Some "" | None -> None
            | Some r -> Some r
          in
          Some { code; message; resource; request_id })
