(* MIT License. Injection-safe Server-Sent Events frame encoder. *)

type frame = {
  id : string option;
  event : string option;
  data : string;
  retry_ms : int option;
}

let has_forbidden_field_char s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else match s.[i] with '\r' | '\n' | '\x00' -> true | _ -> loop (i + 1)
  in
  loop 0

let split_lines s =
  let len = String.length s in
  let rec loop start i acc =
    if i >= len then
      let line = String.sub s start (len - start) in
      List.rev (line :: acc)
    else
      match s.[i] with
      | '\r' ->
          let line = String.sub s start (i - start) in
          let next_i =
            if i + 1 < len && s.[i + 1] = '\n' then i + 2 else i + 1
          in
          loop next_i next_i (line :: acc)
      | '\n' ->
          let line = String.sub s start (i - start) in
          loop (i + 1) (i + 1) (line :: acc)
      | _ -> loop start (i + 1) acc
  in
  loop 0 0 []

let encode_frame (f : frame) =
  let buf = Buffer.create (String.length f.data + 48) in
  (match f.id with
  | None -> ()
  | Some id ->
      if has_forbidden_field_char id then
        invalid_arg
          "Camavel_http.Realtime.Sse.encode_frame: id must not contain CR, LF, \
           or NUL";
      Buffer.add_string buf "id: ";
      Buffer.add_string buf id;
      Buffer.add_char buf '\n');
  (match f.event with
  | None -> ()
  | Some ev ->
      if has_forbidden_field_char ev then
        invalid_arg
          "Camavel_http.Realtime.Sse.encode_frame: event must not contain CR, \
           LF, or NUL";
      Buffer.add_string buf "event: ";
      Buffer.add_string buf ev;
      Buffer.add_char buf '\n');
  (match f.retry_ms with
  | None -> ()
  | Some ms ->
      if ms < 0 then
        invalid_arg
          "Camavel_http.Realtime.Sse.encode_frame: retry_ms must be >= 0";
      Buffer.add_string buf "retry: ";
      Buffer.add_string buf (string_of_int ms);
      Buffer.add_char buf '\n');
  List.iter
    (fun line ->
      Buffer.add_string buf "data: ";
      Buffer.add_string buf line;
      Buffer.add_char buf '\n')
    (split_lines f.data);
  Buffer.add_char buf '\n';
  Buffer.contents buf

let heartbeat_comment = ": keep-alive\n\n"
