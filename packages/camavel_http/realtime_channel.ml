(* MIT License. Typed realtime channel identifiers and event envelopes. *)

type auth_decision = [ `Allow | `Deny of string ]

type authorizer =
  principal:Session.Principal.t ->
  channel:string ->
  request:Request.t ->
  auth_decision

type name = string

let is_start_char = function 'a' .. 'z' | '0' .. '9' -> true | _ -> false

let is_body_char = function
  | 'a' .. 'z' | '0' .. '9' | '.' | '_' | ':' | '/' | '-' -> true
  | _ -> false

let validate_name raw =
  let len = String.length raw in
  if len = 0 then Error "Channel name must not be empty"
  else if len > 128 then
    Error
      (Printf.sprintf "Channel name exceeds maximum length of 128 bytes (%d)"
         len)
  else if not (is_start_char raw.[0]) then
    Error
      (Printf.sprintf
         "Channel name %S must start with a lowercase ASCII letter or digit" raw)
  else
    let rec loop i =
      if i >= len then Ok raw
      else if is_body_char raw.[i] then loop (i + 1)
      else
        Error
          (Printf.sprintf
             "Channel name %S contains forbidden character at byte %d" raw i)
    in
    loop 1

let name_to_string n = n

type 'a t = {
  name : name;
  event_name : string;
  contract : 'a Camavel_shared.Contract.t;
}

let is_valid_event_name s =
  let len = String.length s in
  if len = 0 || len > 128 then false
  else
    let rec loop i =
      if i >= len then true
      else
        let c = Char.code s.[i] in
        if c < 0x20 || c = 0x7f then false else loop (i + 1)
    in
    loop 0

let make ~name ~event_name ~contract =
  match validate_name name with
  | Error _ as err -> err
  | Ok valid_name ->
      if not (is_valid_event_name event_name) then
        Error
          (Printf.sprintf
             "Event name %S must be 1..128 bytes without control characters"
             event_name)
      else Ok { name = valid_name; event_name; contract }

type event = {
  id : string;
  channel : string;
  event_name : string;
  data_json : Yojson.Safe.t;
  published_at_s : float;
}

let event_to_yojson (ev : event) : Yojson.Safe.t =
  `Assoc
    [
      ("id", `String ev.id);
      ("channel", `String ev.channel);
      ("eventName", `String ev.event_name);
      ("data", ev.data_json);
      ("publishedAt", `Float ev.published_at_s);
    ]

let event_of_yojson (json : Yojson.Safe.t) : (event, string) result =
  match json with
  | `Assoc fields -> (
      match
        ( List.assoc_opt "id" fields,
          List.assoc_opt "channel" fields,
          List.assoc_opt "eventName" fields,
          List.assoc_opt "data" fields,
          List.assoc_opt "publishedAt" fields )
      with
      | ( Some (`String id),
          Some (`String channel),
          Some (`String event_name),
          Some data_json,
          Some (`Float published_at_s) ) ->
          Ok { id; channel; event_name; data_json; published_at_s }
      | ( Some (`String id),
          Some (`String channel),
          Some (`String event_name),
          Some data_json,
          Some (`Int published_at_i) ) ->
          Ok
            {
              id;
              channel;
              event_name;
              data_json;
              published_at_s = float_of_int published_at_i;
            }
      | _ -> Error "Invalid realtime event JSON envelope")
  | _ -> Error "Expected JSON object for realtime event"
