(* MIT License. Stripe-style timestamped HMAC-SHA256 webhook signatures. *)

let default_tolerance_s = 300
let default_header_name = "Stripe-Signature"

type timestamp_error = { timestamp : int64; now : int64; tolerance_s : int }

type error =
  [ `Missing_header
  | `Malformed_header
  | `Stale_timestamp of timestamp_error
  | `Future_timestamp of timestamp_error
  | `Invalid_signature ]

let error_to_string = function
  | `Missing_header -> "Webhook signature header is missing."
  | `Malformed_header -> "Webhook signature header is malformed."
  | `Stale_timestamp { timestamp; now; tolerance_s } ->
      Printf.sprintf "Webhook timestamp %Ld is more than %d seconds before %Ld."
        timestamp tolerance_s now
  | `Future_timestamp { timestamp; now; tolerance_s } ->
      Printf.sprintf "Webhook timestamp %Ld is more than %d seconds after %Ld."
        timestamp tolerance_s now
  | `Invalid_signature -> "Webhook signature does not match."

let pp_error fmt err = Format.pp_print_string fmt (error_to_string err)
let current_time_s () = Int64.of_float (Ptime.to_float_s (Ptime_clock.now ()))

let is_hex_char = function
  | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true
  | _ -> false

let decode_signature raw =
  if String.length raw <> 64 then None
  else if not (String.for_all is_hex_char raw) then None
  else
    match Digestif.SHA256.consistent_of_hex_opt raw with
    | None -> None
    | Some digest -> Some (Digestif.SHA256.to_raw_string digest)

let mac_input ~timestamp body = timestamp ^ "." ^ body

let hmac_digest ~secret ~timestamp_raw ~body =
  Digestif.SHA256.hmac_string
    ~key:(Secret.expose_for_crypto secret)
    (mac_input ~timestamp:timestamp_raw body)

let signature_hex ~secret ~timestamp ~body =
  hmac_digest ~secret ~timestamp_raw:(Int64.to_string timestamp) ~body
  |> Digestif.SHA256.to_hex

let sign ~secret ~timestamp ~body =
  Printf.sprintf "t=%Ld,v1=%s" timestamp
    (signature_hex ~secret ~timestamp ~body)

type parsed_header = {
  timestamp_raw : string;
  timestamp : int64;
  signatures : string list;
}

let parse_header raw : (parsed_header, error) result =
  let malformed = Error `Malformed_header in
  if String.trim raw = "" then malformed
  else
    let items = String.split_on_char ',' raw in
    let rec loop timestamp signatures = function
      | [] -> (
          match (timestamp, signatures) with
          | Some (timestamp_raw, timestamp), _ :: _ ->
              Ok { timestamp_raw; timestamp; signatures }
          | _ -> malformed)
      | item :: rest -> (
          let item = String.trim item in
          if String.equal item "" then malformed
          else
            match String.index_opt item '=' with
            | None -> malformed
            | Some eq ->
                let key = String.trim (String.sub item 0 eq) in
                let value =
                  String.trim
                    (String.sub item (eq + 1) (String.length item - eq - 1))
                in
                if String.equal key "" then malformed
                else if String.equal key "t" then
                  match timestamp with
                  | Some _ -> malformed
                  | None -> (
                      match Int64.of_string_opt value with
                      | Some timestamp
                        when String.equal (Int64.to_string timestamp) value ->
                          loop (Some (value, timestamp)) signatures rest
                      | _ -> malformed)
                else if String.equal key "v1" then
                  match decode_signature value with
                  | Some signature ->
                      loop timestamp (signature :: signatures) rest
                  | None -> malformed
                else loop timestamp signatures rest)
    in
    loop None [] items

let check_timestamp ~now ~tolerance_s timestamp : (unit, error) result =
  let tolerance = Int64.of_int tolerance_s in
  let lower = Int64.sub now tolerance in
  let upper = Int64.add now tolerance in
  if Int64.compare timestamp lower < 0 then
    Error (`Stale_timestamp { timestamp; now; tolerance_s })
  else if Int64.compare timestamp upper > 0 then
    Error (`Future_timestamp { timestamp; now; tolerance_s })
  else Ok ()

let validate_tolerance tolerance_s =
  if tolerance_s < 0 then
    invalid_arg "Camavel_http.Webhook_sig: tolerance_s must be non-negative"

let verify ~secret ?now ?(tolerance_s = default_tolerance_s) ~header body =
  validate_tolerance tolerance_s;
  match header with
  | None -> Error `Missing_header
  | Some header -> (
      match parse_header header with
      | Error _ as error -> error
      | Ok parsed -> (
          let now =
            match now with Some now -> now | None -> current_time_s ()
          in
          match check_timestamp ~now ~tolerance_s parsed.timestamp with
          | Error _ as error -> error
          | Ok () ->
              let expected =
                hmac_digest ~secret ~timestamp_raw:parsed.timestamp_raw ~body
                |> Digestif.SHA256.to_raw_string
              in
              let matched = ref false in
              List.iter
                (fun provided ->
                  if Eqaf.equal expected provided then matched := true)
                parsed.signatures;
              if !matched then Ok () else Error `Invalid_signature))

let verify_request ~secret ?now ?tolerance_s
    ?(header_name = default_header_name) req =
  let tolerance_s = Option.value ~default:default_tolerance_s tolerance_s in
  validate_tolerance tolerance_s;
  match Request.header req header_name with
  | None -> Error `Missing_header
  | Some header ->
      verify ~secret ?now ~tolerance_s ~header:(Some header) (Request.body req)
