(* MIT License. Exact integer minor-unit money and ISO-4217 currency types. *)

module Currency = struct
  type t = string

  let is_ascii_alpha = function 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false

  let of_string raw =
    if
      String.length raw = 3
      && is_ascii_alpha raw.[0]
      && is_ascii_alpha raw.[1]
      && is_ascii_alpha raw.[2]
    then Ok (String.lowercase_ascii raw)
    else
      Error
        (Printf.sprintf
           "Invalid ISO-4217 currency '%s': expected 3 ASCII letters" raw)

  let of_string_exn raw =
    match of_string raw with Ok c -> c | Error msg -> invalid_arg msg

  let to_string t = t

  let is_zero_decimal = function
    | "bif" | "clp" | "djf" | "gnf" | "jpy" | "kmf" | "krw" | "mga" | "pyg"
    | "rwf" | "ugx" | "vnd" | "vuv" | "xaf" | "xof" | "xpf" ->
        true
    | _ -> false

  let usd = "usd"
  let eur = "eur"
  let gbp = "gbp"
  let cad = "cad"
  let aud = "aud"
  let jpy = "jpy"
  let equal = String.equal
  let compare = String.compare
  let pp fmt t = Format.pp_print_string fmt t
end

type t = { amount_minor : int64; currency : Currency.t }

type arithmetic_error =
  [ `Currency_mismatch of Currency.t * Currency.t | `Overflow ]

let make ~amount_minor ~currency = { amount_minor; currency }
let zero currency = { amount_minor = 0L; currency }
let usd_cents amount_minor = { amount_minor; currency = Currency.usd }
let amount_minor t = t.amount_minor
let currency t = t.currency
let is_zero t = Int64.equal t.amount_minor 0L
let is_negative t = Int64.compare t.amount_minor 0L < 0

let add a b =
  if not (Currency.equal a.currency b.currency) then
    Error (`Currency_mismatch (a.currency, b.currency))
  else
    let sum = Int64.add a.amount_minor b.amount_minor in
    let a_pos = Int64.compare a.amount_minor 0L > 0 in
    let b_pos = Int64.compare b.amount_minor 0L > 0 in
    let a_neg = Int64.compare a.amount_minor 0L < 0 in
    let b_neg = Int64.compare b.amount_minor 0L < 0 in
    let s_neg = Int64.compare sum 0L < 0 in
    let s_pos = Int64.compare sum 0L > 0 in
    if (a_pos && b_pos && s_neg) || (a_neg && b_neg && s_pos) then
      Error `Overflow
    else Ok { amount_minor = sum; currency = a.currency }

let sub a b =
  if not (Currency.equal a.currency b.currency) then
    Error (`Currency_mismatch (a.currency, b.currency))
  else if Int64.equal b.amount_minor Int64.min_int then
    if Int64.compare a.amount_minor 0L >= 0 then Error `Overflow
    else
      Ok
        {
          amount_minor = Int64.sub a.amount_minor b.amount_minor;
          currency = a.currency;
        }
  else add a { amount_minor = Int64.neg b.amount_minor; currency = b.currency }

let equal a b =
  Int64.equal a.amount_minor b.amount_minor
  && Currency.equal a.currency b.currency

let compare a b =
  match Currency.compare a.currency b.currency with
  | 0 -> Int64.compare a.amount_minor b.amount_minor
  | c -> c

let format_display t =
  let code = String.uppercase_ascii (Currency.to_string t.currency) in
  let sign = if Int64.compare t.amount_minor 0L < 0 then "-" else "" in
  let abs_val =
    if Int64.equal t.amount_minor Int64.min_int then Int64.max_int
    else Int64.abs t.amount_minor
  in
  let symbol =
    match Currency.to_string t.currency with
    | "usd" -> "$"
    | "eur" -> "EUR "
    | "gbp" -> "GBP "
    | _ -> ""
  in
  if Currency.is_zero_decimal t.currency then
    Printf.sprintf "%s%s%Ld %s" sign symbol abs_val code
  else
    let major = Int64.div abs_val 100L in
    let minor = Int64.rem abs_val 100L in
    if String.equal symbol "$" then
      Printf.sprintf "%s$%Ld.%02Ld %s" sign major minor code
    else Printf.sprintf "%s%Ld.%02Ld %s" sign major minor code

let pp fmt t = Format.pp_print_string fmt (format_display t)

let pp_arithmetic_error fmt = function
  | `Currency_mismatch (a, b) ->
      Format.fprintf fmt "currency mismatch (%a vs %a)" Currency.pp a
        Currency.pp b
  | `Overflow -> Format.pp_print_string fmt "int64 minor-unit overflow"
