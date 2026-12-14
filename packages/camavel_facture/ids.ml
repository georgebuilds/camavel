(* MIT License. Branded opaque Stripe and billing identifiers. *)

module type S = sig
  include Camavel_shared.Ids.BRANDED_ID

  val of_string_exn : string -> t
  val pp : Format.formatter -> t -> unit
end

let is_valid_stripe_token ~max_length s =
  let len = String.length s in
  if len = 0 || len > max_length then false
  else
    let ok = ref true in
    for i = 0 to len - 1 do
      let ch = String.unsafe_get s i in
      let code = Char.code ch in
      if
        code <= 0x20 || code >= 0x7f || ch = '/' || ch = '?' || ch = '#'
        || ch = '%'
      then ok := false
    done;
    !ok

module Make_prefixed (Spec : sig
  val brand : string
  val prefix : string option
  val max_length : int
end) : S = struct
  type t = string

  let brand = Spec.brand

  let of_string raw =
    if not (is_valid_stripe_token ~max_length:Spec.max_length raw) then
      Error
        (Printf.sprintf
           "Invalid %s: expected 1..%d printable ASCII characters without \
            whitespace, '/', '?', '#', or '%%'"
           brand Spec.max_length)
    else
      match Spec.prefix with
      | None -> Ok raw
      | Some prefix ->
          if
            String.starts_with ~prefix raw
            && String.length raw > String.length prefix
          then Ok raw
          else
            Error
              (Printf.sprintf "Invalid %s: expected prefix '%s'" brand prefix)

  let of_string_exn raw =
    match of_string raw with Ok v -> v | Error msg -> invalid_arg msg

  let to_string t = t
  let equal = String.equal
  let compare = String.compare
  let pp fmt v = Format.pp_print_string fmt v
end

module Customer_id = Make_prefixed (struct
  let brand = "CustomerId"
  let prefix = Some "cus_"
  let max_length = 255
end)

module Subscription_id = Make_prefixed (struct
  let brand = "SubscriptionId"
  let prefix = Some "sub_"
  let max_length = 255
end)

module Subscription_item_id = Make_prefixed (struct
  let brand = "SubscriptionItemId"
  let prefix = Some "si_"
  let max_length = 255
end)

module Checkout_session_id = Make_prefixed (struct
  let brand = "CheckoutSessionId"
  let prefix = Some "cs_"
  let max_length = 255
end)

module Invoice_id = Make_prefixed (struct
  let brand = "InvoiceId"
  let prefix = Some "in_"
  let max_length = 255
end)

module Payment_intent_id = Make_prefixed (struct
  let brand = "PaymentIntentId"
  let prefix = Some "pi_"
  let max_length = 255
end)

module Event_id = Make_prefixed (struct
  let brand = "EventId"
  let prefix = Some "evt_"
  let max_length = 255
end)

module Product_id = Make_prefixed (struct
  let brand = "ProductId"
  let prefix = Some "prod_"
  let max_length = 255
end)

module Price_id : S = struct
  type t = string

  let brand = "PriceId"

  let of_string raw =
    if not (is_valid_stripe_token ~max_length:255 raw) then
      Error
        "Invalid PriceId: expected 1..255 printable ASCII characters without \
         whitespace, '/', '?', '#', or '%'"
    else if
      (String.starts_with ~prefix:"price_" raw && String.length raw > 6)
      || (String.starts_with ~prefix:"plan_" raw && String.length raw > 5)
    then Ok raw
    else Error "Invalid PriceId: expected prefix 'price_' or legacy 'plan_'"

  let of_string_exn raw =
    match of_string raw with Ok v -> v | Error msg -> invalid_arg msg

  let to_string t = t
  let equal = String.equal
  let compare = String.compare
  let pp fmt t = Format.pp_print_string fmt t
end

module Portal_session_id = Make_prefixed (struct
  let brand = "PortalSessionId"
  let prefix = Some "bps_"
  let max_length = 255
end)

module Portal_configuration_id = Make_prefixed (struct
  let brand = "PortalConfigurationId"
  let prefix = Some "bpc_"
  let max_length = 255
end)

module Tax_id_id = Make_prefixed (struct
  let brand = "TaxIdId"
  let prefix = Some "txi_"
  let max_length = 255
end)

module Idempotency_key = Make_prefixed (struct
  let brand = "IdempotencyKey"
  let prefix = None
  let max_length = 255
end)
