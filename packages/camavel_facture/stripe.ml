(* MIT License. Stripe provider integration for Camavel Facture.
   Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel Holdings Inc. *)

module Config = struct
  type key_mode = Stripe_client.key_mode = Test | Live

  type environment = Stripe_client.environment =
    | Development
    | Test_env
    | Staging
    | Production

  type execution_mode = Stripe_client.execution_mode =
    | Jobs_queue of { queue : string }
    | Inline_in_request

  type error = Stripe_client.config_error =
    | Invalid_secret_key_prefix
    | Test_key_forbidden_in_production
    | Webhook_verification_disabled_in_production
    | Inline_execution_forbidden_in_production
    | Invalid_webhook_tolerance of int
    | Invalid_webhook_max_body_bytes of int
    | Invalid_api_version of string
    | Invalid_api_base of string
    | Invalid_queue_name of string

  type t = Stripe_client.config

  let default_api_version = Stripe_client.default_api_version
  let default_api_base = Stripe_client.default_api_base
  let default_webhook_queue = Stripe_client.default_webhook_queue
  let default_webhook_tolerance_s = Stripe_client.default_webhook_tolerance_s

  let default_webhook_max_body_bytes =
    Stripe_client.default_webhook_max_body_bytes

  let make = Stripe_client.make_config
  let key_mode = Stripe_client.key_mode
  let livemode = Stripe_client.livemode
  let api_version = Stripe_client.api_version
  let api_base = Stripe_client.api_base
  let environment = Stripe_client.environment
  let execution_mode = Stripe_client.execution_mode
  let webhook_tolerance_s = Stripe_client.webhook_tolerance_s
  let webhook_max_body_bytes = Stripe_client.webhook_max_body_bytes
  let webhook_verification_enabled = Stripe_client.webhook_verification_enabled
  let pp = Stripe_client.pp_config
  let pp_error = Stripe_client.pp_config_error
  let error_to_string = Stripe_client.config_error_to_string
end

module Client = Stripe_client

module Hooks = struct
  type checkout_completed = {
    checkout : Store.checkout_session;
    stripe_session_id : Ids.Checkout_session_id.t;
    stripe_customer_id : Ids.Customer_id.t option;
    amount_total_minor : int64 option;
    currency : Money.Currency.t option;
    payment_status : Store.payment_status;
    client_reference_id : string option;
  }

  type unreserved_checkout_completed = {
    stripe_session_id : Ids.Checkout_session_id.t;
    stripe_customer_id : Ids.Customer_id.t option;
    stripe_payment_intent_id : Ids.Payment_intent_id.t option;
    mode : Store.checkout_mode;
    amount_total_minor : int64 option;
    currency : Money.Currency.t option;
    payment_status : Store.payment_status;
    client_reference_id : string option;
    metadata : (string * string) list;
  }

  type t = {
    on_checkout_payment_succeeded :
      (Camavel_db.Tx.t -> checkout_completed -> (unit, string) result) option;
    on_unreserved_checkout_completed :
      (Camavel_db.Tx.t ->
      unreserved_checkout_completed ->
      (unit, string) result)
      option;
    on_subscription_synced :
      (Camavel_db.Tx.t -> Subscription.t -> (unit, string) result) option;
    on_invoice_paid :
      (Camavel_db.Tx.t -> Store.invoice -> (unit, string) result) option;
    on_payment_recovered :
      (Camavel_db.Tx.t -> Store.invoice -> (unit, string) result) option;
    on_payment_failed :
      (Camavel_db.Tx.t -> Store.invoice -> (unit, string) result) option;
    on_payment_action_required :
      (Camavel_db.Tx.t -> Store.invoice -> (unit, string) result) option;
    on_subscription_canceled :
      (Camavel_db.Tx.t -> Subscription.t -> (unit, string) result) option;
    on_unhandled_webhook_event :
      (Camavel_db.Tx.t ->
      Store.webhook_event ->
      ([ `Handled | `Ignored ], string) result)
      option;
  }

  let empty =
    {
      on_checkout_payment_succeeded = None;
      on_unreserved_checkout_completed = None;
      on_subscription_synced = None;
      on_invoice_paid = None;
      on_payment_recovered = None;
      on_payment_failed = None;
      on_payment_action_required = None;
      on_subscription_canceled = None;
      on_unhandled_webhook_event = None;
    }
end

type service = {
  pool : Camavel_db.Pool.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  client : Client.t;
  hooks : Hooks.t;
}

let now_ptime clock =
  match Ptime.of_float_s (Eio.Time.now clock) with
  | Some t -> t
  | None -> Ptime.epoch

let now_unix_s clock = Int64.of_float (Eio.Time.now clock)

let add_seconds t s =
  match Ptime.add_span t (Ptime.Span.of_int_s s) with Some t -> t | None -> t

let create ~pool ~clock ~client ~config ?(hooks = Hooks.empty) () =
  let stripe_client = Client.create ~client ~config in
  { pool; clock; client = stripe_client; hooks }

let create_for_test ~pool ~clock ~client ?secret_key ?webhook_secret
    ?(execution_mode =
      Config.Jobs_queue { queue = Config.default_webhook_queue })
    ?(hooks = Hooks.empty) () =
  let secret_key =
    match secret_key with
    | Some s -> s
    | None ->
        Result.get_ok
          (Camavel.Secret.of_nonempty_token
             "sk_test_camavel_facture_offline_key")
  in
  let webhook_secret =
    match webhook_secret with
    | Some s -> s
    | None ->
        Result.get_ok
          (Camavel.Secret.of_nonempty_token
             "whsec_camavel_facture_offline_secret")
  in
  let config =
    match
      Config.make ~secret_key ~webhook_secret ~environment:Config.Test_env
        ~execution_mode ()
    with
    | Ok c -> c
    | Error err -> invalid_arg (Config.error_to_string err)
  in
  create ~pool ~clock ~client ~config ~hooks ()

let pool s = s.pool
let clock s = s.clock
let config s = Client.config s.client
let client s = s.client

(* === Validation & JSON extraction helpers === *)

let json_member key = function
  | `Assoc fields -> List.assoc_opt key fields
  | _ -> None

let json_string key obj =
  match json_member key obj with Some (`String s) -> Some s | _ -> None

let json_bool key obj =
  match json_member key obj with Some (`Bool b) -> Some b | _ -> None

let json_int key obj =
  match json_member key obj with
  | Some (`Int n) -> Some n
  | Some (`Intlit s) -> int_of_string_opt s
  | _ -> None

let json_int64 key obj =
  match json_member key obj with
  | Some (`Int n) -> Some (Int64.of_int n)
  | Some (`Intlit s) -> Int64.of_string_opt s
  | _ -> None

let json_ptime key obj =
  match json_int64 key obj with
  | Some secs -> Ptime.of_float_s (Int64.to_float secs)
  | None -> None

let json_list key obj =
  match json_member key obj with Some (`List xs) -> xs | _ -> []

let json_string_or_id key obj =
  match json_member key obj with
  | Some (`String s) -> Some s
  | Some (`Assoc _ as nested) -> json_string "id" nested
  | _ -> None

let has_control_char s =
  let found = ref false in
  for i = 0 to String.length s - 1 do
    let code = Char.code (String.unsafe_get s i) in
    if code < 0x20 || code = 0x7f then found := true
  done;
  !found

let validate_redirect_url ~environment ~label raw =
  if String.length raw = 0 || has_control_char raw then
    Error (label ^ " must be a valid URL without control characters")
  else
    let uri = Uri.of_string raw in
    match (Uri.scheme uri, Uri.host uri, Uri.userinfo uri) with
    | Some "https", Some host, None when String.length host > 0 -> Ok raw
    | Some "http", Some host, None
      when environment <> Config.Production && String.length host > 0 ->
        Ok raw
    | Some "http", Some _, None ->
        Error (label ^ " must use https:// in production")
    | _ -> Error (label ^ " must be a valid http(s) URL without userinfo")

let is_stripe_hosted_host host =
  let h = String.lowercase_ascii host in
  let labels_valid =
    String.length h > 0
    && (not (String.contains h ' '))
    && List.for_all
         (fun lbl -> String.length lbl > 0)
         (String.split_on_char '.' h)
  in
  labels_valid
  && (String.equal h "stripe.com" || String.ends_with ~suffix:".stripe.com" h)

let validate_stripe_hosted_url ~label raw =
  if String.length raw = 0 || has_control_char raw then
    Error (label ^ " must be a valid URL without control characters")
  else
    let uri = Uri.of_string raw in
    match (Uri.scheme uri, Uri.host uri, Uri.userinfo uri) with
    | Some scheme, Some host, None
      when String.equal (String.lowercase_ascii scheme) "https"
           && is_stripe_hosted_host host ->
        Ok raw
    | Some scheme, _, _
      when not (String.equal (String.lowercase_ascii scheme) "https") ->
        Error (label ^ " must use https:// on a stripe.com host")
    | _ -> Error (label ^ " must point to a valid https://*.stripe.com host")

let normalized_origin raw =
  let uri = Uri.of_string raw in
  match (Uri.scheme uri, Uri.host uri, Uri.userinfo uri) with
  | Some scheme, Some host, None when String.length host > 0 -> (
      let scheme = String.lowercase_ascii scheme in
      let host = String.lowercase_ascii host in
      match (scheme, Uri.port uri) with
      | "https", None -> Some ("https", host, 443)
      | "http", None -> Some ("http", host, 80)
      | ("https" | "http"), Some port -> Some (scheme, host, port)
      | _ -> None)
  | _ -> None

let derive_idempotency_key ~clock ~scope ~parts =
  let salt = Camavel.Uuid_v7.generate_string ~clock () in
  let payload = String.concat "\x00" (scope :: (parts @ [ salt ])) in
  let digest = Camavel_http.Session.sha256_token payload in
  Ids.Idempotency_key.of_string_exn ("facture:" ^ scope ^ ":" ^ digest)

let ptime_to_unix_s t = Int64.of_float (Ptime.to_float_s t)

let extract_pm_summary_from_pm_obj pm_obj =
  let pm_kind = json_string "type" pm_obj in
  let card_obj = json_member "card" pm_obj in
  let pm_brand = Option.bind card_obj (json_string "brand") in
  let pm_last4 = Option.bind card_obj (json_string "last4") in
  let pm_exp_month = Option.bind card_obj (json_int "exp_month") in
  let pm_exp_year = Option.bind card_obj (json_int "exp_year") in
  (pm_kind, pm_brand, pm_last4, pm_exp_month, pm_exp_year)

let is_hex_char = function
  | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true
  | _ -> false

let is_valid_uuid s =
  if String.length s <> 36 then false
  else
    let ok = ref true in
    for i = 0 to 35 do
      let ch = String.unsafe_get s i in
      if i = 8 || i = 13 || i = 18 || i = 23 then (
        if ch <> '-' then ok := false)
      else if not (is_hex_char ch) then ok := false
    done;
    !ok

let validate_subscription_name name =
  let len = String.length name in
  if len = 0 || len > 80 || String.length (String.trim name) = 0 then
    Error "subscription_name must be between 1 and 80 non-blank characters"
  else Ok name

let failure_code_of_api_error = function
  | Client.Http_error { status; _ } -> Printf.sprintf "stripe_http_%d" status
  | Client.Transport_error (Camavel_http.Client.Timeout _) -> "stripe_timeout"
  | Client.Transport_error _ -> "stripe_transport_error"
  | Client.Decode_error _ -> "stripe_decode_error"

(* === Customers === *)

module Customers = struct
  let ensure service ~owner ?email ?name () =
    match Store.find_customer_by_owner service.pool owner with
    | Some existing -> Ok existing
    | None -> (
        (* Derive a bounded SHA-256 hex Idempotency-Key with per-attempt UUIDv7 salt
           so arbitrary valid Billable.org IDs (including long or '/' values) never
           violate Idempotency_key bounds and re-registration after GDPR unlink
           creates a fresh Stripe customer even within Stripe's 24-hour window. *)
        let attempt_salt =
          Camavel.Uuid_v7.generate_string ~clock:service.clock ()
        in
        let digest =
          Camavel_http.Session.sha256_token
            (Printf.sprintf "%s\x00%s\x00%s"
               (Billable.owner_kind owner)
               (Billable.owner_id owner) attempt_salt)
        in
        let idempotency_key =
          Ids.Idempotency_key.of_string_exn ("facture:cust:" ^ digest)
        in
        let fields =
          [
            ("metadata[owner_kind]", Billable.owner_kind owner);
            ("metadata[owner_id]", Billable.owner_id owner);
          ]
          @ (match email with Some e -> [ ("email", e) ] | None -> [])
          @ match name with Some n -> [ ("name", n) ] | None -> []
        in
        match
          Client.post_form service.client ~idempotency_key "/v1/customers"
            fields
        with
        | Error err -> Error err
        | Ok json -> (
            match
              Option.bind (json_string "id" json) (fun s ->
                  Result.to_option (Ids.Customer_id.of_string s))
            with
            | None ->
                Error
                  (Client.Decode_error
                     "Stripe customer response missing valid cus_ id")
            | Some stripe_customer_id -> (
                let livemode =
                  Option.value
                    ~default:(Config.livemode (config service))
                    (json_bool "livemode" json)
                in
                let tax_exempt =
                  Option.bind
                    (json_string "tax_exempt" json)
                    Store.tax_exempt_of_string
                  |> Option.value ~default:Store.None_exempt
                in
                let now = now_ptime service.clock in
                let id =
                  Camavel.Uuid_v7.generate_string ~clock:service.clock ()
                in
                match
                  Camavel_db.Tx.transaction service.pool (fun tx ->
                      match Store.find_customer_by_owner_tx tx owner with
                      | Some already -> Ok already
                      | None -> (
                          match
                            Camavel_db.Tx.savepoint_on_unique tx
                              ~sqlite_columns:[ "owner_kind"; "owner_id" ]
                              ~constraint_:"uq_billing_customers_active_owner"
                              (fun () -> `Owner_race)
                              (fun tx ->
                                match
                                  Store.upsert_customer tx ~id ~owner
                                    ~stripe_customer_id ~livemode ~tax_exempt
                                    ~now ()
                                with
                                | Ok cust -> Ok cust
                                | Error `Customer_anonymized ->
                                    Error `Customer_anonymized)
                          with
                          | Ok cust -> Ok cust
                          | Error `Owner_race -> (
                              match
                                Store.find_customer_by_owner_tx tx owner
                              with
                              | Some winner -> Ok winner
                              | None -> Error `Persist_failed)
                          | Error `Customer_anonymized ->
                              Error `Customer_anonymized))
                with
                | Ok cust -> Ok cust
                | Error `Customer_anonymized ->
                    Error
                      (Client.Decode_error
                         "Stripe customer ID belongs to an anonymized billing \
                          record")
                | Error `Persist_failed ->
                    Error
                      (Client.Decode_error "Failed to persist billing_customers")
                )))

  let set_generic_trial service ~owner ~trial_ends_at =
    let now = now_ptime service.clock in
    let valid_ts =
      match trial_ends_at with
      | None -> true
      | Some ends_at -> Ptime.compare ends_at now > 0
    in
    if not valid_ts then Error `Invalid_trial_end
    else
      Camavel_db.Tx.transaction service.pool (fun tx ->
          match Store.lock_customer_by_owner_tx tx owner with
          | None -> Error `Customer_not_found
          | Some _ -> (
              match
                Store.set_customer_trial_ends_at tx ~owner ~trial_ends_at ~now
              with
              | Some updated -> Ok updated
              | None -> Error `Customer_not_found))
end

(* === Checkout === *)

module Checkout = struct
  type tax_setting = Disabled | Enabled

  type tax_policy = {
    automatic_tax : tax_setting;
    tax_id_collection : tax_setting;
    customer_update_address : bool;
    customer_update_name : bool;
  }

  let tax_policy_disabled =
    {
      automatic_tax = Disabled;
      tax_id_collection = Disabled;
      customer_update_address = false;
      customer_update_name = false;
    }

  let tax_policy_automatic ?(collect_tax_id = false) ?(update_name = false) () =
    {
      automatic_tax = Enabled;
      tax_id_collection = (if collect_tax_id then Enabled else Disabled);
      customer_update_address = true;
      customer_update_name = update_name || collect_tax_id;
    }

  type line_item =
    | Price of { price : Ids.Price_id.t; quantity : int option }
    | Inline_price_data of {
        name : string;
        unit_amount : Money.t;
        quantity : int;
      }

  type started_session = {
    reservation : Store.checkout_session;
    stripe_id : Ids.Checkout_session_id.t;
    url : string;
    reused : bool;
  }

  type return_status =
    | Confirmed of Store.checkout_session
    | Pending_webhook of Store.checkout_session
    | Expired of Store.checkout_session
    | Not_found
    | Owner_mismatch

  type error = Invalid_input of string | Stripe_api of Client.api_error

  let error_to_string = function
    | Invalid_input msg -> "Invalid checkout input: " ^ msg
    | Stripe_api err -> Client.api_error_to_string err

  let pp_error fmt err = Format.pp_print_string fmt (error_to_string err)
  let default_session_ttl_s = 1_800

  let validate_urls ~environment ~success_url ~cancel_url =
    match
      validate_redirect_url ~environment ~label:"success_url" success_url
    with
    | Error msg -> Error (Invalid_input msg)
    | Ok _ -> (
        match
          validate_redirect_url ~environment ~label:"cancel_url" cancel_url
        with
        | Error msg -> Error (Invalid_input msg)
        | Ok _ -> Ok ())

  let encode_line_items items =
    if items = [] then
      Error (Invalid_input "Checkout requires at least one line item")
    else
      let rec loop idx acc = function
        | [] -> Ok (List.rev acc)
        | Price { price; quantity } :: rest -> (
            match quantity with
            | Some q when q <= 0 ->
                Error (Invalid_input "Line item quantity must be positive")
            | _ ->
                let base =
                  [
                    ( Printf.sprintf "line_items[%d][price]" idx,
                      Ids.Price_id.to_string price );
                  ]
                  @
                  match quantity with
                  | Some q ->
                      [
                        ( Printf.sprintf "line_items[%d][quantity]" idx,
                          string_of_int q );
                      ]
                  | None -> []
                in
                loop (idx + 1) (List.rev_append base acc) rest)
        | Inline_price_data { name; unit_amount; quantity } :: rest ->
            if String.length (String.trim name) = 0 then
              Error (Invalid_input "Inline price_data name must not be empty")
            else if quantity <= 0 then
              Error (Invalid_input "Line item quantity must be positive")
            else if Money.is_negative unit_amount then
              Error
                (Invalid_input
                   "Inline price_data unit_amount must not be negative")
            else
              let fields =
                [
                  ( Printf.sprintf "line_items[%d][price_data][currency]" idx,
                    Money.Currency.to_string (Money.currency unit_amount) );
                  ( Printf.sprintf
                      "line_items[%d][price_data][product_data][name]" idx,
                    name );
                  ( Printf.sprintf "line_items[%d][price_data][unit_amount]" idx,
                    Int64.to_string (Money.amount_minor unit_amount) );
                  ( Printf.sprintf "line_items[%d][quantity]" idx,
                    string_of_int quantity );
                ]
              in
              loop (idx + 1) (List.rev_append fields acc) rest
      in
      loop 0 [] items

  let compute_request_fingerprint ~mode ~subscription_name ~items
      ~expected_amount ~trial_days ~automatic_tax ~tax_id_collection
      ~customer_update_address ~customer_update_name
      ~payment_method_configuration ~client_reference_id ~success_url
      ~cancel_url =
    let opt_s = function Some s -> `String s | None -> `Null in
    let opt_i = function Some n -> `Int n | None -> `Null in
    let tax_s = function Enabled -> "enabled" | Disabled -> "disabled" in
    let item_json = function
      | Price { price; quantity } ->
          `Assoc
            [
              ("kind", `String "price");
              ("price", `String (Ids.Price_id.to_string price));
              ("quantity", opt_i quantity);
            ]
      | Inline_price_data { name; unit_amount; quantity } ->
          `Assoc
            [
              ("kind", `String "inline");
              ("name", `String name);
              ( "amount",
                `Intlit (Int64.to_string (Money.amount_minor unit_amount)) );
              ( "currency",
                `String (Money.Currency.to_string (Money.currency unit_amount))
              );
              ("quantity", `Int quantity);
            ]
    in
    let canonical =
      Yojson.Safe.to_string
        (`Assoc
           ([
              ("mode", `String (Store.checkout_mode_to_string mode));
              ("subscription_name", opt_s subscription_name);
              ("items", `List (List.map item_json items));
              ( "expected_amount_minor",
                match expected_amount with
                | Some m -> `Intlit (Int64.to_string (Money.amount_minor m))
                | None -> `Null );
              ( "currency",
                opt_s
                  (Option.map
                     (fun m -> Money.Currency.to_string (Money.currency m))
                     expected_amount) );
              ("trial_days", opt_i trial_days);
              ("automatic_tax", `String (tax_s automatic_tax));
              ("tax_id_collection", `String (tax_s tax_id_collection));
              ("pmc", opt_s payment_method_configuration);
              ("client_reference_id", opt_s client_reference_id);
              ("success_url", `String success_url);
              ("cancel_url", `String cancel_url);
            ]
           @ (if customer_update_address then
                [ ("customer_update_address", `Bool true) ]
              else [])
           @
           if customer_update_name then [ ("customer_update_name", `Bool true) ]
           else []))
    in
    Camavel_http.Session.sha256_token canonical

  let fetch_open_session_url service stripe_id =
    let path =
      "/v1/checkout/sessions/"
      ^ Uri.pct_encode (Ids.Checkout_session_id.to_string stripe_id)
    in
    match Client.get service.client path with
    | Error err -> Error err
    | Ok json -> (
        match (json_string "status" json, json_string "url" json) with
        | Some "open", Some url when String.length url > 0 -> Ok (`Open url)
        | Some "expired", _ -> Ok `Expired
        | Some "complete", _ ->
            let payment_status =
              Option.bind
                (json_string "payment_status" json)
                Store.payment_status_of_string
              |> Option.value ~default:Store.Paid
            in
            let pi_opt =
              Option.bind (json_string_or_id "payment_intent" json) (fun s ->
                  Result.to_option (Ids.Payment_intent_id.of_string s))
            in
            Ok (`Complete (payment_status, pi_opt))
        | _ -> Ok `Unavailable)

  let mark_session_expired service (cs : Store.checkout_session) =
    ignore
      (Camavel_db.Tx.transaction service.pool (fun tx ->
           Store.mark_checkout_status tx ~id:cs.id ~status:Store.Expired
             ~now:(now_ptime service.clock) ();
           Ok ()))

  (* [ttl_s] is only a local limit, so Stripe keeps a session payable for longer.
     This expires the session at Stripe and records what Stripe reports. *)
  let close_session_at_stripe service (cs : Store.checkout_session) stripe_id =
    let path =
      "/v1/checkout/sessions/"
      ^ Uri.pct_encode (Ids.Checkout_session_id.to_string stripe_id)
    in
    let closed () =
      mark_session_expired service cs;
      Ok `Closed
    in
    match
      Client.post_form service.client
        ~idempotency_key:
          (* A new key each time: Stripe replays a stored failure for a
             repeated key, and expiring a session twice is harmless. *)
          (Ids.Idempotency_key.of_string_exn
             ("checkout-expire:"
             ^ Camavel.Uuid_v7.generate_string ~clock:service.clock ()))
        (path ^ "/expire") []
    with
    | Ok _ -> closed ()
    | Error err when Client.is_retryable_error err -> Error err
    | Error _ -> (
        (* Stripe refuses to expire a session that is not open. *)
        match Client.get service.client path with
        | Error (Client.Http_error { status = 404; _ }) -> closed ()
        | Error err -> Error err
        | Ok json -> (
            match json_string "status" json with
            | Some "expired" -> closed ()
            | Some "complete" ->
                Ok
                  (`Complete
                     (Option.bind (json_string_or_id "subscription" json)
                        (fun s ->
                          Result.to_option (Ids.Subscription_id.of_string s))))
            | _ ->
                Error
                  (Client.Decode_error
                     "Stripe Checkout Session could not be expired")))

  (* Closes the customer's earlier sessions before a replacement is created, so
     only one of them can be paid. *)
  let close_lapsed_sessions service ~customer_id ~mode ?subscription_name
      ?idempotency_key () =
    let rec loop = function
      | [] -> Ok ()
      | (cs : Store.checkout_session) :: rest -> (
          match cs.stripe_session_id with
          | None -> loop rest
          | Some _ when Some cs.idempotency_key = idempotency_key -> loop rest
          | Some stripe_id -> (
              match close_session_at_stripe service cs stripe_id with
              | Error err -> Error (Stripe_api err)
              | Ok `Closed -> loop rest
              | Ok (`Complete sub_id) ->
                  let synced =
                    match sub_id with
                    | None -> false
                    | Some id ->
                        Option.is_some
                          (Store.find_subscription_by_stripe_id service.pool id)
                  in
                  if mode = Store.Subscription && not synced then
                    Error
                      (Invalid_input
                         "Existing checkout session is already complete; \
                          awaiting webhook reconciliation")
                  else loop rest))
    in
    loop
      (Store.list_lapsed_open_checkouts service.pool ~customer_id ~mode
         ?subscription_name ~now:(now_ptime service.clock) ())

  let start_common service ~owner ?customer_email ~mode ?subscription_name
      ~items ?expected_amount ?trial_days ?tax_policy
      ?(automatic_tax = Disabled) ?(tax_id_collection = Disabled)
      ?payment_method_configuration ?client_reference_id ?idempotency_key
      ?(reuse_open_session = true) ?(ttl_s = default_session_ttl_s) ~success_url
      ~cancel_url () =
    let ( automatic_tax,
          tax_id_collection,
          customer_update_address,
          customer_update_name ) =
      match tax_policy with
      | Some p ->
          ( p.automatic_tax,
            p.tax_id_collection,
            p.customer_update_address || p.automatic_tax = Enabled,
            p.customer_update_name || p.tax_id_collection = Enabled )
      | None ->
          ( automatic_tax,
            tax_id_collection,
            automatic_tax = Enabled,
            tax_id_collection = Enabled )
    in
    if ttl_s < 60 || ttl_s > 86_400 then
      Error (Invalid_input "ttl_s must be between 60 and 86400 seconds")
    else
      match
        validate_urls
          ~environment:(Config.environment (config service))
          ~success_url ~cancel_url
      with
      | Error e -> Error e
      | Ok () -> (
          match encode_line_items items with
          | Error e -> Error e
          | Ok item_fields -> (
              match
                Customers.ensure service ~owner ?email:customer_email ()
              with
              | Error err -> Error (Stripe_api err)
              | Ok customer -> (
                  let now = now_ptime service.clock in
                  let expires_at = add_seconds now ttl_s in
                  let expected_amount_minor =
                    Option.map Money.amount_minor expected_amount
                  in
                  let expected_currency =
                    Option.map Money.currency expected_amount
                  in
                  let request_fingerprint =
                    compute_request_fingerprint ~mode ~subscription_name ~items
                      ~expected_amount ~trial_days ~automatic_tax
                      ~tax_id_collection ~customer_update_address
                      ~customer_update_name ~payment_method_configuration
                      ~client_reference_id ~success_url ~cancel_url
                  in
                  let lapsed_step =
                    close_lapsed_sessions service ~customer_id:customer.id ~mode
                      ?subscription_name ?idempotency_key ()
                  in
                  let reservation_step =
                    Result.bind lapsed_step @@ fun () ->
                    Camavel_db.Tx.transaction service.pool (fun tx ->
                        (* Serialize concurrent checkout creation per customer *)
                        ignore
                          (Store.lock_customer_by_stripe_id_tx tx
                             customer.stripe_customer_id);
                        match idempotency_key with
                        | Some explicit_key -> (
                            let validate_existing
                                (found : Store.checkout_session) =
                              let owner_ok =
                                found.customer_id = Some customer.id
                              in
                              let fp_ok =
                                found.request_fingerprint
                                = Some request_fingerprint
                              in
                              if not (owner_ok && fp_ok) then
                                Error
                                  (Invalid_input
                                     "idempotency_key was already used for a \
                                      different checkout request")
                              else
                                match found.status with
                                | Store.Complete ->
                                    Error
                                      (Invalid_input
                                         "Checkout session for idempotency_key \
                                          is already complete")
                                | Store.Expired | Store.Failed ->
                                    Error
                                      (Invalid_input
                                         "Checkout session for idempotency_key \
                                          is already terminal")
                                | Store.Reserved | Store.Open ->
                                    Ok (`Existing found)
                            in
                            match
                              Store.find_checkout_by_idempotency_key_tx tx
                                explicit_key
                            with
                            | Some found -> validate_existing found
                            | None -> (
                                let id =
                                  Camavel.Uuid_v7.generate_string
                                    ~clock:service.clock ()
                                in
                                match
                                  Camavel_db.Tx.savepoint_on_unique tx
                                    ~sqlite_columns:[ "idempotency_key" ]
                                    ~constraint_:
                                      "billing_checkout_sessions_idempotency_key_key"
                                    (fun () -> `Idem_conflict)
                                    (fun tx ->
                                      Ok
                                        (Store.reserve_checkout tx ~id
                                           ~customer_id:customer.id
                                           ?user_id:(Billable.user_id_opt owner)
                                           ~mode ?subscription_name
                                           ?client_reference_id
                                           ~idempotency_key:explicit_key
                                           ~request_fingerprint
                                           ?expected_amount_minor
                                           ?currency:expected_currency
                                           ~expires_at ~now ()))
                                with
                                | Ok reserved -> Ok (`New reserved)
                                | Error `Idem_conflict -> (
                                    match
                                      Store.find_checkout_by_idempotency_key_tx
                                        tx explicit_key
                                    with
                                    | Some found -> validate_existing found
                                    | None ->
                                        Error
                                          (Invalid_input
                                             "idempotency_key was already used \
                                              for a different checkout request")
                                    )))
                        | None -> (
                            let existing_opt =
                              if reuse_open_session then
                                Store.find_active_checkout_for_customer_tx tx
                                  ~customer_id:customer.id ~mode
                                  ?subscription_name ~request_fingerprint ~now
                                  ()
                              else None
                            in
                            match existing_opt with
                            | Some active -> Ok (`Existing active)
                            | None ->
                                let id =
                                  Camavel.Uuid_v7.generate_string
                                    ~clock:service.clock ()
                                in
                                let idem =
                                  Ids.Idempotency_key.of_string_exn
                                    ("checkout:" ^ id)
                                in
                                let reserved =
                                  Store.reserve_checkout tx ~id
                                    ~customer_id:customer.id
                                    ?user_id:(Billable.user_id_opt owner)
                                    ~mode ?subscription_name
                                    ?client_reference_id ~idempotency_key:idem
                                    ~request_fingerprint ?expected_amount_minor
                                    ?currency:expected_currency ~expires_at ~now
                                    ()
                                in
                                Ok (`New reserved)))
                  in
                  match reservation_step with
                  | Error err -> Error err
                  | Ok res_kind -> (
                      let reservation, reusable_stripe_id =
                        match res_kind with
                        | `New r -> (r, None)
                        | `Existing r -> (r, r.stripe_session_id)
                      in
                      let resolution =
                        match reusable_stripe_id with
                        | None -> Ok (`Proceed reservation)
                        | Some sid -> (
                            match fetch_open_session_url service sid with
                            | Error api_err -> Error (Stripe_api api_err)
                            | Ok (`Open url) ->
                                Ok
                                  (`Reused
                                     {
                                       reservation;
                                       stripe_id = sid;
                                       url;
                                       reused = true;
                                     })
                            | Ok (`Complete (_ps, _pi_opt)) ->
                                (* Do not prematurely set status='complete' here:
                                   transitioning to Complete must happen atomically
                                   inside Reconcile.reconcile_checkout_event so
                                   subscription sync and on_checkout_payment_succeeded
                                   never get skipped when the webhook arrives. *)
                                Error
                                  (Invalid_input
                                     "Existing checkout session is already \
                                      complete; awaiting webhook \
                                      reconciliation")
                            | Ok (`Expired | `Unavailable) ->
                                ignore
                                  (Camavel_db.Tx.transaction service.pool
                                     (fun tx ->
                                       Store.mark_checkout_status tx
                                         ~id:reservation.id
                                         ~status:Store.Expired
                                         ~now:(now_ptime service.clock) ();
                                       Ok ()));
                                if Option.is_some idempotency_key then
                                  Error
                                    (Invalid_input
                                       "Checkout session for idempotency_key \
                                        has expired")
                                else
                                  let id =
                                    Camavel.Uuid_v7.generate_string
                                      ~clock:service.clock ()
                                  in
                                  let idem =
                                    Ids.Idempotency_key.of_string_exn
                                      ("checkout:" ^ id)
                                  in
                                  let fresh =
                                    Result.get_ok
                                      (Camavel_db.Tx.transaction service.pool
                                         (fun tx ->
                                           ignore
                                             (Store
                                              .lock_customer_by_stripe_id_tx tx
                                                customer.stripe_customer_id);
                                           Ok
                                             (Store.reserve_checkout tx ~id
                                                ~customer_id:customer.id
                                                ?user_id:
                                                  (Billable.user_id_opt owner)
                                                ~mode ?subscription_name
                                                ?client_reference_id
                                                ~idempotency_key:idem
                                                ~request_fingerprint
                                                ?expected_amount_minor
                                                ?currency:expected_currency
                                                ~expires_at
                                                ~now:(now_ptime service.clock)
                                                ())))
                                  in
                                  Ok (`Proceed fresh))
                      in
                      match resolution with
                      | Error e -> Error e
                      | Ok (`Reused started) -> Ok started
                      | Ok (`Proceed active_res) -> (
                          let form_fields =
                            [
                              ("mode", Store.checkout_mode_to_string mode);
                              ( "customer",
                                Ids.Customer_id.to_string
                                  customer.stripe_customer_id );
                              ("success_url", success_url);
                              ("cancel_url", cancel_url);
                              ("metadata[reservation_id]", active_res.id);
                              ("metadata[owner_kind]", Billable.owner_kind owner);
                              ("metadata[owner_id]", Billable.owner_id owner);
                            ]
                            @ item_fields
                            @ (match client_reference_id with
                              | Some r -> [ ("client_reference_id", r) ]
                              | None -> [])
                            @ (match subscription_name with
                              | Some sname when mode = Store.Subscription ->
                                  [
                                    ( "subscription_data[metadata][subscription_name]",
                                      sname );
                                  ]
                              | _ -> [])
                            @ (match trial_days with
                              | Some d when d > 0 && mode = Store.Subscription
                                ->
                                  [
                                    ( "subscription_data[trial_period_days]",
                                      string_of_int d );
                                  ]
                              | _ -> [])
                            @ (match automatic_tax with
                              | Enabled ->
                                  [ ("automatic_tax[enabled]", "true") ]
                              | Disabled -> [])
                            @ (if customer_update_address then
                                 [ ("customer_update[address]", "auto") ]
                               else [])
                            @ (if customer_update_name then
                                 [ ("customer_update[name]", "auto") ]
                               else [])
                            @ (match tax_id_collection with
                              | Enabled ->
                                  [ ("tax_id_collection[enabled]", "true") ]
                              | Disabled -> [])
                            @
                            match payment_method_configuration with
                            | Some pmc ->
                                [ ("payment_method_configuration", pmc) ]
                            | None -> []
                          in
                          match
                            Client.post_form service.client
                              ~idempotency_key:active_res.idempotency_key
                              "/v1/checkout/sessions" form_fields
                          with
                          | Error api_err ->
                              if not (Client.is_retryable_error api_err) then
                                ignore
                                  (Camavel_db.Tx.transaction service.pool
                                     (fun tx ->
                                       Store.mark_checkout_status tx
                                         ~id:active_res.id ~status:Store.Failed
                                         ~now:(now_ptime service.clock) ();
                                       Ok ()));
                              Error (Stripe_api api_err)
                          | Ok json -> (
                              let id_opt =
                                Option.bind (json_string "id" json) (fun s ->
                                    Result.to_option
                                      (Ids.Checkout_session_id.of_string s))
                              in
                              let url_opt =
                                Option.bind (json_string "url" json) (fun u ->
                                    Result.to_option
                                      (validate_redirect_url
                                         ~environment:
                                           (Config.environment (config service))
                                         ~label:"checkout url" u))
                              in
                              match (id_opt, url_opt) with
                              | Some stripe_id, Some url
                                when String.length url > 0 ->
                                  let updated =
                                    Result.get_ok
                                      (Camavel_db.Tx.transaction service.pool
                                         (fun tx ->
                                           Ok
                                             (Store.mark_checkout_open tx
                                                ~id:active_res.id
                                                ~stripe_session_id:stripe_id
                                                ~now:(now_ptime service.clock))))
                                  in
                                  Ok
                                    {
                                      reservation = updated;
                                      stripe_id;
                                      url;
                                      reused = false;
                                    }
                              | _ ->
                                  Error
                                    (Stripe_api
                                       (Client.Decode_error
                                          "Stripe Checkout Session response \
                                           missing id or hosted url"))))))))

  let start_subscription service ~owner ?customer_email
      ?(subscription_name = Subscription.default_name) ~items ?trial_days
      ?tax_policy ?automatic_tax ?tax_id_collection
      ?payment_method_configuration ?client_reference_id ?idempotency_key
      ?reuse_open_session ?ttl_s ~success_url ~cancel_url () =
    match validate_subscription_name subscription_name with
    | Error msg -> Error (Invalid_input msg)
    | Ok subscription_name -> (
        match trial_days with
        | Some d when d <= 0 ->
            Error (Invalid_input "trial_days must be positive when provided")
        | _ ->
            start_common service ~owner ?customer_email ~mode:Store.Subscription
              ~subscription_name ~items ?trial_days ?tax_policy ?automatic_tax
              ?tax_id_collection ?payment_method_configuration
              ?client_reference_id ?idempotency_key ?reuse_open_session ?ttl_s
              ~success_url ~cancel_url ())

  let start_payment service ~owner ?customer_email ~items ?expected_amount
      ?tax_policy ?automatic_tax ?tax_id_collection
      ?payment_method_configuration ?client_reference_id ?idempotency_key
      ?reuse_open_session ?ttl_s ~success_url ~cancel_url () =
    match expected_amount with
    | Some m when Money.is_negative m ->
        Error (Invalid_input "expected_amount must not be negative")
    | _ ->
        start_common service ~owner ?customer_email ~mode:Store.Payment ~items
          ?expected_amount ?tax_policy ?automatic_tax ?tax_id_collection
          ?payment_method_configuration ?client_reference_id ?idempotency_key
          ?reuse_open_session ?ttl_s ~success_url ~cancel_url ()

  let reconcile_return service ~owner ~session_id =
    match Store.find_checkout_by_stripe_id service.pool session_id with
    | None -> Not_found
    | Some cs -> (
        (* When customer_id is linked, require an active customer match and never
           fall back to user_id so GDPR unlink immediately revokes access. *)
        let owner_matches =
          match cs.customer_id with
          | Some cs_cid -> (
              match Store.find_customer_by_owner service.pool owner with
              | Some cust -> String.equal cust.id cs_cid
              | None -> false)
          | None -> (
              match (Billable.user_id_opt owner, cs.user_id) with
              | Some uid, Some cs_uid ->
                  Camavel_shared.Ids.User_id.equal uid cs_uid
              | _ -> false)
        in
        if not owner_matches then Owner_mismatch
        else
          match cs.status with
          | Store.Complete -> Confirmed cs
          | Store.Expired | Store.Failed -> Expired cs
          | Store.Reserved | Store.Open -> (
              let now = now_ptime service.clock in
              if Ptime.compare now cs.expires_at < 0 then Pending_webhook cs
              else
                match
                  Option.map
                    (close_session_at_stripe service cs)
                    cs.stripe_session_id
                with
                | None | Some (Ok `Closed) -> Expired cs
                (* Paid, or not known yet: the webhook settles it. *)
                | Some (Ok (`Complete _) | Error _) -> Pending_webhook cs))
end

(* === Canonical Pull Reconciliation === *)

(* Resolve meter IDs before acquiring customer locks. A meter that Stripe will
   not return, for example because a restricted key cannot read meters, is
   skipped, and [Store.upsert_subscription] keeps the name it already has. A
   temporary failure is reported so that the sync is retried, except
   [after_write], when Stripe has already applied the change. *)
let resolve_meters ?(after_write = false) service ~many response =
  Result.bind response (fun json ->
      let subscriptions = if many then json_list "data" json else [ json ] in
      let ids =
        List.concat_map
          (fun sub ->
            match json_member "items" sub with
            | None -> []
            | Some items ->
                List.filter_map
                  (fun item ->
                    Option.bind (json_member "price" item) (fun price ->
                        Option.bind
                          (json_member "recurring" price)
                          (json_string_or_id "meter")))
                  (json_list "data" items))
          subscriptions
        |> List.sort_uniq String.compare
      in
      let rec fetch acc = function
        | [] -> Ok (json, acc)
        | id :: rest -> (
            match
              Client.get service.client
                ("/v1/billing/meters/" ^ Uri.pct_encode id)
            with
            | Error err when Client.is_retryable_error err ->
                if after_write then Ok (json, acc) else Error err
            | Error _ -> fetch acc rest
            | Ok meter -> (
                match json_string "event_name" meter with
                | Some name when name <> "" -> fetch ((id, name) :: acc) rest
                | _ -> fetch acc rest))
      in
      fetch [] ids)

module Reconcile = struct
  type outcome = Processed | Ignored | Failed of string

  let parse_items_from_subscription ~meters ~clock json =
    let items_data =
      match json_member "items" json with
      | Some items_obj -> json_list "data" items_obj
      | None -> []
    in
    let rec loop acc min_start max_end = function
      | [] -> Ok (List.rev acc, min_start, max_end)
      | item_json :: rest -> (
          let item_id_opt =
            Option.bind (json_string "id" item_json) (fun s ->
                Result.to_option (Ids.Subscription_item_id.of_string s))
          in
          let price_obj = json_member "price" item_json in
          let price_id_opt =
            Option.bind price_obj (fun po ->
                Option.bind (json_string "id" po) (fun s ->
                    Result.to_option (Ids.Price_id.of_string s)))
          in
          let product_id_opt =
            Option.bind price_obj (fun po ->
                Option.bind (json_string_or_id "product" po) (fun s ->
                    Result.to_option (Ids.Product_id.of_string s)))
          in
          let usage_type =
            Option.bind price_obj (fun po ->
                Option.bind (json_member "recurring" po) (fun rec_obj ->
                    json_string "usage_type" rec_obj))
          in
          let billing_scheme =
            match usage_type with
            | Some "metered" -> Subscription.Metered
            | _ -> Subscription.Licensed
          in
          let meter_event_name =
            Option.bind price_obj (fun po ->
                Option.bind (json_member "recurring" po) (fun rec_obj ->
                    Option.bind (json_string_or_id "meter" rec_obj) (fun id ->
                        List.assoc_opt id meters)))
          in
          let quantity =
            if billing_scheme = Subscription.Metered then None
            else json_int "quantity" item_json
          in
          let item_start = json_ptime "current_period_start" item_json in
          let item_end = json_ptime "current_period_end" item_json in
          let next_start =
            match (min_start, item_start) with
            | None, s -> s
            | Some a, Some b when Ptime.compare b a < 0 -> Some b
            | s, _ -> s
          in
          let next_end =
            match (max_end, item_end) with
            | None, e -> e
            | Some a, Some b when Ptime.compare b a > 0 -> Some b
            | e, _ -> e
          in
          match (item_id_opt, product_id_opt, price_id_opt) with
          | Some stripe_item_id, Some stripe_product_id, Some stripe_price_id ->
              let item =
                {
                  Store.id = Camavel.Uuid_v7.generate_string ~clock ();
                  stripe_item_id;
                  stripe_product_id;
                  stripe_price_id;
                  billing_scheme;
                  meter_event_name;
                  quantity;
                }
              in
              loop (item :: acc) next_start next_end rest
          | _ -> Error "invalid_subscription_item")
    in
    loop [] None None items_data

  let sync_subscription_json service ~fetched_at ~meters tx ~customer_id json =
    let expected_livemode = Config.livemode (config service) in
    let obj_livemode =
      Option.value ~default:expected_livemode (json_bool "livemode" json)
    in
    if obj_livemode <> expected_livemode then Error "livemode_mismatch"
    else
      match
        ( Option.bind (json_string "id" json) (fun s ->
              Result.to_option (Ids.Subscription_id.of_string s)),
          Option.bind (json_string "status" json) Subscription.status_of_string,
          Option.bind (json_string "currency" json) (fun s ->
              Result.to_option (Money.Currency.of_string s)) )
      with
      | Some stripe_subscription_id, Some stripe_status, Some currency -> (
          match
            parse_items_from_subscription ~meters ~clock:service.clock json
          with
          | Error code -> Error code
          | Ok (items, item_period_start, item_period_end) -> (
              let raw_sub_name =
                Option.bind (json_member "metadata" json) (fun meta ->
                    json_string "subscription_name" meta)
                |> Option.value ~default:Subscription.default_name
              in
              match validate_subscription_name raw_sub_name with
              | Error _ -> Error "invalid_subscription_name"
              | Ok subscription_name -> (
                  let primary_price_id, quantity =
                    match items with
                    | [ single ] ->
                        (Some single.stripe_price_id, single.quantity)
                    | _ -> (None, None)
                  in
                  let raw_cancel_at_period_end =
                    Option.value ~default:false
                      (json_bool "cancel_at_period_end" json)
                  in
                  let cancel_at = json_ptime "cancel_at" json in
                  let cancel_at_period_end =
                    raw_cancel_at_period_end
                    || Option.is_some cancel_at
                       && stripe_status <> Subscription.Canceled
                  in
                  let trial_ends_at = json_ptime "trial_end" json in
                  let current_period_start =
                    match json_ptime "current_period_start" json with
                    | Some _ as s -> s
                    | None -> item_period_start
                  in
                  let current_period_end =
                    match json_ptime "current_period_end" json with
                    | Some _ as e -> e
                    | None -> item_period_end
                  in
                  let canceled_at = json_ptime "canceled_at" json in
                  let ends_at =
                    match json_ptime "ended_at" json with
                    | Some _ as e -> e
                    | None -> (
                        match cancel_at with
                        | Some _ as ca -> ca
                        | None ->
                            if cancel_at_period_end then
                              match current_period_end with
                              | Some _ as e -> e
                              | None -> trial_ends_at
                            else None)
                  in
                  let latest_invoice_id =
                    Option.bind (json_string_or_id "latest_invoice" json)
                      (fun s -> Result.to_option (Ids.Invoice_id.of_string s))
                  in
                  let now = now_ptime service.clock in
                  (* If Stripe expanded default_payment_method on the subscription,
                     opportunistically refresh cached non-PII display fields on the
                     active customer row. *)
                  (match json_member "default_payment_method" json with
                  | Some (`Assoc _ as pm_obj) -> (
                      let pm_kind, pm_brand, pm_last4, pm_exp_month, pm_exp_year
                          =
                        extract_pm_summary_from_pm_obj pm_obj
                      in
                      if Option.is_some pm_kind || Option.is_some pm_last4 then
                        match Store.find_customer_by_id_tx tx customer_id with
                        | Some cust when Option.is_none cust.anonymized_at -> (
                            match
                              Billable.of_columns ~owner_kind:cust.owner_kind
                                ~owner_id:cust.owner_id
                            with
                            | Ok owner ->
                                ignore
                                  (Store.upsert_customer tx ~id:cust.id ~owner
                                     ~stripe_customer_id:cust.stripe_customer_id
                                     ~livemode:cust.livemode ?pm_kind ?pm_brand
                                     ?pm_last4 ?pm_exp_month ?pm_exp_year
                                     ~tax_exempt:cust.tax_exempt
                                     ?trial_ends_at:cust.trial_ends_at ~now ())
                            | Error _ -> ())
                        | _ -> ())
                  | _ -> ());
                  let prev_status =
                    Option.map
                      (fun (existing : Subscription.t) ->
                        existing.stripe_status)
                      (Store.find_subscription_by_stripe_id_tx tx
                         stripe_subscription_id)
                  in
                  let id =
                    Camavel.Uuid_v7.generate_string ~clock:service.clock ()
                  in
                  let sub =
                    Store.upsert_subscription tx ~id ~customer_id
                      ~subscription_name ~stripe_subscription_id ~stripe_status
                      ?primary_price_id ?quantity ~currency ?trial_ends_at
                      ?current_period_start ?current_period_end
                      ~cancel_at_period_end ?ends_at ?canceled_at
                      ?latest_invoice_id ~items ~now:fetched_at ()
                  in
                  let sync_hook_res =
                    match service.hooks.on_subscription_synced with
                    | None -> Ok ()
                    | Some fn -> fn tx sub
                  in
                  match sync_hook_res with
                  | Error msg -> Error msg
                  | Ok () -> (
                      let transitioned_to_canceled =
                        prev_status <> Some Subscription.Canceled
                        && sub.stripe_status = Subscription.Canceled
                      in
                      match
                        ( transitioned_to_canceled,
                          service.hooks.on_subscription_canceled )
                      with
                      | true, Some fn -> (
                          match fn tx sub with
                          | Ok () -> Ok sub
                          | Error msg -> Error msg)
                      | _ -> Ok sub))))
      | _ -> Error "invalid_subscription_payload"

  let current_event_id_key : Ids.Event_id.t Eio.Fiber.key =
    Eio.Fiber.create_key ()

  let current_event_id () =
    try Eio.Fiber.get current_event_id_key
    with Stdlib.Effect.Unhandled _ -> None

  let is_terminal_webhook_status = function
    | Store.Processed | Store.Ignored -> true
    | Store.Pending | Store.Processing | Store.Webhook_failed -> false

  let with_locked_webhook_tx pool ~event_id f =
    Camavel_db.Tx.transaction pool (fun tx ->
        match Store.lock_webhook_event_by_id_tx tx ~id:event_id with
        | None -> Ok Ignored
        | Some locked when is_terminal_webhook_status locked.status ->
            Ok Processed
        | Some locked ->
            Eio.Fiber.with_binding current_event_id_key locked.stripe_event_id
              (fun () -> f tx))

  let mark_ignored_if_open service ~event_id =
    ignore
      (with_locked_webhook_tx service.pool ~event_id (fun tx ->
           Store.mark_webhook_ignored tx ~id:event_id
             ~now:(now_ptime service.clock);
           Ok Ignored));
    Ok Ignored

  let reconcile_checkout_event service (evt : Store.webhook_event) =
    match evt.stripe_object_id with
    | None -> mark_ignored_if_open service ~event_id:evt.id
    | Some obj_id -> (
        match Ids.Checkout_session_id.of_string obj_id with
        | Error _ -> Ok (Failed "invalid_checkout_session_id")
        | Ok stripe_session_id -> (
            match
              Client.get service.client
                ("/v1/checkout/sessions/" ^ Uri.pct_encode obj_id)
            with
            | Error api_err ->
                Error
                  ( failure_code_of_api_error api_err,
                    Client.api_error_to_string api_err )
            | Ok json -> (
                let expected_livemode = Config.livemode (config service) in
                let obj_livemode =
                  Option.value ~default:expected_livemode
                    (json_bool "livemode" json)
                in
                if obj_livemode <> expected_livemode then
                  Ok (Failed "livemode_mismatch")
                else
                  let mode_str =
                    Option.value ~default:"payment" (json_string "mode" json)
                  in
                  let status_str =
                    Option.value ~default:"open" (json_string "status" json)
                  in
                  let payment_status =
                    Option.bind
                      (json_string "payment_status" json)
                      Store.payment_status_of_string
                    |> Option.value ~default:Store.Unpaid
                  in
                  let amount_total = json_int64 "amount_total" json in
                  let currency =
                    Option.bind (json_string "currency" json) (fun s ->
                        Result.to_option (Money.Currency.of_string s))
                  in
                  let stripe_customer_id =
                    Option.bind (json_string_or_id "customer" json) (fun s ->
                        Result.to_option (Ids.Customer_id.of_string s))
                  in
                  let stripe_pi =
                    Option.bind (json_string_or_id "payment_intent" json)
                      (fun s ->
                        Result.to_option (Ids.Payment_intent_id.of_string s))
                  in
                  let stripe_sub_id =
                    Option.bind (json_string_or_id "subscription" json)
                      (fun s ->
                        Result.to_option (Ids.Subscription_id.of_string s))
                  in
                  let reservation_id_from_meta =
                    Option.bind (json_member "metadata" json) (fun m ->
                        match json_string "reservation_id" m with
                        | Some s when is_valid_uuid s -> Some s
                        | _ -> None)
                  in
                  let client_reference_id =
                    json_string "client_reference_id" json
                  in
                  let checkout_metadata =
                    match json_member "metadata" json with
                    | Some (`Assoc pairs) ->
                        List.filter_map
                          (function k, `String v -> Some (k, v) | _ -> None)
                          pairs
                    | _ -> []
                  in
                  (* Fetch subscription snapshot BEFORE opening DB tx when mode=subscription *)
                  let fetched_at = now_ptime service.clock in
                  let fetched_sub_res =
                    match stripe_sub_id with
                    | Some sid when String.equal mode_str "subscription" -> (
                        match
                          Client.get service.client
                            ~query:
                              [
                                ("expand[]", "default_payment_method");
                                ("expand[]", "latest_invoice");
                              ]
                            ("/v1/subscriptions/"
                            ^ Uri.pct_encode (Ids.Subscription_id.to_string sid)
                            )
                          |> resolve_meters service ~many:false
                        with
                        | Ok sub_json -> Ok (Some sub_json)
                        | Error err ->
                            Error
                              ( failure_code_of_api_error err,
                                Client.api_error_to_string err ))
                    | _ -> Ok None
                  in
                  match fetched_sub_res with
                  | Error err -> Error err
                  | Ok fetched_sub_json -> (
                      let now = now_ptime service.clock in
                      match
                        with_locked_webhook_tx service.pool ~event_id:evt.id
                          (fun tx ->
                            let cust_opt =
                              Option.bind stripe_customer_id (fun cid ->
                                  Store.lock_customer_by_stripe_id_tx tx cid)
                            in
                            let existing_cs =
                              match
                                Store.find_checkout_by_stripe_id_tx tx
                                  stripe_session_id
                              with
                              | Some _ as found -> found
                              | None ->
                                  Option.bind reservation_id_from_meta
                                    (Store.find_checkout_by_id_tx tx)
                            in
                            match evt.event_type with
                            | "checkout.session.expired" ->
                                Option.iter
                                  (fun (cs : Store.checkout_session) ->
                                    Store.mark_checkout_status tx ~id:cs.id
                                      ~status:Store.Expired ~now ())
                                  existing_cs;
                                Store.mark_webhook_processed tx ~id:evt.id ~now;
                                Ok Processed
                            | "checkout.session.async_payment_failed" ->
                                Option.iter
                                  (fun (cs : Store.checkout_session) ->
                                    Store.mark_checkout_status tx ~id:cs.id
                                      ~status:Store.Failed
                                      ~payment_status:Store.Payment_failed ~now
                                      ())
                                  existing_cs;
                                Store.mark_webhook_processed tx ~id:evt.id ~now;
                                Ok Processed
                            | "checkout.session.completed"
                            | "checkout.session.async_payment_succeeded" -> (
                                let verify_payment () =
                                  if String.equal mode_str "setup" then Ok ()
                                  else
                                    match payment_status with
                                    | Store.Paid | Store.No_payment_required
                                      -> (
                                        if not (String.equal mode_str "payment")
                                        then Ok ()
                                        else
                                          match existing_cs with
                                          | None -> Ok ()
                                          | Some cs ->
                                              let amt_ok =
                                                match
                                                  ( cs.expected_amount_minor,
                                                    amount_total )
                                                with
                                                | Some exp, Some actual ->
                                                    Int64.equal exp actual
                                                | Some _, None -> false
                                                | None, _ -> true
                                              in
                                              let curr_ok =
                                                match
                                                  (cs.currency, currency)
                                                with
                                                | Some exp, Some actual ->
                                                    Money.Currency.equal exp
                                                      actual
                                                | Some _, None -> false
                                                | None, _ -> true
                                              in
                                              if not amt_ok then
                                                Error "amount_mismatch"
                                              else if not curr_ok then
                                                Error "currency_mismatch"
                                              else Ok ())
                                    | _ ->
                                        if
                                          String.equal evt.event_type
                                            "checkout.session.completed"
                                          && String.equal status_str "complete"
                                        then Error "payment_not_settled"
                                        else Error "unpaid_checkout"
                                in
                                match verify_payment () with
                                | Error code ->
                                    Store.mark_webhook_failed tx ~id:evt.id
                                      ~failure_code:code ~now;
                                    Ok (Failed code)
                                | Ok () -> (
                                    let was_complete =
                                      match existing_cs with
                                      | Some cs -> cs.status = Store.Complete
                                      | None -> false
                                    in
                                    let updated_cs =
                                      match existing_cs with
                                      | Some cs ->
                                          Some
                                            (Store.mark_checkout_completed tx
                                               ~id:cs.id ~stripe_session_id
                                               ?stripe_payment_intent_id:
                                                 stripe_pi ~payment_status ~now
                                               ())
                                      | None -> None
                                    in
                                    let sub_res =
                                      match (fetched_sub_json, cust_opt) with
                                      | Some (sub_json, meters), Some cust
                                        when Option.is_none cust.anonymized_at
                                        -> (
                                          match
                                            sync_subscription_json service
                                              ~fetched_at ~meters tx
                                              ~customer_id:cust.id sub_json
                                          with
                                          | Ok _ -> Ok ()
                                          | Error code -> Error code)
                                      | _ -> Ok ()
                                    in
                                    match sub_res with
                                    | Error code ->
                                        Error ("sync_sub_failed", code)
                                    | Ok () -> (
                                        (* GDPR: paid checkout history is still
                                           recorded above for accounting, but
                                           user-facing fulfillment hooks stay
                                           suppressed once the billing customer
                                           has been anonymized. Guest checkouts
                                           without a customer are unaffected. *)
                                        let is_anonymized =
                                          let cust =
                                            match cust_opt with
                                            | Some _ -> cust_opt
                                            | None ->
                                                Option.bind
                                                  (Option.bind existing_cs
                                                     (fun
                                                       (cs :
                                                         Store.checkout_session)
                                                     -> cs.customer_id))
                                                  (Store.find_customer_by_id_tx
                                                     tx)
                                          in
                                          match cust with
                                          | Some (c : Store.customer) ->
                                              Option.is_some c.anonymized_at
                                          | None -> false
                                        in
                                        let should_fire_payment_hook =
                                          (not was_complete)
                                          && (not
                                                (String.equal mode_str "setup"))
                                          && not is_anonymized
                                        in
                                        let hook_res =
                                          match
                                            ( should_fire_payment_hook,
                                              updated_cs,
                                              service.hooks
                                                .on_checkout_payment_succeeded,
                                              service.hooks
                                                .on_unreserved_checkout_completed
                                            )
                                          with
                                          | true, Some checkout, Some fn, _ ->
                                              fn tx
                                                {
                                                  Hooks.checkout;
                                                  stripe_session_id;
                                                  stripe_customer_id;
                                                  amount_total_minor =
                                                    amount_total;
                                                  currency;
                                                  payment_status;
                                                  client_reference_id;
                                                }
                                          | true, None, _, Some fn ->
                                              let mode =
                                                Store.checkout_mode_of_string
                                                  mode_str
                                                |> Option.value
                                                     ~default:Store.Payment
                                              in
                                              fn tx
                                                {
                                                  Hooks.stripe_session_id;
                                                  stripe_customer_id;
                                                  stripe_payment_intent_id =
                                                    stripe_pi;
                                                  mode;
                                                  amount_total_minor =
                                                    amount_total;
                                                  currency;
                                                  payment_status;
                                                  client_reference_id;
                                                  metadata = checkout_metadata;
                                                }
                                          | _ -> Ok ()
                                        in
                                        match hook_res with
                                        | Error msg -> Error ("hook_failed", msg)
                                        | Ok () ->
                                            Store.mark_webhook_processed tx
                                              ~id:evt.id ~now;
                                            Ok Processed)))
                            | _ ->
                                Store.mark_webhook_ignored tx ~id:evt.id ~now;
                                Ok Ignored)
                      with
                      | Ok outcome -> Ok outcome
                      | Error err -> Error err))))

  let reconcile_subscription_event service (evt : Store.webhook_event) =
    match evt.stripe_object_id with
    | None -> mark_ignored_if_open service ~event_id:evt.id
    | Some obj_id -> (
        match Ids.Subscription_id.of_string obj_id with
        | Error _ -> Ok (Failed "invalid_subscription_id")
        | Ok _ -> (
            let fetched_at = now_ptime service.clock in
            match
              Client.get service.client
                ~query:
                  [
                    ("expand[]", "default_payment_method");
                    ("expand[]", "latest_invoice");
                  ]
                ("/v1/subscriptions/" ^ Uri.pct_encode obj_id)
              |> resolve_meters service ~many:false
            with
            | Error api_err ->
                Error
                  ( failure_code_of_api_error api_err,
                    Client.api_error_to_string api_err )
            | Ok (json, meters) -> (
                let expected_livemode = Config.livemode (config service) in
                let obj_livemode =
                  Option.value ~default:expected_livemode
                    (json_bool "livemode" json)
                in
                if obj_livemode <> expected_livemode then
                  Ok (Failed "livemode_mismatch")
                else
                  let cust_id_opt =
                    Option.bind (json_string_or_id "customer" json) (fun s ->
                        Result.to_option (Ids.Customer_id.of_string s))
                  in
                  let now = now_ptime service.clock in
                  match
                    with_locked_webhook_tx service.pool ~event_id:evt.id
                      (fun tx ->
                        match
                          Option.bind cust_id_opt
                            (Store.lock_customer_by_stripe_id_tx tx)
                        with
                        | None ->
                            Store.mark_webhook_ignored tx ~id:evt.id ~now;
                            Ok Ignored
                        | Some cust when Option.is_some cust.anonymized_at ->
                            Store.mark_webhook_ignored tx ~id:evt.id ~now;
                            Ok Ignored
                        | Some cust -> (
                            match
                              sync_subscription_json service ~fetched_at ~meters
                                tx ~customer_id:cust.id json
                            with
                            | Ok _ ->
                                Store.mark_webhook_processed tx ~id:evt.id ~now;
                                Ok Processed
                            | Error code -> Error ("sync_sub_failed", code)))
                  with
                  | Ok outcome -> Ok outcome
                  | Error err -> Error err)))

  let reconcile_customer_event service (evt : Store.webhook_event) =
    match evt.stripe_object_id with
    | None -> mark_ignored_if_open service ~event_id:evt.id
    | Some obj_id -> (
        match Ids.Customer_id.of_string obj_id with
        | Error _ -> Ok (Failed "invalid_customer_id")
        | Ok scid -> (
            match
              Client.get service.client
                ~query:
                  [ ("expand[]", "invoice_settings.default_payment_method") ]
                ("/v1/customers/" ^ Uri.pct_encode obj_id)
            with
            | Error api_err ->
                Error
                  ( failure_code_of_api_error api_err,
                    Client.api_error_to_string api_err )
            | Ok json -> (
                let expected_livemode = Config.livemode (config service) in
                let obj_livemode =
                  Option.value ~default:expected_livemode
                    (json_bool "livemode" json)
                in
                if obj_livemode <> expected_livemode then
                  Ok (Failed "livemode_mismatch")
                else
                  let tax_exempt =
                    Option.bind
                      (json_string "tax_exempt" json)
                      Store.tax_exempt_of_string
                    |> Option.value ~default:Store.None_exempt
                  in
                  let pm_obj =
                    Option.bind (json_member "invoice_settings" json) (fun is ->
                        match json_member "default_payment_method" is with
                        | Some (`Assoc _ as pm) -> Some pm
                        | _ -> None)
                  in
                  let pm_kind = Option.bind pm_obj (json_string "type") in
                  let card_obj = Option.bind pm_obj (json_member "card") in
                  let pm_brand = Option.bind card_obj (json_string "brand") in
                  let pm_last4 = Option.bind card_obj (json_string "last4") in
                  let pm_exp_month =
                    Option.bind card_obj (json_int "exp_month")
                  in
                  let pm_exp_year =
                    Option.bind card_obj (json_int "exp_year")
                  in
                  let now = now_ptime service.clock in
                  match
                    with_locked_webhook_tx service.pool ~event_id:evt.id
                      (fun tx ->
                        match Store.lock_customer_by_stripe_id_tx tx scid with
                        | None ->
                            Store.mark_webhook_ignored tx ~id:evt.id ~now;
                            Ok Ignored
                        | Some cust when Option.is_some cust.anonymized_at ->
                            Store.mark_webhook_ignored tx ~id:evt.id ~now;
                            Ok Ignored
                        | Some cust -> (
                            match
                              Billable.of_columns ~owner_kind:cust.owner_kind
                                ~owner_id:cust.owner_id
                            with
                            | Error _ ->
                                Store.mark_webhook_ignored tx ~id:evt.id ~now;
                                Ok Ignored
                            | Ok owner -> (
                                match
                                  Store.upsert_customer tx ~id:cust.id ~owner
                                    ~stripe_customer_id:scid
                                    ~livemode:obj_livemode ?pm_kind ?pm_brand
                                    ?pm_last4 ?pm_exp_month ?pm_exp_year
                                    ~tax_exempt
                                    ?trial_ends_at:cust.trial_ends_at ~now ()
                                with
                                | Ok _ ->
                                    Store.mark_webhook_processed tx ~id:evt.id
                                      ~now;
                                    Ok Processed
                                | Error `Customer_anonymized ->
                                    Store.mark_webhook_ignored tx ~id:evt.id
                                      ~now;
                                    Ok Ignored)))
                  with
                  | Ok outcome -> Ok outcome
                  | Error err -> Error err)))

  let invoice_tax_minor json =
    match json_int64 "tax" json with
    | Some n -> n
    | None ->
        let total_taxes = json_list "total_taxes" json in
        List.fold_left
          (fun acc item ->
            match json_int64 "amount" item with
            | Some amt -> Int64.add acc amt
            | None -> acc)
          0L total_taxes

  let invoice_subscription_id json =
    match json_string_or_id "subscription" json with
    | Some s -> Result.to_option (Ids.Subscription_id.of_string s)
    | None ->
        Option.bind (json_member "parent" json) (fun parent ->
            Option.bind (json_member "subscription_details" parent) (fun sd ->
                Option.bind (json_string_or_id "subscription" sd) (fun s ->
                    Result.to_option (Ids.Subscription_id.of_string s))))

  let parse_invoice_json service json =
    let expected_livemode = Config.livemode (config service) in
    let obj_livemode =
      Option.value ~default:expected_livemode (json_bool "livemode" json)
    in
    if obj_livemode <> expected_livemode then Error "livemode_mismatch"
    else
      let inv_id_opt =
        Option.bind (json_string "id" json) (fun s ->
            Result.to_option (Ids.Invoice_id.of_string s))
      in
      let cust_id_opt =
        Option.bind (json_string_or_id "customer" json) (fun s ->
            Result.to_option (Ids.Customer_id.of_string s))
      in
      let status_opt =
        Option.bind (json_string "status" json) Store.invoice_status_of_string
      in
      let currency_opt =
        Option.bind (json_string "currency" json) (fun s ->
            Result.to_option (Money.Currency.of_string s))
      in
      match (inv_id_opt, cust_id_opt, status_opt, currency_opt) with
      | Some stripe_invoice_id, Some scid, Some status, Some currency ->
          let subtotal_minor =
            Option.value ~default:0L (json_int64 "subtotal" json)
          in
          let tax_minor = invoice_tax_minor json in
          let total_minor =
            Option.value ~default:0L (json_int64 "total" json)
          in
          let amount_due_minor =
            Option.value ~default:0L (json_int64 "amount_due" json)
          in
          let amount_paid_minor =
            Option.value ~default:0L (json_int64 "amount_paid" json)
          in
          let number = json_string "number" json in
          let stripe_payment_intent_id =
            Option.bind (json_string_or_id "payment_intent" json) (fun s ->
                Result.to_option (Ids.Payment_intent_id.of_string s))
          in
          let stripe_sub_id = invoice_subscription_id json in
          let period_start = json_ptime "period_start" json in
          let period_end = json_ptime "period_end" json in
          let due_at = json_ptime "due_date" json in
          let paid_at =
            Option.bind
              (json_member "status_transitions" json)
              (json_ptime "paid_at")
          in
          let now = now_ptime service.clock in
          let created_at =
            Option.value ~default:now (json_ptime "created" json)
          in
          Ok
            ( stripe_invoice_id,
              scid,
              status,
              currency,
              subtotal_minor,
              tax_minor,
              total_minor,
              amount_due_minor,
              amount_paid_minor,
              number,
              stripe_payment_intent_id,
              stripe_sub_id,
              period_start,
              period_end,
              due_at,
              paid_at,
              created_at )
      | _ -> Error "invalid_invoice_payload"

  let sync_invoice_json_tx service tx ~customer_id json =
    match parse_invoice_json service json with
    | Error code -> Error code
    | Ok
        ( stripe_invoice_id,
          _scid,
          status,
          currency,
          subtotal_minor,
          tax_minor,
          total_minor,
          amount_due_minor,
          amount_paid_minor,
          number,
          stripe_payment_intent_id,
          stripe_sub_id,
          period_start,
          period_end,
          due_at,
          paid_at,
          created_at ) ->
        let prev_inv =
          Store.find_invoice_by_stripe_id_tx tx stripe_invoice_id
        in
        let sub_opt =
          Option.bind stripe_sub_id (Store.find_subscription_by_stripe_id_tx tx)
        in
        let subscription_id =
          Option.map (fun (s : Subscription.t) -> s.id) sub_opt
        in
        let id = Camavel.Uuid_v7.generate_string ~clock:service.clock () in
        let inv =
          Store.upsert_invoice tx ~id ~customer_id ?subscription_id
            ~stripe_invoice_id ?stripe_payment_intent_id ?number ~status
            ~currency ~subtotal_minor ~tax_minor ~total_minor ~amount_due_minor
            ~amount_paid_minor ?period_start ?period_end ?due_at ?paid_at
            ~created_at ()
        in
        Ok (inv, prev_inv, sub_opt)

  let reconcile_invoice_event service (evt : Store.webhook_event) =
    match evt.stripe_object_id with
    | None -> mark_ignored_if_open service ~event_id:evt.id
    | Some obj_id -> (
        match Ids.Invoice_id.of_string obj_id with
        | Error _ -> Ok (Failed "invalid_invoice_id")
        | Ok _ -> (
            match
              Client.get service.client ("/v1/invoices/" ^ Uri.pct_encode obj_id)
            with
            | Error api_err ->
                Error
                  ( failure_code_of_api_error api_err,
                    Client.api_error_to_string api_err )
            | Ok json -> (
                match parse_invoice_json service json with
                | Error code -> Ok (Failed code)
                | Ok
                    ( _stripe_invoice_id,
                      scid,
                      _status,
                      _currency,
                      _subtotal_minor,
                      _tax_minor,
                      _total_minor,
                      _amount_due_minor,
                      _amount_paid_minor,
                      _number,
                      _stripe_payment_intent_id,
                      _stripe_sub_id,
                      _period_start,
                      _period_end,
                      _due_at,
                      _paid_at,
                      _created_at ) -> (
                    let now = now_ptime service.clock in
                    match
                      with_locked_webhook_tx service.pool ~event_id:evt.id
                        (fun tx ->
                          match Store.lock_customer_by_stripe_id_tx tx scid with
                          | None ->
                              Store.mark_webhook_ignored tx ~id:evt.id ~now;
                              Ok Ignored
                          | Some cust -> (
                              match
                                sync_invoice_json_tx service tx
                                  ~customer_id:cust.id json
                              with
                              | Error code ->
                                  Store.mark_webhook_failed tx ~id:evt.id
                                    ~failure_code:code ~now;
                                  Ok (Failed code)
                              | Ok (inv, prev_inv_opt, sub_opt) -> (
                                  let prev_status =
                                    Option.map
                                      (fun (p : Store.invoice) -> p.status)
                                      prev_inv_opt
                                  in
                                  let is_anonymized =
                                    Option.is_some cust.anonymized_at
                                  in
                                  let run_opt fn_opt =
                                    match fn_opt with
                                    | None -> Ok ()
                                    | Some fn -> fn tx inv
                                  in
                                  (* Every invoice event reconciles against the
                                     authoritative Stripe object, so whichever event
                                     first observes the transition into [paid] (for
                                     example a delayed [invoice.finalized] or
                                     [invoice.payment_failed] processed after the
                                     payment settled) must fire [on_invoice_paid];
                                     otherwise the later [invoice.paid] delivery sees
                                     [prev_status = paid] and the hook is lost. *)
                                  let paid_hooks () =
                                    if
                                      inv.status = Store.Invoice_paid
                                      && prev_status <> Some Store.Invoice_paid
                                    then
                                      match
                                        run_opt service.hooks.on_invoice_paid
                                      with
                                      | Error _ as err -> err
                                      | Ok () ->
                                          let was_recovery =
                                            prev_status
                                            = Some Store.Uncollectible
                                            || (match sub_opt with
                                              | Some (s : Subscription.t) ->
                                                  s.stripe_status
                                                  = Subscription.Past_due
                                                  || s.stripe_status
                                                     = Subscription.Incomplete
                                                  || s.stripe_status
                                                     = Subscription.Unpaid
                                              | None -> false)
                                            || Store
                                               .has_prior_dunning_webhook_for_invoice_tx
                                                 tx inv.stripe_invoice_id
                                          in
                                          if was_recovery then
                                            run_opt
                                              service.hooks.on_payment_recovered
                                          else Ok ()
                                    else Ok ()
                                  in
                                  let sub_is_terminal =
                                    match sub_opt with
                                    | Some (s : Subscription.t) ->
                                        s.stripe_status = Subscription.Canceled
                                        || s.stripe_status
                                           = Subscription.Incomplete_expired
                                    | None -> false
                                  in
                                  let unsettled =
                                    prev_status <> Some Store.Invoice_paid
                                    && prev_status <> Some Store.Void
                                  in
                                  let dunning_hooks () =
                                    match evt.event_type with
                                    | "invoice.payment_failed" ->
                                        let valid_dunning =
                                          (not sub_is_terminal)
                                          && (inv.status = Store.Invoice_open
                                             || inv.status = Store.Uncollectible
                                             )
                                          && Int64.compare inv.amount_due_minor
                                               0L
                                             > 0
                                          && unsettled
                                        in
                                        if valid_dunning then
                                          run_opt
                                            service.hooks.on_payment_failed
                                        else Ok ()
                                    | "invoice.payment_action_required" ->
                                        let valid_sca =
                                          (not sub_is_terminal)
                                          && inv.status = Store.Invoice_open
                                          && Int64.compare inv.amount_due_minor
                                               0L
                                             > 0
                                          && unsettled
                                        in
                                        if valid_sca then
                                          run_opt
                                            service.hooks
                                              .on_payment_action_required
                                        else Ok ()
                                    | _ -> Ok ()
                                  in
                                  let hook_res =
                                    if is_anonymized then Ok ()
                                    else
                                      match paid_hooks () with
                                      | Error _ as err -> err
                                      | Ok () -> dunning_hooks ()
                                  in
                                  match hook_res with
                                  | Error msg -> Error ("hook_failed", msg)
                                  | Ok () ->
                                      Store.mark_webhook_processed tx ~id:evt.id
                                        ~now;
                                      Ok Processed)))
                    with
                    | Ok outcome -> Ok outcome
                    | Error err -> Error err))))

  let reconcile_event service (evt : Store.webhook_event) =
    let claimed =
      match
        Camavel_db.Tx.transaction service.pool (fun tx ->
            Ok (Store.mark_webhook_processing tx ~id:evt.id))
      with
      | Ok b -> b
      | Error () -> false
    in
    if not claimed then Ok Processed
    else
      let result =
        match evt.event_type with
        | "checkout.session.completed"
        | "checkout.session.async_payment_succeeded"
        | "checkout.session.async_payment_failed" | "checkout.session.expired"
          ->
            reconcile_checkout_event service evt
        | "customer.subscription.created" | "customer.subscription.updated"
        | "customer.subscription.deleted" | "customer.subscription.paused"
        | "customer.subscription.resumed" ->
            reconcile_subscription_event service evt
        | "customer.updated" -> reconcile_customer_event service evt
        | "invoice.finalized" | "invoice.paid" | "invoice.payment_failed"
        | "invoice.payment_action_required" | "invoice.voided"
        | "invoice.marked_uncollectible" ->
            reconcile_invoice_event service evt
        | _ -> (
            match service.hooks.on_unhandled_webhook_event with
            | None ->
                ignore
                  (with_locked_webhook_tx service.pool ~event_id:evt.id
                     (fun tx ->
                       Store.mark_webhook_ignored tx ~id:evt.id
                         ~now:(now_ptime service.clock);
                       Ok Ignored));
                Ok Ignored
            | Some fn ->
                let now = now_ptime service.clock in
                with_locked_webhook_tx service.pool ~event_id:evt.id (fun tx ->
                    match fn tx evt with
                    | Ok `Handled ->
                        Store.mark_webhook_processed tx ~id:evt.id ~now;
                        Ok Processed
                    | Ok `Ignored ->
                        Store.mark_webhook_ignored tx ~id:evt.id ~now;
                        Ok Ignored
                    | Error msg -> Error ("hook_failed", msg)))
      in
      match result with
      | Ok (Failed code) ->
          ignore
            (Camavel_db.Tx.transaction service.pool (fun tx ->
                 Store.mark_webhook_failed tx ~id:evt.id ~failure_code:code
                   ~now:(now_ptime service.clock);
                 Ok ()));
          Ok (Failed code)
      | Ok outcome -> Ok outcome
      | Error (failure_code, msg) ->
          ignore
            (Camavel_db.Tx.transaction service.pool (fun tx ->
                 Store.mark_webhook_failed tx ~id:evt.id ~failure_code
                   ~now:(now_ptime service.clock);
                 Ok ()));
          Error msg

  let reconcile_event_by_stripe_id service event_id =
    match Store.find_webhook_event_by_stripe_id service.pool event_id with
    | None -> Error "webhook_event_not_found"
    | Some evt -> reconcile_event service evt

  type customer_reconcile_report = {
    stripe_customer_id : Ids.Customer_id.t;
    livemode : bool;
    subscriptions_updated : int;
    items_synced : int;
    invoices_synced : int;
    active_status : Subscription.status option;
    current_period_end : Ptime.t option;
  }

  type reconcile_customer_error =
    | Customer_not_found
    | Customer_anonymized
    | Stripe_api of Client.api_error
    | Decode_failed of string

  let reconcile_customer_error_to_string = function
    | Customer_not_found -> "No active billing customer found"
    | Customer_anonymized -> "Cannot reconcile an anonymized billing customer"
    | Stripe_api err -> Client.api_error_to_string err
    | Decode_failed msg -> "Failed to decode Stripe reconciliation data: " ^ msg

  let pp_reconcile_customer_error fmt err =
    Format.pp_print_string fmt (reconcile_customer_error_to_string err)

  let reconcile_customer_record service ~(cust : Store.customer)
      ?(invoice_limit = 50) () =
    if Option.is_some cust.anonymized_at then Error Customer_anonymized
    else
      let invoice_limit = max 1 (min 100 invoice_limit) in
      let scid = cust.stripe_customer_id in
      let scid_s = Ids.Customer_id.to_string scid in
      let expected_livemode = Config.livemode (config service) in
      match
        Client.get service.client
          ~query:[ ("expand[]", "invoice_settings.default_payment_method") ]
          ("/v1/customers/" ^ Uri.pct_encode scid_s)
      with
      | Error err -> Error (Stripe_api err)
      | Ok cust_json -> (
          let cust_livemode =
            Option.value ~default:expected_livemode
              (json_bool "livemode" cust_json)
          in
          if cust_livemode <> expected_livemode then
            Error (Decode_failed "livemode_mismatch")
          else
            let fetched_at = now_ptime service.clock in
            match
              Client.get service.client
                ~query:
                  [
                    ("customer", scid_s);
                    ("status", "all");
                    ("limit", "100");
                    ("expand[]", "data.default_payment_method");
                    ("expand[]", "data.latest_invoice");
                  ]
                "/v1/subscriptions"
              |> resolve_meters service ~many:true
            with
            | Error err -> Error (Stripe_api err)
            | Ok (subs_list_json, meters) -> (
                match
                  Client.get service.client
                    ~query:
                      [
                        ("customer", scid_s);
                        ("limit", string_of_int invoice_limit);
                      ]
                    "/v1/invoices"
                with
                | Error err -> Error (Stripe_api err)
                | Ok invs_list_json ->
                    let subs_json = json_list "data" subs_list_json in
                    let invs_json = json_list "data" invs_list_json in
                    let tax_exempt =
                      Option.bind
                        (json_string "tax_exempt" cust_json)
                        Store.tax_exempt_of_string
                      |> Option.value ~default:cust.tax_exempt
                    in
                    let pm_obj =
                      Option.bind (json_member "invoice_settings" cust_json)
                        (fun is ->
                          match json_member "default_payment_method" is with
                          | Some (`Assoc _ as pm) -> Some pm
                          | _ -> None)
                    in
                    let pm_kind, pm_brand, pm_last4, pm_exp_month, pm_exp_year =
                      match pm_obj with
                      | Some pm -> extract_pm_summary_from_pm_obj pm
                      | None ->
                          ( cust.pm_kind,
                            cust.pm_brand,
                            cust.pm_last4,
                            cust.pm_exp_month,
                            cust.pm_exp_year )
                    in
                    let now = now_ptime service.clock in
                    Camavel_db.Tx.transaction service.pool (fun tx ->
                        match Store.lock_customer_by_stripe_id_tx tx scid with
                        | None -> Error Customer_not_found
                        | Some locked when Option.is_some locked.anonymized_at
                          ->
                            Error Customer_anonymized
                        | Some locked -> (
                            match
                              Billable.of_columns ~owner_kind:locked.owner_kind
                                ~owner_id:locked.owner_id
                            with
                            | Error msg -> Error (Decode_failed msg)
                            | Ok owner -> (
                                match
                                  Store.upsert_customer tx ~id:locked.id ~owner
                                    ~stripe_customer_id:scid
                                    ~livemode:cust_livemode ?pm_kind ?pm_brand
                                    ?pm_last4 ?pm_exp_month ?pm_exp_year
                                    ~tax_exempt
                                    ?trial_ends_at:locked.trial_ends_at ~now ()
                                with
                                | Error `Customer_anonymized ->
                                    Error Customer_anonymized
                                | Ok _ -> (
                                    let rec sync_subs acc = function
                                      | [] -> Ok (List.rev acc)
                                      | sub_json :: rest -> (
                                          let owner_ok =
                                            match
                                              Option.bind
                                                (json_string_or_id "customer"
                                                   sub_json) (fun s ->
                                                  Result.to_option
                                                    (Ids.Customer_id.of_string s))
                                            with
                                            | None -> true
                                            | Some cid ->
                                                Ids.Customer_id.equal cid scid
                                          in
                                          if not owner_ok then
                                            Error
                                              (Decode_failed
                                                 "subscription_customer_mismatch")
                                          else
                                            match
                                              sync_subscription_json service
                                                ~fetched_at ~meters tx
                                                ~customer_id:locked.id sub_json
                                            with
                                            | Ok sub ->
                                                sync_subs (sub :: acc) rest
                                            | Error msg ->
                                                Error (Decode_failed msg))
                                    in
                                    match sync_subs [] subs_json with
                                    | Error _ as err -> err
                                    | Ok synced_subs -> (
                                        let rec sync_invs count = function
                                          | [] -> Ok count
                                          | inv_json :: rest -> (
                                              match
                                                parse_invoice_json service
                                                  inv_json
                                              with
                                              | Error msg ->
                                                  Error (Decode_failed msg)
                                              | Ok
                                                  ( _,
                                                    inv_scid,
                                                    _,
                                                    _,
                                                    _,
                                                    _,
                                                    _,
                                                    _,
                                                    _,
                                                    _,
                                                    _,
                                                    _,
                                                    _,
                                                    _,
                                                    _,
                                                    _,
                                                    _ ) -> (
                                                  if
                                                    not
                                                      (Ids.Customer_id.equal
                                                         inv_scid scid)
                                                  then
                                                    Error
                                                      (Decode_failed
                                                         "invoice_customer_mismatch")
                                                  else
                                                    match
                                                      sync_invoice_json_tx
                                                        service tx
                                                        ~customer_id:locked.id
                                                        inv_json
                                                    with
                                                    | Ok _ ->
                                                        sync_invs (count + 1)
                                                          rest
                                                    | Error msg ->
                                                        Error
                                                          (Decode_failed msg)))
                                        in
                                        match sync_invs 0 invs_json with
                                        | Error _ as err -> err
                                        | Ok invoices_synced ->
                                            let items_synced =
                                              List.fold_left
                                                (fun n (s : Subscription.t) ->
                                                  n + List.length s.items)
                                                0 synced_subs
                                            in
                                            let primary =
                                              let non_terminal =
                                                List.filter
                                                  (fun (s : Subscription.t) ->
                                                    s.stripe_status
                                                    <> Subscription.Canceled
                                                    && s.stripe_status
                                                       <> Subscription
                                                          .Incomplete_expired)
                                                  synced_subs
                                              in
                                              match
                                                List.find_opt
                                                  (fun (s : Subscription.t) ->
                                                    String.equal
                                                      s.subscription_name
                                                      Subscription.default_name)
                                                  non_terminal
                                              with
                                              | Some s -> Some s
                                              | None -> (
                                                  match non_terminal with
                                                  | first :: _ -> Some first
                                                  | [] ->
                                                      List.nth_opt synced_subs 0
                                                  )
                                            in
                                            Ok
                                              {
                                                stripe_customer_id = scid;
                                                livemode = cust_livemode;
                                                subscriptions_updated =
                                                  List.length synced_subs;
                                                items_synced;
                                                invoices_synced;
                                                active_status =
                                                  Option.map
                                                    (fun (s : Subscription.t) ->
                                                      s.stripe_status)
                                                    primary;
                                                current_period_end =
                                                  Option.bind primary
                                                    (fun (s : Subscription.t) ->
                                                      s.current_period_end);
                                              })))))))

  let reconcile_customer service ~owner ?invoice_limit () =
    match Store.find_customer_by_owner service.pool owner with
    | None -> Error Customer_not_found
    | Some cust -> reconcile_customer_record service ~cust ?invoice_limit ()

  let reconcile_customer_by_stripe_id service ~stripe_customer_id ?invoice_limit
      () =
    match Store.find_customer_by_stripe_id service.pool stripe_customer_id with
    | None -> Error Customer_not_found
    | Some cust -> reconcile_customer_record service ~cust ?invoice_limit ()
end

(* === Multi-Item Subscription Mutations & Lifecycle === *)

module Subscriptions = struct
  type proration_behavior = Create_prorations | Always_invoice | No_proration

  let proration_behavior_to_string = function
    | Create_prorations -> "create_prorations"
    | Always_invoice -> "always_invoice"
    | No_proration -> "none"

  let equal_proration_behavior a b = a = b

  let pp_proration_behavior fmt v =
    Format.pp_print_string fmt (proration_behavior_to_string v)

  type payment_behavior =
    | Allow_incomplete
    | Default_incomplete
    | Error_if_incomplete
    | Pending_if_incomplete

  let payment_behavior_to_string = function
    | Allow_incomplete -> "allow_incomplete"
    | Default_incomplete -> "default_incomplete"
    | Error_if_incomplete -> "error_if_incomplete"
    | Pending_if_incomplete -> "pending_if_incomplete"

  let equal_payment_behavior a b = a = b

  let pp_payment_behavior fmt v =
    Format.pp_print_string fmt (payment_behavior_to_string v)

  type billing_cycle_anchor = Unchanged | Now

  let billing_cycle_anchor_to_string = function
    | Unchanged -> "unchanged"
    | Now -> "now"

  let equal_billing_cycle_anchor a b = a = b

  let pp_billing_cycle_anchor fmt v =
    Format.pp_print_string fmt (billing_cycle_anchor_to_string v)

  type trial_end = Keep_trial | End_now | Until of Ptime.t

  type item_mutation =
    | Add_price of { price : Ids.Price_id.t; quantity : int option }
    | Update_item of {
        item_id : Ids.Subscription_item_id.t;
        price : Ids.Price_id.t option;
        quantity : int option;
      }
    | Remove_item of {
        item_id : Ids.Subscription_item_id.t;
        clear_usage : bool;
      }

  type error =
    | Invalid_input of string
    | Not_found
    | Owner_mismatch
    | Customer_anonymized
    | Not_on_grace_period
    | Already_canceled
    | Stripe_api of Client.api_error

  let error_to_string = function
    | Invalid_input msg -> "Invalid subscription mutation: " ^ msg
    | Not_found -> "Subscription not found"
    | Owner_mismatch -> "Subscription does not belong to billable owner"
    | Customer_anonymized ->
        "Cannot mutate subscription for an anonymized billing customer"
    | Not_on_grace_period ->
        "Subscription is not in an active cancellation grace period"
    | Already_canceled -> "Subscription is already canceled"
    | Stripe_api err -> Client.api_error_to_string err

  let pp_error fmt err = Format.pp_print_string fmt (error_to_string err)

  let load_owned_subscription service ~owner ~subscription_id =
    Camavel_db.Tx.transaction service.pool (fun tx ->
        let active_cust = Store.lock_customer_by_owner_tx tx owner in
        match Store.find_subscription_by_stripe_id_tx tx subscription_id with
        | None -> Error Not_found
        | Some sub -> (
            match active_cust with
            | Some cust when String.equal cust.id sub.customer_id ->
                Ok (cust, sub)
            | Some _ -> Error Owner_mismatch
            | None -> (
                match Store.find_customer_by_id_tx tx sub.customer_id with
                | Some sub_cust when Option.is_some sub_cust.anonymized_at ->
                    Error Customer_anonymized
                | _ -> Error Owner_mismatch)))

  let ensure_mutable (sub : Subscription.t) =
    match sub.stripe_status with
    | Subscription.Canceled -> Error Already_canceled
    | Subscription.Incomplete_expired ->
        Error
          (Invalid_input
             "Cannot mutate a subscription in incomplete_expired status")
    | _ -> Ok ()

  let persist_subscription_response service ~fetched_at ~meters
      ~(cust : Store.customer) json =
    let expected_livemode = Config.livemode (config service) in
    let obj_livemode =
      Option.value ~default:expected_livemode (json_bool "livemode" json)
    in
    if obj_livemode <> expected_livemode then
      Error
        (Stripe_api
           (Client.Decode_error "Stripe subscription response livemode mismatch"))
    else
      let resp_cust_ok =
        match
          Option.bind (json_string_or_id "customer" json) (fun s ->
              Result.to_option (Ids.Customer_id.of_string s))
        with
        | None -> true
        | Some cid -> Ids.Customer_id.equal cid cust.stripe_customer_id
      in
      if not resp_cust_ok then Error Owner_mismatch
      else
        Camavel_db.Tx.transaction service.pool (fun tx ->
            match
              Store.lock_customer_by_stripe_id_tx tx cust.stripe_customer_id
            with
            | None -> Error Not_found
            | Some locked when Option.is_some locked.anonymized_at ->
                Error Customer_anonymized
            | Some locked -> (
                match
                  Reconcile.sync_subscription_json service ~fetched_at ~meters
                    tx ~customer_id:locked.id json
                with
                | Ok sub -> Ok sub
                | Error msg -> Error (Stripe_api (Client.Decode_error msg))))

  let encode_item_mutations ~(sub : Subscription.t) mutations =
    if mutations = [] then
      Error (Invalid_input "At least one item mutation is required")
    else
      let rec loop idx acc = function
        | [] -> Ok (List.rev acc)
        | Add_price { price; quantity } :: rest -> (
            match quantity with
            | Some q when q <= 0 ->
                Error (Invalid_input "Added item quantity must be positive")
            | _ ->
                let base =
                  [
                    ( Printf.sprintf "items[%d][price]" idx,
                      Ids.Price_id.to_string price );
                  ]
                  @
                  match quantity with
                  | Some q ->
                      [
                        ( Printf.sprintf "items[%d][quantity]" idx,
                          string_of_int q );
                      ]
                  | None -> []
                in
                loop (idx + 1) (List.rev_append base acc) rest)
        | Update_item { item_id; price; quantity } :: rest -> (
            if Option.is_none price && Option.is_none quantity then
              Error
                (Invalid_input
                   "Update_item requires at least one of price or quantity")
            else if
              sub.items <> []
              && Option.is_none (Subscription.find_item_by_id item_id sub)
            then
              Error
                (Invalid_input
                   ("Subscription item "
                   ^ Ids.Subscription_item_id.to_string item_id
                   ^ " does not belong to this subscription"))
            else
              match quantity with
              | Some q when q <= 0 ->
                  Error (Invalid_input "Item quantity must be positive")
              | _ ->
                  let base =
                    [
                      ( Printf.sprintf "items[%d][id]" idx,
                        Ids.Subscription_item_id.to_string item_id );
                    ]
                    @ (match price with
                      | Some p ->
                          [
                            ( Printf.sprintf "items[%d][price]" idx,
                              Ids.Price_id.to_string p );
                          ]
                      | None -> [])
                    @
                    match quantity with
                    | Some q ->
                        [
                          ( Printf.sprintf "items[%d][quantity]" idx,
                            string_of_int q );
                        ]
                    | None -> []
                  in
                  loop (idx + 1) (List.rev_append base acc) rest)
        | Remove_item { item_id; clear_usage } :: rest ->
            if
              sub.items <> []
              && Option.is_none (Subscription.find_item_by_id item_id sub)
            then
              Error
                (Invalid_input
                   ("Subscription item "
                   ^ Ids.Subscription_item_id.to_string item_id
                   ^ " does not belong to this subscription"))
            else
              let base =
                [
                  ( Printf.sprintf "items[%d][id]" idx,
                    Ids.Subscription_item_id.to_string item_id );
                  (Printf.sprintf "items[%d][deleted]" idx, "true");
                ]
                @
                if clear_usage then
                  [ (Printf.sprintf "items[%d][clear_usage]" idx, "true") ]
                else []
              in
              loop (idx + 1) (List.rev_append base acc) rest
      in
      loop 0 [] mutations

  let encode_billing_cycle_anchor = function
    | Unchanged -> []
    | Now -> [ ("billing_cycle_anchor[type]", "now") ]

  let encode_trial_end ~now = function
    | Keep_trial -> Ok []
    | End_now -> Ok [ ("trial_end", "now") ]
    | Until ts ->
        if Ptime.compare ts now <= 0 then
          Error (Invalid_input "trial_end timestamp must be in the future")
        else Ok [ ("trial_end", Int64.to_string (ptime_to_unix_s ts)) ]

  let subscription_path subscription_id =
    "/v1/subscriptions/"
    ^ Uri.pct_encode (Ids.Subscription_id.to_string subscription_id)

  let expand_fields =
    [ ("expand[]", "latest_invoice"); ("expand[]", "default_payment_method") ]

  let sync service ~owner ~subscription_id =
    match load_owned_subscription service ~owner ~subscription_id with
    | Error e -> Error e
    | Ok (cust, _sub) -> (
        let fetched_at = now_ptime service.clock in
        match
          Client.get service.client ~query:expand_fields
            (subscription_path subscription_id)
          |> resolve_meters service ~many:false
        with
        | Error err -> Error (Stripe_api err)
        | Ok (json, meters) ->
            persist_subscription_response service ~fetched_at ~meters ~cust json
        )

  let mutate_items service ~owner ~subscription_id ~mutations
      ?(proration_behavior = Create_prorations)
      ?(payment_behavior = Pending_if_incomplete)
      ?(billing_cycle_anchor = Unchanged) ?(trial_end = Keep_trial)
      ?idempotency_key () =
    match load_owned_subscription service ~owner ~subscription_id with
    | Error e -> Error e
    | Ok (cust, sub) -> (
        match ensure_mutable sub with
        | Error e -> Error e
        | Ok () -> (
            let now = now_ptime service.clock in
            match
              ( encode_item_mutations ~sub mutations,
                encode_trial_end ~now trial_end )
            with
            | Error e, _ | _, Error e -> Error e
            | Ok item_fields, Ok trial_fields -> (
                let fields =
                  item_fields
                  @ [
                      ( "proration_behavior",
                        proration_behavior_to_string proration_behavior );
                      ( "payment_behavior",
                        payment_behavior_to_string payment_behavior );
                    ]
                  @ encode_billing_cycle_anchor billing_cycle_anchor
                  @ trial_fields @ expand_fields
                in
                let idem =
                  match idempotency_key with
                  | Some k -> k
                  | None ->
                      derive_idempotency_key ~clock:service.clock
                        ~scope:"sub_mutate"
                        ~parts:[ Ids.Subscription_id.to_string subscription_id ]
                in
                let fetched_at = now_ptime service.clock in
                match
                  Client.post_form service.client ~idempotency_key:idem
                    (subscription_path subscription_id)
                    fields
                  |> resolve_meters ~after_write:true service ~many:false
                with
                | Error err -> Error (Stripe_api err)
                | Ok (json, meters) ->
                    persist_subscription_response service ~fetched_at ~meters
                      ~cust json)))

  let resolve_target_item ~(sub : Subscription.t) ?item_id ?price () =
    match item_id with
    | Some id -> (
        match Subscription.find_item_by_id id sub with
        | Some item -> Ok item
        | None ->
            Error
              (Invalid_input
                 ("Subscription item "
                 ^ Ids.Subscription_item_id.to_string id
                 ^ " not found on subscription")))
    | None -> (
        match price with
        | Some p -> (
            match Subscription.find_item_by_price p sub with
            | Some item -> Ok item
            | None ->
                Error
                  (Invalid_input
                     ("Price " ^ Ids.Price_id.to_string p
                    ^ " not found on subscription")))
        | None -> (
            match sub.items with
            | [ single ] -> Ok single
            | [] ->
                Error
                  (Invalid_input
                     "Subscription has no synced items; specify item_id or \
                      sync first")
            | _ ->
                Error
                  (Invalid_input
                     "Multi-item subscription requires explicit item_id or \
                      price")))

  let swap service ~owner ~subscription_id ?item_id ~price ?quantity
      ?(proration_behavior = Create_prorations)
      ?(payment_behavior = Pending_if_incomplete)
      ?(billing_cycle_anchor = Unchanged) ?(trial_end = Keep_trial)
      ?idempotency_key () =
    match load_owned_subscription service ~owner ~subscription_id with
    | Error e -> Error e
    | Ok (_cust, sub) -> (
        match ensure_mutable sub with
        | Error e -> Error e
        | Ok () -> (
            match resolve_target_item ~sub ?item_id () with
            | Error e -> Error e
            | Ok target ->
                mutate_items service ~owner ~subscription_id
                  ~mutations:
                    [
                      Update_item
                        {
                          item_id = target.stripe_item_id;
                          price = Some price;
                          quantity;
                        };
                    ]
                  ~proration_behavior ~payment_behavior ~billing_cycle_anchor
                  ~trial_end ?idempotency_key ()))

  let swap_and_invoice service ~owner ~subscription_id ?item_id ~price ?quantity
      ?(billing_cycle_anchor = Unchanged) ?(trial_end = Keep_trial)
      ?idempotency_key () =
    swap service ~owner ~subscription_id ?item_id ~price ?quantity
      ~proration_behavior:Always_invoice ~payment_behavior:Error_if_incomplete
      ~billing_cycle_anchor ~trial_end ?idempotency_key ()

  let add_price service ~owner ~subscription_id ~price ?quantity
      ?(proration_behavior = Create_prorations)
      ?(payment_behavior = Pending_if_incomplete) ?idempotency_key () =
    mutate_items service ~owner ~subscription_id
      ~mutations:[ Add_price { price; quantity } ]
      ~proration_behavior ~payment_behavior ?idempotency_key ()

  let remove_item service ~owner ~subscription_id ~item_id
      ?(clear_usage = false) ?(proration_behavior = Create_prorations)
      ?(payment_behavior = Pending_if_incomplete) ?idempotency_key () =
    mutate_items service ~owner ~subscription_id
      ~mutations:[ Remove_item { item_id; clear_usage } ]
      ~proration_behavior ~payment_behavior ?idempotency_key ()

  let update_quantity service ~owner ~subscription_id ?item_id ?price ~quantity
      ?(proration_behavior = Create_prorations)
      ?(payment_behavior = Pending_if_incomplete) ?idempotency_key () =
    if quantity <= 0 then
      Error (Invalid_input "Subscription quantity must be positive")
    else
      match load_owned_subscription service ~owner ~subscription_id with
      | Error e -> Error e
      | Ok (_cust, sub) -> (
          match ensure_mutable sub with
          | Error e -> Error e
          | Ok () -> (
              match resolve_target_item ~sub ?item_id ?price () with
              | Error e -> Error e
              | Ok target ->
                  if target.billing_scheme = Subscription.Metered then
                    Error
                      (Invalid_input
                         "Cannot update licensed quantity on a metered \
                          subscription item")
                  else
                    mutate_items service ~owner ~subscription_id
                      ~mutations:
                        [
                          Update_item
                            {
                              item_id = target.stripe_item_id;
                              price = None;
                              quantity = Some quantity;
                            };
                        ]
                      ~proration_behavior ~payment_behavior ?idempotency_key ())
          )

  let adjust_quantity ~direction service ~owner ~subscription_id ?item_id ?price
      ?(by = 1) ?proration_behavior ?payment_behavior ?idempotency_key () =
    if by <= 0 then
      Error (Invalid_input "Quantity delta must be strictly positive")
    else
      match load_owned_subscription service ~owner ~subscription_id with
      | Error e -> Error e
      | Ok (_cust, sub) -> (
          match ensure_mutable sub with
          | Error e -> Error e
          | Ok () -> (
              match resolve_target_item ~sub ?item_id ?price () with
              | Error e -> Error e
              | Ok target ->
                  let current = Option.value ~default:1 target.quantity in
                  let next_qty =
                    match direction with
                    | `Inc -> current + by
                    | `Dec -> current - by
                  in
                  if next_qty <= 0 then
                    Error
                      (Invalid_input
                         "Resulting subscription quantity must be at least 1")
                  else
                    update_quantity service ~owner ~subscription_id
                      ~item_id:target.stripe_item_id ~quantity:next_qty
                      ?proration_behavior ?payment_behavior ?idempotency_key ())
          )

  let increment_quantity = adjust_quantity ~direction:`Inc
  let decrement_quantity = adjust_quantity ~direction:`Dec

  let cancel service ~owner ~subscription_id ?idempotency_key () =
    match load_owned_subscription service ~owner ~subscription_id with
    | Error e -> Error e
    | Ok (cust, sub) -> (
        match ensure_mutable sub with
        | Error e -> Error e
        | Ok () -> (
            let idem =
              match idempotency_key with
              | Some k -> k
              | None ->
                  derive_idempotency_key ~clock:service.clock
                    ~scope:"sub_cancel"
                    ~parts:[ Ids.Subscription_id.to_string subscription_id ]
            in
            let fields = ("cancel_at_period_end", "true") :: expand_fields in
            let fetched_at = now_ptime service.clock in
            match
              Client.post_form service.client ~idempotency_key:idem
                (subscription_path subscription_id)
                fields
              |> resolve_meters ~after_write:true service ~many:false
            with
            | Error err -> Error (Stripe_api err)
            | Ok (json, meters) ->
                persist_subscription_response service ~fetched_at ~meters ~cust
                  json))

  let cancel_at service ~owner ~subscription_id ~at ?idempotency_key () =
    let now = now_ptime service.clock in
    if Ptime.compare at now <= 0 then
      Error (Invalid_input "cancel_at timestamp must be strictly in the future")
    else
      match load_owned_subscription service ~owner ~subscription_id with
      | Error e -> Error e
      | Ok (cust, sub) -> (
          match ensure_mutable sub with
          | Error e -> Error e
          | Ok () -> (
              let idem =
                match idempotency_key with
                | Some k -> k
                | None ->
                    derive_idempotency_key ~clock:service.clock
                      ~scope:"sub_cancel_at"
                      ~parts:
                        [
                          Ids.Subscription_id.to_string subscription_id;
                          Int64.to_string (ptime_to_unix_s at);
                        ]
              in
              let fields =
                ("cancel_at", Int64.to_string (ptime_to_unix_s at))
                :: expand_fields
              in
              let fetched_at = now_ptime service.clock in
              match
                Client.post_form service.client ~idempotency_key:idem
                  (subscription_path subscription_id)
                  fields
                |> resolve_meters ~after_write:true service ~many:false
              with
              | Error err -> Error (Stripe_api err)
              | Ok (json, meters) ->
                  persist_subscription_response service ~fetched_at ~meters
                    ~cust json))

  let cancel_now service ~owner ~subscription_id ?(invoice_now = false)
      ?(prorate = false) () =
    match load_owned_subscription service ~owner ~subscription_id with
    | Error e -> Error e
    | Ok (cust, sub) -> (
        match ensure_mutable sub with
        | Error e -> Error e
        | Ok () -> (
            let query =
              (if invoice_now then [ ("invoice_now", "true") ] else [])
              @ (if prorate then [ ("prorate", "true") ] else [])
              @ expand_fields
            in
            let fetched_at = now_ptime service.clock in
            match
              Client.delete service.client ~query
                (subscription_path subscription_id)
              |> resolve_meters ~after_write:true service ~many:false
            with
            | Error err -> Error (Stripe_api err)
            | Ok (json, meters) ->
                persist_subscription_response service ~fetched_at ~meters ~cust
                  json))

  let resume service ~owner ~subscription_id ?idempotency_key () =
    match load_owned_subscription service ~owner ~subscription_id with
    | Error e -> Error e
    | Ok (cust, sub) -> (
        let now = now_ptime service.clock in
        if not (Subscription.on_grace_period ~now sub) then
          Error Not_on_grace_period
        else
          match
            Client.get service.client (subscription_path subscription_id)
          with
          | Error err -> Error (Stripe_api err)
          | Ok current_json -> (
              let current_status =
                Option.bind
                  (json_string "status" current_json)
                  Subscription.status_of_string
              in
              let has_cancel_at =
                Option.is_some (json_ptime "cancel_at" current_json)
              in
              let has_cancel_at_period_end =
                Option.value ~default:false
                  (json_bool "cancel_at_period_end" current_json)
              in
              let is_terminal =
                current_status = Some Subscription.Canceled
                || current_status = Some Subscription.Incomplete_expired
              in
              if is_terminal || not (has_cancel_at || has_cancel_at_period_end)
              then Error Not_on_grace_period
              else
                let idem =
                  match idempotency_key with
                  | Some k -> k
                  | None ->
                      derive_idempotency_key ~clock:service.clock
                        ~scope:"sub_resume"
                        ~parts:[ Ids.Subscription_id.to_string subscription_id ]
                in
                (* Stripe rejects cancel_at and cancel_at_period_end together
                   with HTTP 400 invalid_request_error. Send only the flag
                   currently set on the authoritative Stripe subscription. *)
                let cancel_clear_field =
                  if has_cancel_at then ("cancel_at", "")
                  else ("cancel_at_period_end", "false")
                in
                let fields = cancel_clear_field :: expand_fields in
                let fetched_at = now_ptime service.clock in
                match
                  Client.post_form service.client ~idempotency_key:idem
                    (subscription_path subscription_id)
                    fields
                  |> resolve_meters ~after_write:true service ~many:false
                with
                | Error err -> Error (Stripe_api err)
                | Ok (json, meters) ->
                    persist_subscription_response service ~fetched_at ~meters
                      ~cust json))

  let end_trial_now service ~owner ~subscription_id
      ?(proration_behavior = Create_prorations)
      ?(payment_behavior = Pending_if_incomplete) ?idempotency_key () =
    match load_owned_subscription service ~owner ~subscription_id with
    | Error e -> Error e
    | Ok (cust, sub) -> (
        match ensure_mutable sub with
        | Error e -> Error e
        | Ok () -> (
            let idem =
              match idempotency_key with
              | Some k -> k
              | None ->
                  derive_idempotency_key ~clock:service.clock
                    ~scope:"sub_end_trial"
                    ~parts:[ Ids.Subscription_id.to_string subscription_id ]
            in
            let fields =
              [
                ("trial_end", "now");
                ( "proration_behavior",
                  proration_behavior_to_string proration_behavior );
                ("payment_behavior", payment_behavior_to_string payment_behavior);
              ]
              @ expand_fields
            in
            let fetched_at = now_ptime service.clock in
            match
              Client.post_form service.client ~idempotency_key:idem
                (subscription_path subscription_id)
                fields
              |> resolve_meters ~after_write:true service ~many:false
            with
            | Error err -> Error (Stripe_api err)
            | Ok (json, meters) ->
                persist_subscription_response service ~fetched_at ~meters ~cust
                  json))
end

(* === Hosted Stripe Billing Portal === *)

module Portal = struct
  type flow =
    | Payment_method_update
    | Subscription_cancel of Ids.Subscription_id.t
    | Subscription_update of Ids.Subscription_id.t

  type session = {
    id : Ids.Portal_session_id.t;
    url : string;
    return_url : string;
    customer_id : Ids.Customer_id.t;
    configuration_id : Ids.Portal_configuration_id.t option;
    livemode : bool;
  }

  type error =
    | Invalid_input of string
    | Customer_not_found
    | Customer_anonymized
    | Subscription_not_found
    | Owner_mismatch
    | Stripe_api of Client.api_error

  let error_to_string = function
    | Invalid_input msg -> "Invalid billing portal request: " ^ msg
    | Customer_not_found -> "No active billing customer found for owner"
    | Customer_anonymized ->
        "Cannot open billing portal for an anonymized billing customer"
    | Subscription_not_found -> "Referenced subscription not found"
    | Owner_mismatch -> "Referenced subscription does not belong to owner"
    | Stripe_api err -> Client.api_error_to_string err

  let pp_error fmt err = Format.pp_print_string fmt (error_to_string err)

  let sanitize_return_url service ~app_url ~return_path =
    let environment = Config.environment (config service) in
    match validate_redirect_url ~environment ~label:"app_url" app_url with
    | Error msg -> Error (Invalid_input msg)
    | Ok valid_app_url -> (
        let uri = Uri.of_string valid_app_url in
        if
          Option.is_some (Uri.verbatim_query uri)
          || Option.is_some (Uri.fragment uri)
        then
          Error
            (Invalid_input
               "app_url must be a base origin without query or fragment")
        else
          match
            Camavel_http.Router.Web.sanitize_intended_target return_path
          with
          | None ->
              Error
                (Invalid_input
                   "return_path must be a safe relative application path")
          | Some safe_path ->
              let trimmed_base =
                if String.ends_with ~suffix:"/" valid_app_url then
                  String.sub valid_app_url 0 (String.length valid_app_url - 1)
                else valid_app_url
              in
              Ok (trimmed_base ^ safe_path))

  let check_allowed_return_origins ~allowed_return_origins return_url =
    match allowed_return_origins with
    | None -> Ok ()
    | Some [] ->
        Error (Invalid_input "allowed_return_origins must not be empty")
    | Some origins -> (
        match normalized_origin return_url with
        | None -> Error (Invalid_input "return_url has an invalid origin")
        | Some target_origin ->
            let matches =
              List.exists
                (fun raw_origin ->
                  match normalized_origin raw_origin with
                  | Some o -> o = target_origin
                  | None -> false)
                origins
            in
            if matches then Ok ()
            else
              Error
                (Invalid_input
                   "return_url origin is not in allowed_return_origins"))

  let create_session service ~owner ~return_url ?allowed_return_origins
      ?configuration ?flow ?idempotency_key () =
    let environment = Config.environment (config service) in
    match validate_redirect_url ~environment ~label:"return_url" return_url with
    | Error msg -> Error (Invalid_input msg)
    | Ok validated_return_url -> (
        match
          check_allowed_return_origins ~allowed_return_origins
            validated_return_url
        with
        | Error e -> Error e
        | Ok () -> (
            let lookup_res =
              Camavel_db.Tx.transaction service.pool (fun tx ->
                  match Store.find_customer_by_owner_tx tx owner with
                  | None -> Error Customer_not_found
                  | Some cust when Option.is_some cust.anonymized_at ->
                      Error Customer_anonymized
                  | Some cust -> (
                      match flow with
                      | None | Some Payment_method_update -> Ok cust
                      | Some (Subscription_cancel sub_id)
                      | Some (Subscription_update sub_id) -> (
                          match
                            Store.find_subscription_by_stripe_id_tx tx sub_id
                          with
                          | None -> Error Subscription_not_found
                          | Some sub when String.equal sub.customer_id cust.id
                            ->
                              Ok cust
                          | Some _ -> Error Owner_mismatch)))
            in
            match lookup_res with
            | Error e -> Error e
            | Ok cust -> (
                let flow_fields =
                  match flow with
                  | None -> []
                  | Some Payment_method_update ->
                      [
                        ("flow_data[type]", "payment_method_update");
                        ("flow_data[after_completion][type]", "redirect");
                        ( "flow_data[after_completion][redirect][return_url]",
                          validated_return_url );
                      ]
                  | Some (Subscription_cancel sub_id) ->
                      [
                        ("flow_data[type]", "subscription_cancel");
                        ( "flow_data[subscription_cancel][subscription]",
                          Ids.Subscription_id.to_string sub_id );
                        ("flow_data[after_completion][type]", "redirect");
                        ( "flow_data[after_completion][redirect][return_url]",
                          validated_return_url );
                      ]
                  | Some (Subscription_update sub_id) ->
                      [
                        ("flow_data[type]", "subscription_update");
                        ( "flow_data[subscription_update][subscription]",
                          Ids.Subscription_id.to_string sub_id );
                        ("flow_data[after_completion][type]", "redirect");
                        ( "flow_data[after_completion][redirect][return_url]",
                          validated_return_url );
                      ]
                in
                let fields =
                  [
                    ( "customer",
                      Ids.Customer_id.to_string cust.stripe_customer_id );
                    ("return_url", validated_return_url);
                  ]
                  @ (match configuration with
                    | Some cfg_id ->
                        [
                          ( "configuration",
                            Ids.Portal_configuration_id.to_string cfg_id );
                        ]
                    | None -> [])
                  @ flow_fields
                in
                let idem =
                  match idempotency_key with
                  | Some k -> k
                  | None ->
                      derive_idempotency_key ~clock:service.clock
                        ~scope:"portal"
                        ~parts:
                          [
                            Ids.Customer_id.to_string cust.stripe_customer_id;
                            validated_return_url;
                          ]
                in
                match
                  Client.post_form service.client ~idempotency_key:idem
                    "/v1/billing_portal/sessions" fields
                with
                | Error err -> Error (Stripe_api err)
                | Ok json -> (
                    let expected_livemode = Config.livemode (config service) in
                    let obj_livemode =
                      Option.value ~default:expected_livemode
                        (json_bool "livemode" json)
                    in
                    if obj_livemode <> expected_livemode then
                      Error
                        (Stripe_api
                           (Client.Decode_error
                              "Stripe Billing Portal response livemode mismatch"))
                    else
                      let id_opt =
                        Option.bind (json_string "id" json) (fun s ->
                            Result.to_option (Ids.Portal_session_id.of_string s))
                      in
                      let url_opt =
                        Option.bind (json_string "url" json) (fun u ->
                            Result.to_option
                              (validate_redirect_url ~environment
                                 ~label:"portal url" u))
                      in
                      let cfg_opt =
                        Option.bind (json_string "configuration" json) (fun s ->
                            Result.to_option
                              (Ids.Portal_configuration_id.of_string s))
                      in
                      match (id_opt, url_opt) with
                      | Some id, Some url ->
                          Ok
                            {
                              id;
                              url;
                              return_url = validated_return_url;
                              customer_id = cust.stripe_customer_id;
                              configuration_id =
                                (match cfg_opt with
                                | Some _ -> cfg_opt
                                | None -> configuration);
                              livemode = obj_livemode;
                            }
                      | _ ->
                          Error
                            (Stripe_api
                               (Client.Decode_error
                                  "Stripe Billing Portal response missing \
                                   valid bps_ id or hosted url"))))))

  let header_is_true req name =
    match Camavel_http.Request.header req name with
    | Some v -> String.equal (String.lowercase_ascii (String.trim v)) "true"
    | None -> false

  let redirect_response ?req (sess : session) =
    match req with
    | Some r when header_is_true r "X-Inertia" ->
        Camavel_http.Response.empty Camavel_http.Status.conflict
        |> Camavel_http.Response.with_header "X-Inertia-Location" sess.url
        |> Camavel_http.Response.add_vary "X-Inertia"
        |> Camavel_http.Response.with_header "Cache-Control" "no-store, private"
    | Some r when header_is_true r "HX-Request" ->
        Camavel_http.Response.empty Camavel_http.Status.ok
        |> Camavel_http.Response.with_header "HX-Redirect" sess.url
        |> Camavel_http.Response.with_header "Cache-Control" "no-store, private"
    | _ ->
        Camavel_http.Response.redirect ~status:Camavel_http.Status.see_other
          sess.url
        |> Camavel_http.Response.with_header "Cache-Control" "no-store, private"

  let redirect service ~owner ~app_url ~return_path ?configuration ?flow
      ?idempotency_key ?req () =
    match sanitize_return_url service ~app_url ~return_path with
    | Error e -> Error e
    | Ok return_url -> (
        match
          create_session service ~owner ~return_url
            ~allowed_return_origins:[ app_url ] ?configuration ?flow
            ?idempotency_key ()
        with
        | Error e -> Error e
        | Ok sess -> Ok (redirect_response ?req sess))
end

(* === Hosted Invoices & Receipts === *)

module Invoices = struct
  type link_target = Hosted_invoice | Invoice_pdf | Receipt

  let link_target_to_string = function
    | Hosted_invoice -> "hosted_invoice"
    | Invoice_pdf -> "invoice_pdf"
    | Receipt -> "receipt"

  let equal_link_target a b = a = b

  let pp_link_target fmt v =
    Format.pp_print_string fmt (link_target_to_string v)

  type hosted_links = {
    invoice_id : Ids.Invoice_id.t;
    hosted_invoice_url : string option;
    invoice_pdf_url : string option;
    receipt_url : string option;
    status : Store.invoice_status;
    livemode : bool;
  }

  type error =
    | Invalid_input of string
    | Customer_not_found
    | Customer_anonymized
    | Invoice_not_found
    | Owner_mismatch
    | Link_unavailable of link_target
    | Stripe_api of Client.api_error

  let error_to_string = function
    | Invalid_input msg -> "Invalid invoice request: " ^ msg
    | Customer_not_found -> "No active billing customer found for owner"
    | Customer_anonymized ->
        "Cannot access invoices for an anonymized billing customer"
    | Invoice_not_found -> "Invoice not found"
    | Owner_mismatch -> "Invoice does not belong to billable owner"
    | Link_unavailable target ->
        Printf.sprintf "Stripe %s link is not available for this invoice"
          (link_target_to_string target)
    | Stripe_api err -> Client.api_error_to_string err

  let pp_error fmt err = Format.pp_print_string fmt (error_to_string err)

  let load_active_customer service ~owner =
    Camavel_db.Tx.transaction service.pool (fun tx ->
        match Store.find_customer_by_owner_tx tx owner with
        | None -> Error Customer_not_found
        | Some cust when Option.is_some cust.anonymized_at ->
            Error Customer_anonymized
        | Some cust -> Ok cust)

  let verify_local_invoice_ownership service ~owner ~invoice_id =
    Camavel_db.Tx.transaction service.pool (fun tx ->
        match Store.find_customer_by_owner_tx tx owner with
        | None -> Error Customer_not_found
        | Some cust when Option.is_some cust.anonymized_at ->
            Error Customer_anonymized
        | Some cust -> (
            match Store.find_invoice_by_stripe_id_tx tx invoice_id with
            | Some inv when not (String.equal inv.customer_id cust.id) ->
                Error Owner_mismatch
            | _ -> Ok cust))

  let extract_receipt_url json =
    let from_basil_payments =
      match json_member "payments" json with
      | Some payments ->
          let data = json_list "data" payments in
          List.find_map
            (fun item ->
              Option.bind (json_member "payment" item) (fun payment ->
                  Option.bind
                    (json_member "charge" payment)
                    (json_string "receipt_url")))
            data
      | None -> None
    in
    match from_basil_payments with
    | Some _ as u -> u
    | None -> (
        match json_string "receipt_url" json with
        | Some _ as u -> u
        | None -> (
            match
              Option.bind
                (json_member "charge" json)
                (json_string "receipt_url")
            with
            | Some _ as u -> u
            | None ->
                Option.bind (json_member "payment_intent" json) (fun pi ->
                    Option.bind
                      (json_member "latest_charge" pi)
                      (json_string "receipt_url"))))

  let validate_optional_hosted_url ~label = function
    | None -> Ok None
    | Some raw when has_control_char raw ->
        Error
          (Stripe_api
             (Client.Decode_error
                (label ^ " must be a valid URL without control characters")))
    | Some raw when String.length (String.trim raw) = 0 -> Ok None
    | Some raw -> (
        match validate_stripe_hosted_url ~label (String.trim raw) with
        | Ok valid -> Ok (Some valid)
        | Error msg -> Error (Stripe_api (Client.Decode_error msg)))

  let sync service ~owner ~invoice_id =
    match verify_local_invoice_ownership service ~owner ~invoice_id with
    | Error e -> Error e
    | Ok cust -> (
        let inv_s = Ids.Invoice_id.to_string invoice_id in
        match
          Client.get service.client ("/v1/invoices/" ^ Uri.pct_encode inv_s)
        with
        | Error (Client.Http_error { status = 404; _ }) ->
            Error Invoice_not_found
        | Error err -> Error (Stripe_api err)
        | Ok json -> (
            match Reconcile.parse_invoice_json service json with
            | Error msg -> Error (Stripe_api (Client.Decode_error msg))
            | Ok (_, resp_scid, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _) ->
                if not (Ids.Customer_id.equal resp_scid cust.stripe_customer_id)
                then Error Owner_mismatch
                else
                  Camavel_db.Tx.transaction service.pool (fun tx ->
                      match
                        Store.lock_customer_by_stripe_id_tx tx
                          cust.stripe_customer_id
                      with
                      | None -> Error Customer_not_found
                      | Some locked when Option.is_some locked.anonymized_at ->
                          Error Customer_anonymized
                      | Some locked -> (
                          match
                            Reconcile.sync_invoice_json_tx service tx
                              ~customer_id:locked.id json
                          with
                          | Ok (inv, _, _) -> Ok inv
                          | Error msg ->
                              Error (Stripe_api (Client.Decode_error msg))))))

  let sync_customer_invoices service ~owner ?(limit = 25) () =
    if limit < 1 || limit > 100 then
      Error (Invalid_input "limit must be between 1 and 100")
    else
      match load_active_customer service ~owner with
      | Error e -> Error e
      | Ok cust -> (
          let scid_s = Ids.Customer_id.to_string cust.stripe_customer_id in
          match
            Client.get service.client
              ~query:[ ("customer", scid_s); ("limit", string_of_int limit) ]
              "/v1/invoices"
          with
          | Error err -> Error (Stripe_api err)
          | Ok list_json ->
              let items = json_list "data" list_json in
              Camavel_db.Tx.transaction service.pool (fun tx ->
                  match
                    Store.lock_customer_by_stripe_id_tx tx
                      cust.stripe_customer_id
                  with
                  | None -> Error Customer_not_found
                  | Some locked when Option.is_some locked.anonymized_at ->
                      Error Customer_anonymized
                  | Some locked ->
                      let rec loop acc = function
                        | [] -> Ok (List.rev acc)
                        | inv_json :: rest -> (
                            match
                              Reconcile.parse_invoice_json service inv_json
                            with
                            | Error msg ->
                                Error (Stripe_api (Client.Decode_error msg))
                            | Ok
                                ( _,
                                  resp_scid,
                                  _,
                                  _,
                                  _,
                                  _,
                                  _,
                                  _,
                                  _,
                                  _,
                                  _,
                                  _,
                                  _,
                                  _,
                                  _,
                                  _,
                                  _ ) -> (
                                if
                                  not
                                    (Ids.Customer_id.equal resp_scid
                                       cust.stripe_customer_id)
                                then Error Owner_mismatch
                                else
                                  match
                                    Reconcile.sync_invoice_json_tx service tx
                                      ~customer_id:locked.id inv_json
                                  with
                                  | Ok (inv, _, _) -> loop (inv :: acc) rest
                                  | Error msg ->
                                      Error
                                        (Stripe_api (Client.Decode_error msg))))
                      in
                      loop [] items))

  let fetch_hosted_links service ~owner ~invoice_id =
    match verify_local_invoice_ownership service ~owner ~invoice_id with
    | Error e -> Error e
    | Ok cust -> (
        let inv_s = Ids.Invoice_id.to_string invoice_id in
        match
          Client.get service.client
            ~query:[ ("expand[]", "payments.data.payment.charge") ]
            ("/v1/invoices/" ^ Uri.pct_encode inv_s)
        with
        | Error (Client.Http_error { status = 404; _ }) ->
            Error Invoice_not_found
        | Error err -> Error (Stripe_api err)
        | Ok json -> (
            match Reconcile.parse_invoice_json service json with
            | Error msg -> Error (Stripe_api (Client.Decode_error msg))
            | Ok
                ( parsed_id,
                  resp_scid,
                  status,
                  _,
                  _,
                  _,
                  _,
                  _,
                  _,
                  _,
                  _,
                  _,
                  _,
                  _,
                  _,
                  _,
                  _ ) -> (
                if not (Ids.Customer_id.equal resp_scid cust.stripe_customer_id)
                then Error Owner_mismatch
                else
                  match
                    ( validate_optional_hosted_url ~label:"hosted_invoice_url"
                        (json_string "hosted_invoice_url" json),
                      validate_optional_hosted_url ~label:"invoice_pdf"
                        (json_string "invoice_pdf" json),
                      validate_optional_hosted_url ~label:"receipt_url"
                        (extract_receipt_url json) )
                  with
                  | Error e, _, _ | _, Error e, _ | _, _, Error e -> Error e
                  | Ok hosted_invoice_url, Ok invoice_pdf_url, Ok receipt_url ->
                      let livemode =
                        Option.value
                          ~default:(Config.livemode (config service))
                          (json_bool "livemode" json)
                      in
                      (* Refresh non-PII invoice totals locally while never
                         caching expiring hosted/PDF URLs in PostgreSQL/SQLite. *)
                      ignore
                        (Camavel_db.Tx.transaction service.pool (fun tx ->
                             match
                               Store.lock_customer_by_stripe_id_tx tx
                                 cust.stripe_customer_id
                             with
                             | Some locked
                               when Option.is_none locked.anonymized_at ->
                                 ignore
                                   (Reconcile.sync_invoice_json_tx service tx
                                      ~customer_id:locked.id json);
                                 Ok ()
                             | _ -> Ok ()));
                      Ok
                        {
                          invoice_id = parsed_id;
                          hosted_invoice_url;
                          invoice_pdf_url;
                          receipt_url;
                          status;
                          livemode;
                        })))

  let redirect_response ?req url =
    match req with
    | Some r when Portal.header_is_true r "X-Inertia" ->
        Camavel_http.Response.empty Camavel_http.Status.conflict
        |> Camavel_http.Response.with_header "X-Inertia-Location" url
        |> Camavel_http.Response.add_vary "X-Inertia"
        |> Camavel_http.Response.with_header "Cache-Control" "no-store, private"
    | Some r when Portal.header_is_true r "HX-Request" ->
        Camavel_http.Response.empty Camavel_http.Status.ok
        |> Camavel_http.Response.with_header "HX-Redirect" url
        |> Camavel_http.Response.with_header "Cache-Control" "no-store, private"
    | _ ->
        Camavel_http.Response.redirect ~status:Camavel_http.Status.see_other url
        |> Camavel_http.Response.with_header "Cache-Control" "no-store, private"

  let redirect_hosted service ~owner ~invoice_id ?(target = Hosted_invoice) ?req
      () =
    match fetch_hosted_links service ~owner ~invoice_id with
    | Error e -> Error e
    | Ok links -> (
        let chosen =
          match target with
          | Hosted_invoice -> links.hosted_invoice_url
          | Invoice_pdf -> links.invoice_pdf_url
          | Receipt -> links.receipt_url
        in
        match chosen with
        | Some url -> Ok (redirect_response ?req url)
        | None -> Error (Link_unavailable target))
end

(* === Stripe Tax & Customer Tax IDs === *)

module Tax = struct
  type verification_status = Pending | Verified | Unverified | Unavailable

  let verification_status_to_string = function
    | Pending -> "pending"
    | Verified -> "verified"
    | Unverified -> "unverified"
    | Unavailable -> "unavailable"

  let verification_status_of_string = function
    | "pending" -> Some Pending
    | "verified" -> Some Verified
    | "unverified" -> Some Unverified
    | "unavailable" -> Some Unavailable
    | _ -> None

  let equal_verification_status a b = a = b

  let pp_verification_status fmt v =
    Format.pp_print_string fmt (verification_status_to_string v)

  type tax_id = {
    id : Ids.Tax_id_id.t;
    customer_id : Ids.Customer_id.t;
    tax_type : string;
    value : string;
    country : string option;
    verification_status : verification_status option;
    livemode : bool;
  }

  type error =
    | Invalid_input of string
    | Customer_not_found
    | Customer_anonymized
    | Tax_id_not_found
    | Owner_mismatch
    | Stripe_api of Client.api_error

  let error_to_string = function
    | Invalid_input msg -> "Invalid tax request: " ^ msg
    | Customer_not_found -> "No active billing customer found for owner"
    | Customer_anonymized ->
        "Cannot manage tax settings for an anonymized billing customer"
    | Tax_id_not_found -> "Customer Tax ID not found"
    | Owner_mismatch -> "Tax ID does not belong to billable owner"
    | Stripe_api err -> Client.api_error_to_string err

  let pp_error fmt err = Format.pp_print_string fmt (error_to_string err)

  let is_valid_tax_type raw =
    let len = String.length raw in
    len >= 2 && len <= 64
    && String.for_all
         (function 'a' .. 'z' | '0' .. '9' | '_' -> true | _ -> false)
         raw

  let is_valid_tax_value raw =
    let trimmed = String.trim raw in
    let len = String.length trimmed in
    len >= 1 && len <= 128 && not (has_control_char trimmed)

  let load_active_customer service ~owner =
    Camavel_db.Tx.transaction service.pool (fun tx ->
        match Store.find_customer_by_owner_tx tx owner with
        | None -> Error Customer_not_found
        | Some cust when Option.is_some cust.anonymized_at ->
            Error Customer_anonymized
        | Some cust -> Ok cust)

  let decode_tax_id service ~expected_customer json =
    let expected_livemode = Config.livemode (config service) in
    let obj_livemode =
      Option.value ~default:expected_livemode (json_bool "livemode" json)
    in
    if obj_livemode <> expected_livemode then
      Error (Stripe_api (Client.Decode_error "Stripe Tax ID livemode mismatch"))
    else
      match
        ( Option.bind (json_string "id" json) (fun s ->
              Result.to_option (Ids.Tax_id_id.of_string s)),
          json_string "type" json,
          json_string "value" json )
      with
      | Some id, Some tax_type, Some value ->
          let resp_cust_opt =
            Option.bind (json_string_or_id "customer" json) (fun s ->
                Result.to_option (Ids.Customer_id.of_string s))
          in
          let owner_ok =
            match resp_cust_opt with
            | None -> true
            | Some cid -> Ids.Customer_id.equal cid expected_customer
          in
          if not owner_ok then Error Owner_mismatch
          else
            let country = json_string "country" json in
            let verification_status =
              Option.bind (json_member "verification" json) (fun ver ->
                  Option.bind (json_string "status" ver)
                    verification_status_of_string)
            in
            Ok
              {
                id;
                customer_id = expected_customer;
                tax_type;
                value;
                country;
                verification_status;
                livemode = obj_livemode;
              }
      | _ ->
          Error
            (Stripe_api
               (Client.Decode_error
                  "Stripe Tax ID response missing required fields"))

  let update_customer_tax_exempt service ~owner ~tax_exempt ?idempotency_key ()
      =
    match load_active_customer service ~owner with
    | Error e -> Error e
    | Ok cust -> (
        let scid_s = Ids.Customer_id.to_string cust.stripe_customer_id in
        let tax_s = Store.tax_exempt_to_string tax_exempt in
        let idem =
          match idempotency_key with
          | Some k -> k
          | None ->
              derive_idempotency_key ~clock:service.clock ~scope:"tax_exempt"
                ~parts:[ scid_s; tax_s ]
        in
        let path = "/v1/customers/" ^ Uri.pct_encode scid_s in
        match
          Client.post_form service.client ~idempotency_key:idem path
            [ ("tax_exempt", tax_s) ]
        with
        | Error err -> Error (Stripe_api err)
        | Ok json ->
            let expected_livemode = Config.livemode (config service) in
            let obj_livemode =
              Option.value ~default:expected_livemode
                (json_bool "livemode" json)
            in
            if obj_livemode <> expected_livemode then
              Error
                (Stripe_api
                   (Client.Decode_error
                      "Stripe customer response livemode mismatch"))
            else
              let returned_tax_exempt =
                Option.bind
                  (json_string "tax_exempt" json)
                  Store.tax_exempt_of_string
                |> Option.value ~default:tax_exempt
              in
              let now = now_ptime service.clock in
              Camavel_db.Tx.transaction service.pool (fun tx ->
                  match
                    Store.lock_customer_by_stripe_id_tx tx
                      cust.stripe_customer_id
                  with
                  | None -> Error Customer_not_found
                  | Some locked when Option.is_some locked.anonymized_at ->
                      Error Customer_anonymized
                  | Some locked -> (
                      match
                        Store.upsert_customer tx ~id:locked.id ~owner
                          ~stripe_customer_id:locked.stripe_customer_id
                          ~livemode:obj_livemode ?pm_kind:locked.pm_kind
                          ?pm_brand:locked.pm_brand ?pm_last4:locked.pm_last4
                          ?pm_exp_month:locked.pm_exp_month
                          ?pm_exp_year:locked.pm_exp_year
                          ~tax_exempt:returned_tax_exempt
                          ?trial_ends_at:locked.trial_ends_at ~now ()
                      with
                      | Ok updated -> Ok updated
                      | Error `Customer_anonymized -> Error Customer_anonymized))
        )

  let create_tax_id service ~owner ~tax_type ~value ?idempotency_key () =
    let tax_type = String.trim tax_type in
    let value = String.trim value in
    if not (is_valid_tax_type tax_type) then
      Error
        (Invalid_input
           "tax_type must be 2..64 lowercase ASCII letters, digits, or \
            underscores")
    else if not (is_valid_tax_value value) then
      Error
        (Invalid_input
           "tax_id value must be 1..128 printable characters without control \
            bytes")
    else
      match load_active_customer service ~owner with
      | Error e -> Error e
      | Ok cust -> (
          let scid_s = Ids.Customer_id.to_string cust.stripe_customer_id in
          let idem =
            match idempotency_key with
            | Some k -> k
            | None ->
                derive_idempotency_key ~clock:service.clock
                  ~scope:"tax_id_create"
                  ~parts:[ scid_s; tax_type; value ]
          in
          let path = "/v1/customers/" ^ Uri.pct_encode scid_s ^ "/tax_ids" in
          match
            Client.post_form service.client ~idempotency_key:idem path
              [ ("type", tax_type); ("value", value) ]
          with
          | Error err -> Error (Stripe_api err)
          | Ok json ->
              decode_tax_id service ~expected_customer:cust.stripe_customer_id
                json)

  let list_customer_tax_ids service ~owner ?(limit = 25) () =
    if limit < 1 || limit > 100 then
      Error (Invalid_input "limit must be between 1 and 100")
    else
      match load_active_customer service ~owner with
      | Error e -> Error e
      | Ok cust -> (
          let scid_s = Ids.Customer_id.to_string cust.stripe_customer_id in
          let path = "/v1/customers/" ^ Uri.pct_encode scid_s ^ "/tax_ids" in
          match
            Client.get service.client
              ~query:[ ("limit", string_of_int limit) ]
              path
          with
          | Error err -> Error (Stripe_api err)
          | Ok json ->
              let items = json_list "data" json in
              let rec loop acc = function
                | [] -> Ok (List.rev acc)
                | item :: rest -> (
                    match
                      decode_tax_id service
                        ~expected_customer:cust.stripe_customer_id item
                    with
                    | Error e -> Error e
                    | Ok tid -> loop (tid :: acc) rest)
              in
              loop [] items)

  let delete_tax_id service ~owner ~tax_id () =
    match load_active_customer service ~owner with
    | Error e -> Error e
    | Ok cust -> (
        let scid_s = Ids.Customer_id.to_string cust.stripe_customer_id in
        let txi_s = Ids.Tax_id_id.to_string tax_id in
        let path =
          "/v1/customers/" ^ Uri.pct_encode scid_s ^ "/tax_ids/"
          ^ Uri.pct_encode txi_s
        in
        match Client.delete service.client path with
        | Error (Client.Http_error { status = 404; _ }) ->
            Error Tax_id_not_found
        | Error err -> Error (Stripe_api err)
        | Ok json ->
            let deleted =
              Option.value ~default:true (json_bool "deleted" json)
            in
            Ok deleted)
end

(* === Billing Meters Usage Reporting === *)

module Meters = struct
  let max_backdate_days = 35
  let max_future_skew_s = 300

  type recorded_event = {
    identifier : string;
    event_name : string;
    stripe_customer_id : Ids.Customer_id.t;
    value : int64;
    timestamp : Ptime.t;
    livemode : bool;
  }

  type error =
    | Invalid_input of string
    | Customer_not_found
    | Customer_anonymized
    | Duplicate_identifier of string
    | Stripe_api of Client.api_error

  let error_to_string = function
    | Invalid_input msg -> "Invalid meter event: " ^ msg
    | Customer_not_found -> "No active billing customer found for owner"
    | Customer_anonymized ->
        "Cannot report meter usage for an anonymized billing customer"
    | Duplicate_identifier id ->
        "Duplicate billing meter event identifier: " ^ id
    | Stripe_api err -> Client.api_error_to_string err

  let pp_error fmt err = Format.pp_print_string fmt (error_to_string err)

  let is_valid_event_name s =
    let len = String.length s in
    len >= 1 && len <= 100
    && String.for_all
         (function
           | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '-' | '.' -> true
           | _ -> false)
         s

  let is_valid_identifier s =
    let len = String.length s in
    len >= 1 && len <= 100
    && String.for_all
         (fun ch ->
           let code = Char.code ch in
           code > 0x20 && code < 0x7f)
         s

  let is_valid_payload_key s =
    let len = String.length s in
    len >= 1 && len <= 64
    && (not (String.equal s "stripe_customer_id"))
    && (not (String.equal s "value"))
    && String.for_all
         (function
           | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '-' -> true
           | _ -> false)
         s

  let validate_extra_payload pairs =
    let rec loop acc = function
      | [] -> Ok (List.rev acc)
      | (k, v) :: rest ->
          if not (is_valid_payload_key k) then
            Error
              (Invalid_input
                 ("Invalid extra_payload key: " ^ k
                ^ " (reserved or non-identifier characters)"))
          else if has_control_char v || String.length v > 255 then
            Error (Invalid_input ("Invalid extra_payload value for key " ^ k))
          else loop ((Printf.sprintf "payload[%s]" k, v) :: acc) rest
    in
    loop [] pairs

  let is_duplicate_identifier_error = function
    | Client.Http_error { status = 400; code; message; _ } -> (
        match code with
        | Some "meter_event_duplicate_identifier" -> true
        | _ ->
            let lower = String.lowercase_ascii message in
            let contains needle =
              let hlen = String.length lower and nlen = String.length needle in
              let rec scan i =
                if i + nlen > hlen then false
                else if String.sub lower i nlen = needle then true
                else scan (i + 1)
              in
              scan 0
            in
            contains "already exists" && contains "identifier")
    | _ -> false

  let record_event service ~owner ~event_name ~value ~identifier ?timestamp
      ?(extra_payload = []) ?idempotency_key () =
    let event_name = String.trim event_name in
    let identifier = String.trim identifier in
    if not (is_valid_event_name event_name) then
      Error
        (Invalid_input
           "event_name must be 1..100 ASCII letters, digits, '_', '-', or '.'")
    else if Int64.compare value 0L < 0 then
      Error (Invalid_input "meter event value must be non-negative")
    else if not (is_valid_identifier identifier) then
      Error
        (Invalid_input
           "identifier must be 1..100 printable non-whitespace ASCII characters")
    else
      match validate_extra_payload extra_payload with
      | Error e -> Error e
      | Ok extra_fields -> (
          let now = now_ptime service.clock in
          let ts = Option.value ~default:now timestamp in
          let now_s = ptime_to_unix_s now in
          let ts_s = ptime_to_unix_s ts in
          let min_allowed_s =
            Int64.sub now_s (Int64.of_int (max_backdate_days * 86_400))
          in
          let max_allowed_s =
            Int64.add now_s (Int64.of_int max_future_skew_s)
          in
          if Int64.compare ts_s min_allowed_s < 0 then
            Error
              (Invalid_input
                 "timestamp exceeds Stripe Billing Meters 35-day backdate \
                  window")
          else if Int64.compare ts_s max_allowed_s > 0 then
            Error
              (Invalid_input
                 "timestamp exceeds Stripe Billing Meters 5-minute future skew \
                  window")
          else
            let cust_res =
              Camavel_db.Tx.transaction service.pool (fun tx ->
                  match Store.find_customer_by_owner_tx tx owner with
                  | None -> Error Customer_not_found
                  | Some cust when Option.is_some cust.anonymized_at ->
                      Error Customer_anonymized
                  | Some cust -> Ok cust)
            in
            match cust_res with
            | Error e -> Error e
            | Ok cust -> (
                let scid_s =
                  Ids.Customer_id.to_string cust.stripe_customer_id
                in
                let idem =
                  match idempotency_key with
                  | Some k -> k
                  | None ->
                      derive_idempotency_key ~clock:service.clock
                        ~scope:"meter_event"
                        ~parts:[ scid_s; event_name; identifier ]
                in
                let fields =
                  [
                    ("event_name", event_name);
                    ("identifier", identifier);
                    ("payload[stripe_customer_id]", scid_s);
                    ("payload[value]", Int64.to_string value);
                    ("timestamp", Int64.to_string ts_s);
                  ]
                  @ extra_fields
                in
                match
                  Client.post_form service.client ~idempotency_key:idem
                    "/v1/billing/meter_events" fields
                with
                | Error err when is_duplicate_identifier_error err ->
                    Error (Duplicate_identifier identifier)
                | Error err -> Error (Stripe_api err)
                | Ok json ->
                    let expected_livemode = Config.livemode (config service) in
                    let obj_livemode =
                      Option.value ~default:expected_livemode
                        (json_bool "livemode" json)
                    in
                    if obj_livemode <> expected_livemode then
                      Error
                        (Stripe_api
                           (Client.Decode_error
                              "Stripe Billing Meter event livemode mismatch"))
                    else
                      let returned_id =
                        Option.value ~default:identifier
                          (json_string "identifier" json)
                      in
                      let returned_event_name =
                        Option.value ~default:event_name
                          (json_string "event_name" json)
                      in
                      let returned_ts =
                        Option.value ~default:ts (json_ptime "timestamp" json)
                      in
                      Ok
                        {
                          identifier = returned_id;
                          event_name = returned_event_name;
                          stripe_customer_id = cust.stripe_customer_id;
                          value;
                          timestamp = returned_ts;
                          livemode = obj_livemode;
                        }))
end

(* === Signed Webhooks & Durable Jobs Queueing === *)

module Webhook = struct
  type reconcile_job_payload = { event_id : Ids.Event_id.t }

  let job_name = "facture.reconcile_webhook_event"

  let payload_contract : reconcile_job_payload Camavel_shared.Contract.t =
    let open Camavel_shared.Contract in
    object_ ~name:"FactureReconcileWebhookJob"
      Obj.(
        field "event_id" (id (module Ids.Event_id)) (fun p -> p.event_id)
        @@ make (fun event_id -> { event_id }))

  let encode_job_payload p =
    `Assoc [ ("event_id", `String (Ids.Event_id.to_string p.event_id)) ]

  let decode_job_payload = function
    | `Assoc fields -> (
        match List.assoc_opt "event_id" fields with
        | Some (`String raw) -> (
            match Ids.Event_id.of_string raw with
            | Ok event_id -> Ok { event_id }
            | Error msg -> Error msg)
        | _ -> Error "missing event_id")
    | _ -> Error "expected JSON object"

  (* Ten quick attempts, then about one an hour. With jitter this covers a Stripe
     outage of roughly 26 hours. *)
  let reconcile_max_attempts = 44

  let job_spec service =
    let queue =
      match Config.execution_mode (config service) with
      | Config.Jobs_queue { queue } -> queue
      | Config.Inline_in_request -> Config.default_webhook_queue
    in
    Camavel_db.Jobs.make_spec ~name:job_name ~queue ~payload_version:1
      ~max_attempts:reconcile_max_attempts ~lease_s:60.0
      ~backoff:
        (Camavel_db.Jobs.Exponential
           { base_s = 5.0; max_s = 3_600.0; jitter = true })
      ~contract:payload_contract ~encode_json:encode_job_payload
      ~decode_json:decode_job_payload
      ~handler:(fun _pool payload ->
        match
          Reconcile.reconcile_event_by_stripe_id service payload.event_id
        with
        | Ok (Reconcile.Processed | Reconcile.Ignored | Reconcile.Failed _) ->
            Ok ()
        | Error msg -> Error msg)
      ()

  let register_jobs service registry =
    Camavel_db.Jobs.Registry.register registry (job_spec service)

  type minimal_envelope = {
    stripe_event_id : Ids.Event_id.t;
    event_type : string;
    api_version : string option;
    livemode : bool;
    stripe_created_at : Ptime.t;
    stripe_object_id : string option;
    stripe_customer_id : Ids.Customer_id.t option;
  }

  let parse_minimal_envelope raw_body =
    try
      let json = Yojson.Safe.from_string raw_body in
      match
        ( Option.bind (json_string "id" json) (fun s ->
              Result.to_option (Ids.Event_id.of_string s)),
          json_string "type" json,
          json_bool "livemode" json,
          json_ptime "created" json )
      with
      | ( Some stripe_event_id,
          Some event_type,
          Some livemode,
          Some stripe_created_at )
        when String.length event_type > 0 ->
          let api_version = json_string "api_version" json in
          let data_obj =
            Option.bind (json_member "data" json) (json_member "object")
          in
          let stripe_object_id = Option.bind data_obj (json_string "id") in
          let stripe_customer_id =
            match Option.bind data_obj (json_string_or_id "customer") with
            | Some s -> Result.to_option (Ids.Customer_id.of_string s)
            | None -> (
                match stripe_object_id with
                | Some s when String.starts_with ~prefix:"cus_" s ->
                    Result.to_option (Ids.Customer_id.of_string s)
                | _ -> None)
          in
          Ok
            {
              stripe_event_id;
              event_type;
              api_version;
              livemode;
              stripe_created_at;
              stripe_object_id;
              stripe_customer_id;
            }
      | _ -> Error "invalid_webhook_envelope"
    with Yojson.Json_error _ -> Error "invalid_json"

  let json_response status body =
    Camavel_http.Response.json status body
    |> Camavel_http.Response.with_header "Cache-Control" "no-store, private"

  let handle service req =
    let cfg = config service in
    let max_bytes = Config.webhook_max_body_bytes cfg in
    match Camavel_http.Request.read_body ~max_bytes req with
    | Error (`Payload_too_large _) ->
        json_response Camavel_http.Status.payload_too_large
          (`Assoc [ ("error", `String "payload_too_large") ])
    | Ok raw_body -> (
        let sig_check =
          if not (Config.webhook_verification_enabled cfg) then Ok ()
          else
            let header =
              Camavel_http.Request.header req
                Camavel_http.Webhook_sig.default_header_name
            in
            Camavel_http.Webhook_sig.verify
              ~secret:(Stripe_client.webhook_secret cfg)
              ~now:(now_unix_s service.clock)
              ~tolerance_s:(Config.webhook_tolerance_s cfg)
              ~header raw_body
        in
        match sig_check with
        | Error `Missing_header ->
            json_response Camavel_http.Status.bad_request
              (`Assoc [ ("error", `String "missing_signature_header") ])
        | Error `Malformed_header ->
            json_response Camavel_http.Status.bad_request
              (`Assoc [ ("error", `String "malformed_signature_header") ])
        | Error (`Stale_timestamp _) ->
            json_response Camavel_http.Status.bad_request
              (`Assoc [ ("error", `String "stale_webhook_timestamp") ])
        | Error (`Future_timestamp _) ->
            json_response Camavel_http.Status.bad_request
              (`Assoc [ ("error", `String "future_webhook_timestamp") ])
        | Error `Invalid_signature ->
            json_response Camavel_http.Status.unauthorized
              (`Assoc [ ("error", `String "invalid_signature") ])
        | Ok () -> (
            match parse_minimal_envelope raw_body with
            | Error code ->
                json_response Camavel_http.Status.bad_request
                  (`Assoc [ ("error", `String code) ])
            | Ok env -> (
                if env.livemode <> Config.livemode cfg then
                  json_response Camavel_http.Status.bad_request
                    (`Assoc [ ("error", `String "livemode_mismatch") ])
                else
                  let received_at = now_ptime service.clock in
                  let exec_mode = Config.execution_mode cfg in
                  let spec = job_spec service in
                  let record_res =
                    Camavel_db.Tx.transaction service.pool (fun tx ->
                        let enqueue (evt : Store.webhook_event) =
                          let job_id =
                            Camavel_db.Jobs.enqueue tx spec
                              { event_id = evt.stripe_event_id }
                          in
                          Store.set_webhook_job_id tx ~id:evt.id ~job_id;
                          Ok (`Queued (evt, job_id))
                        in
                        match
                          Store.record_webhook_event tx
                            ~stripe_event_id:env.stripe_event_id
                            ~event_type:env.event_type
                            ?api_version:env.api_version ~livemode:env.livemode
                            ?stripe_object_id:env.stripe_object_id
                            ?stripe_customer_id:env.stripe_customer_id
                            ~stripe_created_at:env.stripe_created_at
                            ~received_at ()
                        with
                        | `Duplicate existing -> (
                            match exec_mode with
                            | Config.Inline_in_request
                              when not
                                     (Reconcile.is_terminal_webhook_status
                                        existing.status) ->
                                Ok (`Inline existing)
                            | Config.Jobs_queue _
                              when not
                                     (Reconcile.is_terminal_webhook_status
                                        existing.status) -> (
                                (* Lock the event so that two redeliveries do
                                   not both enqueue a job. *)
                                match
                                  Store.lock_webhook_event_by_id_tx tx
                                    ~id:existing.id
                                with
                                | Some locked
                                  when (not
                                          (Reconcile.is_terminal_webhook_status
                                             locked.status))
                                       && not
                                            (Option.fold ~none:false
                                               ~some:(fun job_id ->
                                                 Store.job_exists tx ~job_id)
                                               locked.job_id) ->
                                    enqueue locked
                                | _ -> Ok (`Duplicate existing))
                            | _ -> Ok (`Duplicate existing))
                        | `Recorded evt -> (
                            match exec_mode with
                            | Config.Jobs_queue _ -> enqueue evt
                            | Config.Inline_in_request -> Ok (`Inline evt)))
                  in
                  match record_res with
                  | Error () ->
                      json_response Camavel_http.Status.internal_server_error
                        (`Assoc [ ("error", `String "webhook_persist_failed") ])
                  | Ok (`Duplicate _) ->
                      json_response Camavel_http.Status.ok
                        (`Assoc
                           [
                             ("received", `Bool true); ("duplicate", `Bool true);
                           ])
                  | Ok (`Queued _) ->
                      json_response Camavel_http.Status.ok
                        (`Assoc
                           [ ("received", `Bool true); ("queued", `Bool true) ])
                  | Ok (`Inline evt) -> (
                      match Reconcile.reconcile_event service evt with
                      | Ok _ ->
                          json_response Camavel_http.Status.ok
                            (`Assoc
                               [
                                 ("received", `Bool true);
                                 ("processed", `Bool true);
                               ])
                      | Error _ ->
                          json_response
                            Camavel_http.Status.internal_server_error
                            (`Assoc
                               [ ("error", `String "webhook_reconcile_failed") ])
                      ))))

  let route ~service path =
    let max_body_bytes = Config.webhook_max_body_bytes (config service) in
    Camavel_http.Router.public ~max_body_bytes
      ~csrf_policy:Camavel_http.Csrf.Exempt_stateless path (fun _env () req ->
        handle service req)
end

(* === GDPR / CCPA Privacy === *)

module Privacy = struct
  let unlink_billable service ~owner =
    Privacy.unlink_billable ~pool:service.pool ~clock:service.clock ~owner
end

(* === Incremental Adoption Helpers === *)

module Adopt = struct
  type customer_adoption =
    | Adopted of Store.customer
    | Already_linked of Store.customer

  type adopt_customer_error =
    | Owner_already_linked of Ids.Customer_id.t
    | Stripe_customer_already_linked
    | Customer_anonymized
    | Livemode_mismatch
    | Customer_deleted_in_stripe
    | Stripe_api of Client.api_error
    | Decode_failed of string

  let adopt_customer_error_to_string = function
    | Owner_already_linked existing_id ->
        "Billable owner is already linked to a different Stripe customer ("
        ^ Ids.Customer_id.to_string existing_id
        ^ ")"
    | Stripe_customer_already_linked ->
        "Stripe customer ID is already linked to a different billable owner"
    | Customer_anonymized ->
        "Stripe customer ID belongs to an anonymized billing record"
    | Livemode_mismatch ->
        "Stripe customer livemode does not match configured key mode"
    | Customer_deleted_in_stripe -> "Stripe customer is marked deleted"
    | Stripe_api err -> Client.api_error_to_string err
    | Decode_failed msg -> "Failed to decode Stripe customer payload: " ^ msg

  let pp_adopt_customer_error fmt err =
    Format.pp_print_string fmt (adopt_customer_error_to_string err)

  let owner_matches_customer (owner : Billable.owner) (cust : Store.customer) =
    String.equal cust.owner_kind (Billable.owner_kind owner)
    && String.equal cust.owner_id (Billable.owner_id owner)

  let adopt_customer service ~owner ~stripe_customer_id
      ?(verify_with_stripe = true) () =
    let expected_livemode = Config.livemode (config service) in
    let verified_fields_res =
      if not verify_with_stripe then
        Ok (expected_livemode, None, None, None, None, None, Store.None_exempt)
      else
        let scid_s = Ids.Customer_id.to_string stripe_customer_id in
        match
          Client.get service.client
            ~query:[ ("expand[]", "invoice_settings.default_payment_method") ]
            ("/v1/customers/" ^ Uri.pct_encode scid_s)
        with
        | Error err -> Error (Stripe_api err)
        | Ok json ->
            if Option.value ~default:false (json_bool "deleted" json) then
              Error Customer_deleted_in_stripe
            else
              let returned_id_ok =
                match json_string "id" json with
                | Some s -> (
                    match Ids.Customer_id.of_string s with
                    | Ok cid -> Ids.Customer_id.equal cid stripe_customer_id
                    | Error _ -> false)
                | None -> false
              in
              if not returned_id_ok then
                Error
                  (Decode_failed
                     "Stripe customer response id did not match requested \
                      customer")
              else
                let obj_livemode =
                  Option.value ~default:expected_livemode
                    (json_bool "livemode" json)
                in
                if obj_livemode <> expected_livemode then
                  Error Livemode_mismatch
                else
                  let tax_exempt =
                    Option.bind
                      (json_string "tax_exempt" json)
                      Store.tax_exempt_of_string
                    |> Option.value ~default:Store.None_exempt
                  in
                  let pm_obj =
                    Option.bind (json_member "invoice_settings" json) (fun is ->
                        match json_member "default_payment_method" is with
                        | Some (`Assoc _ as pm) -> Some pm
                        | _ -> None)
                  in
                  let pm_kind, pm_brand, pm_last4, pm_exp_month, pm_exp_year =
                    match pm_obj with
                    | Some pm -> extract_pm_summary_from_pm_obj pm
                    | None -> (None, None, None, None, None)
                  in
                  Ok
                    ( obj_livemode,
                      pm_kind,
                      pm_brand,
                      pm_last4,
                      pm_exp_month,
                      pm_exp_year,
                      tax_exempt )
    in
    match verified_fields_res with
    | Error _ as err -> err
    | Ok
        ( livemode,
          pm_kind,
          pm_brand,
          pm_last4,
          pm_exp_month,
          pm_exp_year,
          tax_exempt ) ->
        let now = now_ptime service.clock in
        let id = Camavel.Uuid_v7.generate_string ~clock:service.clock () in
        Camavel_db.Tx.transaction service.pool (fun tx ->
            let resolve_existing () =
              match
                Store.lock_customer_by_stripe_id_tx tx stripe_customer_id
              with
              | Some existing when Option.is_some existing.anonymized_at ->
                  Error Customer_anonymized
              | Some existing when owner_matches_customer owner existing -> (
                  if not verify_with_stripe then Ok (Already_linked existing)
                  else
                    let pm_kind =
                      match pm_kind with
                      | Some _ -> pm_kind
                      | None -> existing.pm_kind
                    in
                    let pm_brand =
                      match pm_brand with
                      | Some _ -> pm_brand
                      | None -> existing.pm_brand
                    in
                    let pm_last4 =
                      match pm_last4 with
                      | Some _ -> pm_last4
                      | None -> existing.pm_last4
                    in
                    let pm_exp_month =
                      match pm_exp_month with
                      | Some _ -> pm_exp_month
                      | None -> existing.pm_exp_month
                    in
                    let pm_exp_year =
                      match pm_exp_year with
                      | Some _ -> pm_exp_year
                      | None -> existing.pm_exp_year
                    in
                    match
                      Store.upsert_customer tx ~id:existing.id ~owner
                        ~stripe_customer_id ~livemode ?pm_kind ?pm_brand
                        ?pm_last4 ?pm_exp_month ?pm_exp_year ~tax_exempt
                        ?trial_ends_at:existing.trial_ends_at ~now ()
                    with
                    | Ok updated -> Ok (Already_linked updated)
                    | Error `Customer_anonymized -> Error Customer_anonymized)
              | Some _ -> Error Stripe_customer_already_linked
              | None -> (
                  match Store.lock_customer_by_owner_tx tx owner with
                  | Some existing ->
                      Error (Owner_already_linked existing.stripe_customer_id)
                  | None -> Error (Decode_failed "Concurrent adoption conflict")
                  )
            in
            match Store.lock_customer_by_stripe_id_tx tx stripe_customer_id with
            | Some _ -> resolve_existing ()
            | None -> (
                match Store.lock_customer_by_owner_tx tx owner with
                | Some existing ->
                    Error (Owner_already_linked existing.stripe_customer_id)
                | None -> (
                    match
                      Camavel_db.Tx.savepoint_on_unique tx
                        ~sqlite_columns:
                          [
                            "billing_customers.owner_kind";
                            "billing_customers.owner_id";
                          ]
                        ~constraint_:"uq_billing_customers_active_owner"
                        (fun () -> `Owner_conflict)
                        (fun tx ->
                          match
                            Camavel_db.Tx.savepoint_on_unique tx
                              ~sqlite_columns:
                                [ "billing_customers.stripe_customer_id" ]
                              ~constraint_:
                                "billing_customers_stripe_customer_id_key"
                              (fun () -> `Stripe_conflict)
                              (fun tx ->
                                match
                                  Store.upsert_customer tx ~id ~owner
                                    ~stripe_customer_id ~livemode ?pm_kind
                                    ?pm_brand ?pm_last4 ?pm_exp_month
                                    ?pm_exp_year ~tax_exempt ~now ()
                                with
                                | Ok cust ->
                                    (* Store.upsert_customer uses ON CONFLICT
                                       (stripe_customer_id) DO UPDATE; if a
                                       concurrent transaction inserted the same
                                       stripe_customer_id first, cust.id will
                                       differ from our freshly generated id.
                                       Returning Error `Race rolls back the
                                       savepoint so the first owner's row is
                                       never mutated, then delegates to
                                       resolve_existing (). *)
                                    if String.equal cust.id id then
                                      Ok (Adopted cust)
                                    else Error `Race
                                | Error `Customer_anonymized ->
                                    Error `Customer_anonymized)
                          with
                          | Ok adopted -> Ok adopted
                          | Error (`Stripe_conflict | `Race) -> Error `Race
                          | Error `Customer_anonymized ->
                              Error `Customer_anonymized)
                    with
                    | Ok adopted -> Ok adopted
                    | Error `Customer_anonymized -> Error Customer_anonymized
                    | Error (`Owner_conflict | `Race) -> resolve_existing ())))

  let adopt_customer_and_reconcile service ~owner ~stripe_customer_id
      ?invoice_limit () =
    match
      adopt_customer service ~owner ~stripe_customer_id ~verify_with_stripe:true
        ()
    with
    | Error _ as err -> err
    | Ok adoption -> (
        match Reconcile.reconcile_customer service ~owner ?invoice_limit () with
        | Ok report -> Ok (adoption, report)
        | Error Reconcile.Customer_not_found ->
            Error
              (Decode_failed
                 "Adopted customer disappeared before reconciliation")
        | Error Reconcile.Customer_anonymized -> Error Customer_anonymized
        | Error (Reconcile.Stripe_api err) -> Error (Stripe_api err)
        | Error (Reconcile.Decode_failed msg) -> Error (Decode_failed msg))

  type checkout_adoption =
    | Adopted_checkout of Store.checkout_session
    | Already_tracked of Store.checkout_session

  type adopt_checkout_error =
    | Invalid_input of string
    | Customer_not_found
    | Customer_anonymized
    | Checkout_already_linked_to_different_owner

  let adopt_checkout_error_to_string = function
    | Invalid_input msg -> "Invalid checkout adoption input: " ^ msg
    | Customer_not_found -> "No active billing customer found for owner"
    | Customer_anonymized ->
        "Cannot adopt checkout session for an anonymized billing customer"
    | Checkout_already_linked_to_different_owner ->
        "Checkout session is already tracked under a different billing owner"

  let pp_adopt_checkout_error fmt err =
    Format.pp_print_string fmt (adopt_checkout_error_to_string err)

  let adopt_checkout_session service ~stripe_session_id ~mode ?owner
      ?subscription_name ?client_reference_id ?expected_amount ?expires_at () =
    let sub_name_res =
      match subscription_name with
      | None -> Ok None
      | Some name -> (
          match validate_subscription_name name with
          | Ok valid -> Ok (Some valid)
          | Error msg -> Error (Invalid_input msg))
    in
    let amount_res =
      match expected_amount with
      | Some m when Money.is_negative m ->
          Error (Invalid_input "expected_amount must not be negative")
      | _ -> Ok ()
    in
    match (sub_name_res, amount_res) with
    | Error e, _ | _, Error e -> Error e
    | Ok subscription_name, Ok () ->
        let now = now_ptime service.clock in
        let expires_at =
          match expires_at with
          | Some ts -> ts
          | None -> add_seconds now Checkout.default_session_ttl_s
        in
        let expected_amount_minor =
          Option.map Money.amount_minor expected_amount
        in
        let currency = Option.map Money.currency expected_amount in
        let digest =
          Camavel_http.Session.sha256_token
            ("adopt_cs:" ^ Ids.Checkout_session_id.to_string stripe_session_id)
        in
        let idempotency_key =
          Ids.Idempotency_key.of_string_exn ("adopt:cs:" ^ digest)
        in
        Camavel_db.Tx.transaction service.pool (fun tx ->
            let cust_res =
              match owner with
              | None -> Ok (None, None)
              | Some o -> (
                  match Store.lock_customer_by_owner_tx tx o with
                  | None -> Error Customer_not_found
                  | Some cust when Option.is_some cust.anonymized_at ->
                      Error Customer_anonymized
                  | Some cust -> Ok (Some cust.id, Billable.user_id_opt o))
            in
            match cust_res with
            | Error _ as err -> err
            | Ok (customer_id, user_id) -> (
                let check_existing (existing : Store.checkout_session) =
                  let customer_conflict =
                    match (customer_id, existing.customer_id) with
                    | Some cid, Some existing_cid ->
                        not (String.equal cid existing_cid)
                    | Some _, None | None, Some _ -> true
                    | None, None -> false
                  in
                  let user_conflict =
                    match (user_id, existing.user_id) with
                    | Some uid, Some existing_uid ->
                        not (Camavel_shared.Ids.User_id.equal uid existing_uid)
                    | Some _, None | None, Some _ -> true
                    | None, None -> false
                  in
                  if customer_conflict || user_conflict then
                    Error Checkout_already_linked_to_different_owner
                  else Ok (Already_tracked existing)
                in
                match
                  Store.find_checkout_by_stripe_id_tx tx stripe_session_id
                with
                | Some existing -> check_existing existing
                | None -> (
                    let id =
                      Camavel.Uuid_v7.generate_string ~clock:service.clock ()
                    in
                    match
                      Camavel_db.Tx.savepoint_on_unique tx
                        ~sqlite_columns:
                          [ "billing_checkout_sessions.idempotency_key" ]
                        ~constraint_:
                          "billing_checkout_sessions_idempotency_key_key"
                        (fun () -> `Conflict)
                        (fun tx ->
                          let reserved =
                            Store.reserve_checkout tx ~id ?customer_id ?user_id
                              ~mode ?subscription_name ?client_reference_id
                              ~idempotency_key ?expected_amount_minor ?currency
                              ~expires_at ~now ()
                          in
                          Camavel_db.Tx.savepoint_on_unique tx
                            ~sqlite_columns:
                              [ "billing_checkout_sessions.stripe_session_id" ]
                            ~constraint_:
                              "billing_checkout_sessions_stripe_id_key"
                            (fun () -> `Conflict)
                            (fun tx ->
                              let opened =
                                Store.mark_checkout_open tx ~id:reserved.id
                                  ~stripe_session_id ~now
                              in
                              Ok (Adopted_checkout opened)))
                    with
                    | Ok adopted -> Ok adopted
                    | Error `Conflict -> (
                        match
                          Store.find_checkout_by_stripe_id_tx tx
                            stripe_session_id
                        with
                        | Some existing -> check_existing existing
                        | None -> (
                            match
                              Store.find_checkout_by_idempotency_key_tx tx
                                idempotency_key
                            with
                            | Some existing -> check_existing existing
                            | None ->
                                Error
                                  (Invalid_input
                                     "Concurrent checkout adoption conflict"))))
                ))
end
