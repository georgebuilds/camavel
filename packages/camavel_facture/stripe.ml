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

  type t = {
    on_checkout_payment_succeeded :
      (Camavel_db.Tx.t -> checkout_completed -> (unit, string) result) option;
    on_subscription_synced :
      (Camavel_db.Tx.t -> Subscription.t -> (unit, string) result) option;
    on_invoice_paid :
      (Camavel_db.Tx.t -> Store.invoice -> (unit, string) result) option;
    on_payment_failed :
      (Camavel_db.Tx.t -> Store.invoice -> (unit, string) result) option;
    on_payment_action_required :
      (Camavel_db.Tx.t -> Store.invoice -> (unit, string) result) option;
    on_subscription_canceled :
      (Camavel_db.Tx.t -> Subscription.t -> (unit, string) result) option;
  }

  let empty =
    {
      on_checkout_payment_succeeded = None;
      on_subscription_synced = None;
      on_invoice_paid = None;
      on_payment_failed = None;
      on_payment_action_required = None;
      on_subscription_canceled = None;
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

let is_valid_http_url raw =
  let uri = Uri.of_string raw in
  match (Uri.scheme uri, Uri.host uri) with
  | Some ("https" | "http"), Some host when String.length host > 0 -> true
  | _ -> false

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
end

(* === Checkout === *)

module Checkout = struct
  type tax_setting = Disabled | Enabled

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

  let validate_urls ~success_url ~cancel_url =
    if not (is_valid_http_url success_url) then
      Error (Invalid_input "success_url must be a valid http(s) URL")
    else if not (is_valid_http_url cancel_url) then
      Error (Invalid_input "cancel_url must be a valid http(s) URL")
    else Ok ()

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
           [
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
           ])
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

  let start_common service ~owner ?customer_email ~mode ?subscription_name
      ~items ?expected_amount ?trial_days ?(automatic_tax = Disabled)
      ?(tax_id_collection = Disabled) ?payment_method_configuration
      ?client_reference_id ?idempotency_key ?(reuse_open_session = true)
      ?(ttl_s = default_session_ttl_s) ~success_url ~cancel_url () =
    if ttl_s < 60 || ttl_s > 86_400 then
      Error (Invalid_input "ttl_s must be between 60 and 86400 seconds")
    else
      match validate_urls ~success_url ~cancel_url with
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
                      ~tax_id_collection ~payment_method_configuration
                      ~client_reference_id ~success_url ~cancel_url
                  in
                  let reservation_step =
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
                                  [
                                    ("automatic_tax[enabled]", "true");
                                    ("customer_update[address]", "auto");
                                  ]
                              | Disabled -> [])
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
                              let url_opt = json_string "url" json in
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
      ?automatic_tax ?tax_id_collection ?payment_method_configuration
      ?client_reference_id ?idempotency_key ?reuse_open_session ?ttl_s
      ~success_url ~cancel_url () =
    match validate_subscription_name subscription_name with
    | Error msg -> Error (Invalid_input msg)
    | Ok subscription_name -> (
        match trial_days with
        | Some d when d <= 0 ->
            Error (Invalid_input "trial_days must be positive when provided")
        | _ ->
            start_common service ~owner ?customer_email ~mode:Store.Subscription
              ~subscription_name ~items ?trial_days ?automatic_tax
              ?tax_id_collection ?payment_method_configuration
              ?client_reference_id ?idempotency_key ?reuse_open_session ?ttl_s
              ~success_url ~cancel_url ())

  let start_payment service ~owner ?customer_email ~items ?expected_amount
      ?automatic_tax ?tax_id_collection ?payment_method_configuration
      ?client_reference_id ?idempotency_key ?reuse_open_session ?ttl_s
      ~success_url ~cancel_url () =
    match expected_amount with
    | Some m when Money.is_negative m ->
        Error (Invalid_input "expected_amount must not be negative")
    | _ ->
        start_common service ~owner ?customer_email ~mode:Store.Payment ~items
          ?expected_amount ?automatic_tax ?tax_id_collection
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
          | Store.Reserved | Store.Open ->
              let now = now_ptime service.clock in
              if Ptime.compare now cs.expires_at >= 0 then Expired cs
              else Pending_webhook cs)
end

(* === Canonical Pull Reconciliation === *)

module Reconcile = struct
  type outcome = Processed | Ignored | Failed of string

  let parse_items_from_subscription ~clock json =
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
                    json_string "meter" rec_obj))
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

  let sync_subscription_json service tx ~customer_id json =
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
          match parse_items_from_subscription ~clock:service.clock json with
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
                  let id =
                    Camavel.Uuid_v7.generate_string ~clock:service.clock ()
                  in
                  let sub =
                    Store.upsert_subscription tx ~id ~customer_id
                      ~subscription_name ~stripe_subscription_id ~stripe_status
                      ?primary_price_id ?quantity ~currency ?trial_ends_at
                      ?current_period_start ?current_period_end
                      ~cancel_at_period_end ?ends_at ?canceled_at
                      ?latest_invoice_id ~items ~now ()
                  in
                  let sync_hook_res =
                    match service.hooks.on_subscription_synced with
                    | None -> Ok ()
                    | Some fn -> fn tx sub
                  in
                  match sync_hook_res with
                  | Error msg -> Error msg
                  | Ok () -> (
                      match
                        ( sub.stripe_status,
                          service.hooks.on_subscription_canceled )
                      with
                      | Subscription.Canceled, Some fn -> (
                          match fn tx sub with
                          | Ok () -> Ok sub
                          | Error msg -> Error msg)
                      | _ -> Ok sub))))
      | _ -> Error "invalid_subscription_payload"

  let is_terminal_webhook_status = function
    | Store.Processed | Store.Ignored -> true
    | Store.Pending | Store.Processing | Store.Webhook_failed -> false

  let with_locked_webhook_tx pool ~event_id f =
    Camavel_db.Tx.transaction pool (fun tx ->
        match Store.lock_webhook_event_by_id_tx tx ~id:event_id with
        | None -> Ok Ignored
        | Some locked when is_terminal_webhook_status locked.status ->
            Ok Processed
        | Some _locked -> f tx)

  let reconcile_checkout_event service (evt : Store.webhook_event) =
    match evt.stripe_object_id with
    | None -> Ok Ignored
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
                  (* Fetch subscription snapshot BEFORE opening DB tx when mode=subscription *)
                  let fetched_sub_res =
                    match stripe_sub_id with
                    | Some sid when String.equal mode_str "subscription" -> (
                        match
                          Client.get service.client
                            ("/v1/subscriptions/"
                            ^ Uri.pct_encode (Ids.Subscription_id.to_string sid)
                            )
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
                                      | Some sub_json, Some cust
                                        when Option.is_none cust.anonymized_at
                                        -> (
                                          match
                                            sync_subscription_json service tx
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
                                        let should_fire_payment_hook =
                                          (not was_complete)
                                          && not (String.equal mode_str "setup")
                                        in
                                        let hook_res =
                                          match
                                            ( should_fire_payment_hook,
                                              updated_cs,
                                              service.hooks
                                                .on_checkout_payment_succeeded
                                            )
                                          with
                                          | true, Some checkout, Some fn ->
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
    | None -> Ok Ignored
    | Some obj_id -> (
        match Ids.Subscription_id.of_string obj_id with
        | Error _ -> Ok (Failed "invalid_subscription_id")
        | Ok _ -> (
            match
              Client.get service.client
                ("/v1/subscriptions/" ^ Uri.pct_encode obj_id)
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
                        | Some cust -> (
                            match
                              sync_subscription_json service tx
                                ~customer_id:cust.id json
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
    | None -> Ok Ignored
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

  let reconcile_invoice_event service (evt : Store.webhook_event) =
    match evt.stripe_object_id with
    | None -> Ok Ignored
    | Some obj_id -> (
        match Ids.Invoice_id.of_string obj_id with
        | Error _ -> Ok (Failed "invalid_invoice_id")
        | Ok stripe_invoice_id -> (
            match
              Client.get service.client ("/v1/invoices/" ^ Uri.pct_encode obj_id)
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
                  let cust_id_opt =
                    Option.bind (json_string_or_id "customer" json) (fun s ->
                        Result.to_option (Ids.Customer_id.of_string s))
                  in
                  let status_opt =
                    Option.bind
                      (json_string "status" json)
                      Store.invoice_status_of_string
                  in
                  let currency_opt =
                    Option.bind (json_string "currency" json) (fun s ->
                        Result.to_option (Money.Currency.of_string s))
                  in
                  match (cust_id_opt, status_opt, currency_opt) with
                  | Some scid, Some status, Some currency -> (
                      let subtotal_minor =
                        Option.value ~default:0L (json_int64 "subtotal" json)
                      in
                      let tax_minor =
                        Option.value ~default:0L (json_int64 "tax" json)
                      in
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
                        Option.bind (json_string_or_id "payment_intent" json)
                          (fun s ->
                            Result.to_option (Ids.Payment_intent_id.of_string s))
                      in
                      let stripe_sub_id =
                        Option.bind (json_string_or_id "subscription" json)
                          (fun s ->
                            Result.to_option (Ids.Subscription_id.of_string s))
                      in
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
                      match
                        with_locked_webhook_tx service.pool ~event_id:evt.id
                          (fun tx ->
                            match
                              Store.lock_customer_by_stripe_id_tx tx scid
                            with
                            | None ->
                                Store.mark_webhook_ignored tx ~id:evt.id ~now;
                                Ok Ignored
                            | Some cust -> (
                                let subscription_id =
                                  Option.bind stripe_sub_id (fun sid ->
                                      Option.map
                                        (fun (s : Subscription.t) -> s.id)
                                        (Store.find_subscription_by_stripe_id_tx
                                           tx sid))
                                in
                                let id =
                                  Camavel.Uuid_v7.generate_string
                                    ~clock:service.clock ()
                                in
                                let inv =
                                  Store.upsert_invoice tx ~id
                                    ~customer_id:cust.id ?subscription_id
                                    ~stripe_invoice_id ?stripe_payment_intent_id
                                    ?number ~status ~currency ~subtotal_minor
                                    ~tax_minor ~total_minor ~amount_due_minor
                                    ~amount_paid_minor ?period_start ?period_end
                                    ?due_at ?paid_at ~created_at ()
                                in
                                let hook_opt =
                                  match evt.event_type with
                                  | "invoice.paid" ->
                                      service.hooks.on_invoice_paid
                                  | "invoice.payment_failed" ->
                                      service.hooks.on_payment_failed
                                  | "invoice.payment_action_required" ->
                                      service.hooks.on_payment_action_required
                                  | _ -> None
                                in
                                let hook_res =
                                  match hook_opt with
                                  | None -> Ok ()
                                  | Some fn -> fn tx inv
                                in
                                match hook_res with
                                | Error msg -> Error ("hook_failed", msg)
                                | Ok () ->
                                    Store.mark_webhook_processed tx ~id:evt.id
                                      ~now;
                                    Ok Processed))
                      with
                      | Ok outcome -> Ok outcome
                      | Error err -> Error err)
                  | _ -> Ok (Failed "invalid_invoice_payload"))))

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
        | _ ->
            ignore
              (with_locked_webhook_tx service.pool ~event_id:evt.id (fun tx ->
                   Store.mark_webhook_ignored tx ~id:evt.id
                     ~now:(now_ptime service.clock);
                   Ok Ignored));
            Ok Ignored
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

  let job_spec service =
    let queue =
      match Config.execution_mode (config service) with
      | Config.Jobs_queue { queue } -> queue
      | Config.Inline_in_request -> Config.default_webhook_queue
    in
    Camavel_db.Jobs.make_spec ~name:job_name ~queue ~payload_version:1
      ~max_attempts:5 ~lease_s:60.0
      ~backoff:
        (Camavel_db.Jobs.Exponential
           { base_s = 5.0; max_s = 300.0; jitter = true })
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
                            | _ -> Ok (`Duplicate existing))
                        | `Recorded evt -> (
                            match exec_mode with
                            | Config.Jobs_queue _ ->
                                let job_id =
                                  Camavel_db.Jobs.enqueue tx spec
                                    { event_id = evt.stripe_event_id }
                                in
                                Store.set_webhook_job_id tx ~id:evt.id ~job_id;
                                Ok (`Queued (evt, job_id))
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
    let now = now_ptime service.clock in
    let tombstone =
      "erased:" ^ Camavel.Uuid_v7.generate_string ~clock:service.clock ()
    in
    match
      Camavel_db.Tx.transaction service.pool (fun tx ->
          Ok (Store.unlink_billable tx ~owner ~tombstone ~now))
    with
    | Ok changed -> changed
    | Error () -> false
end
