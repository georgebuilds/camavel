(* MIT License. Deterministic offline Stripe API fake for Camavel Facture.
   Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel Holdings Inc. *)

open Camavel_facture

type item_spec = {
  item_id : Ids.Subscription_item_id.t;
  price_id : Ids.Price_id.t;
  product_id : Ids.Product_id.t;
  billing_scheme : Subscription.billing_scheme;
  meter_event_name : string option;
  quantity : int option;
  current_period_start_s : int64 option;
  current_period_end_s : int64 option;
}

type t = {
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  livemode : bool;
  secret_key : Camavel.Secret.t;
  webhook_secret : Camavel.Secret.t;
  fake : Camavel_http.Client.Fake.handle;
  counter : int ref;
  idempotency_cache : (string, Camavel_http.Client.response) Hashtbl.t;
  customers : (string, Yojson.Safe.t) Hashtbl.t;
  checkouts : (string, Yojson.Safe.t) Hashtbl.t;
  checkout_items : (string, (string * int option) list) Hashtbl.t;
  subscriptions : (string, Yojson.Safe.t) Hashtbl.t;
  invoices : (string, Yojson.Safe.t) Hashtbl.t;
  tax_ids : (string, (string * Yojson.Safe.t) list) Hashtbl.t;
  meter_names : (string, string) Hashtbl.t;
  meter_identifiers : (string, unit) Hashtbl.t;
  meter_events_rev : Yojson.Safe.t list ref;
  portal_sessions_rev : Yojson.Safe.t list ref;
  next_checkout_failure : Camavel_http.Client.Fake.stub_outcome option ref;
  next_expire_failure : Camavel_http.Client.Fake.stub_outcome option ref;
  next_get_failure : Camavel_http.Client.Fake.stub_outcome option ref;
  next_sub_update_failure : Camavel_http.Client.Fake.stub_outcome option ref;
  next_sub_delete_failure : Camavel_http.Client.Fake.stub_outcome option ref;
  next_portal_failure : Camavel_http.Client.Fake.stub_outcome option ref;
  next_meter_failure : Camavel_http.Client.Fake.stub_outcome option ref;
  next_tax_failure : Camavel_http.Client.Fake.stub_outcome option ref;
  pending_update_next_swap : Ids.Invoice_id.t option option ref;
}

let next_seq t =
  incr t.counter;
  !(t.counter)

let now t =
  match Ptime.of_float_s (Eio.Time.now t.clock) with
  | Some p -> p
  | None -> Ptime.epoch

let now_unix_s t = Int64.of_float (Eio.Time.now t.clock)

let parse_form body =
  Uri.query_of_encoded body
  |> List.map (fun (k, vs) -> (k, match vs with v :: _ -> v | [] -> ""))

let form_opt key pairs = List.assoc_opt key pairs

let json_member key = function
  | `Assoc fields -> List.assoc_opt key fields
  | _ -> None

let json_string key obj =
  match json_member key obj with Some (`String s) -> Some s | _ -> None

let json_assoc_replace key value = function
  | `Assoc fields -> `Assoc ((key, value) :: List.remove_assoc key fields)
  | other -> other

let json_int64 key obj =
  match json_member key obj with
  | Some (`Int n) -> Some (Int64.of_int n)
  | Some (`Intlit s) -> Int64.of_string_opt s
  | _ -> None

let json_list key obj =
  match json_member key obj with Some (`List xs) -> xs | _ -> []

let item_spec_to_json (it : item_spec) =
  let opt_int64 k = function
    | Some n -> [ (k, `Intlit (Int64.to_string n)) ]
    | None -> []
  in
  let recurring =
    match it.billing_scheme with
    | Subscription.Licensed -> [ ("usage_type", `String "licensed") ]
    | Subscription.Metered ->
        ("usage_type", `String "metered")
        ::
        (match it.meter_event_name with
        | Some m -> [ ("meter", `String m) ]
        | None -> [])
  in
  `Assoc
    ([
       ("id", `String (Ids.Subscription_item_id.to_string it.item_id));
       ( "price",
         `Assoc
           [
             ("id", `String (Ids.Price_id.to_string it.price_id));
             ("product", `String (Ids.Product_id.to_string it.product_id));
             ("recurring", `Assoc recurring);
           ] );
     ]
    @ (match it.quantity with Some q -> [ ("quantity", `Int q) ] | None -> [])
    @ opt_int64 "current_period_start" it.current_period_start_s
    @ opt_int64 "current_period_end" it.current_period_end_s)

let subscription_json_with_items ~id ~customer_id ?(livemode = false)
    ?(subscription_name = Subscription.default_name) ~status ?(currency = "usd")
    ~items ?trial_end_s ?current_period_start_s ?current_period_end_s
    ?(cancel_at_period_end = false) ?cancel_at_s ?canceled_at_s ?ended_at_s
    ?latest_invoice_id ?default_payment_method ?pending_update () =
  let opt_int64 = function
    | Some n -> `Intlit (Int64.to_string n)
    | None -> `Null
  in
  let opt_str = function Some s -> `String s | None -> `Null in
  `Assoc
    ([
       ("id", `String (Ids.Subscription_id.to_string id));
       ("object", `String "subscription");
       ("customer", `String (Ids.Customer_id.to_string customer_id));
       ("livemode", `Bool livemode);
       ("status", `String status);
       ("currency", `String currency);
       ("cancel_at_period_end", `Bool cancel_at_period_end);
       ("cancel_at", opt_int64 cancel_at_s);
       ("trial_end", opt_int64 trial_end_s);
       ("current_period_start", opt_int64 current_period_start_s);
       ("current_period_end", opt_int64 current_period_end_s);
       ("canceled_at", opt_int64 canceled_at_s);
       ("ended_at", opt_int64 ended_at_s);
       ( "latest_invoice",
         opt_str (Option.map Ids.Invoice_id.to_string latest_invoice_id) );
       ("metadata", `Assoc [ ("subscription_name", `String subscription_name) ]);
       ( "items",
         `Assoc
           [
             ("object", `String "list");
             ("data", `List (List.map item_spec_to_json items));
           ] );
     ]
    @ (match default_payment_method with
      | Some pm -> [ ("default_payment_method", pm) ]
      | None -> [])
    @
    match pending_update with
    | Some pu -> [ ("pending_update", pu) ]
    | None -> [])

let subscription_json ~id ~customer_id ?(livemode = false)
    ?(subscription_name = Subscription.default_name) ~status ?(currency = "usd")
    ?(price_id = Ids.Price_id.of_string_exn "price_default_monthly")
    ?(product_id = Ids.Product_id.of_string_exn "prod_default")
    ?(item_id = Ids.Subscription_item_id.of_string_exn "si_default_1")
    ?(quantity = 1) ?trial_end_s ?current_period_start_s ?current_period_end_s
    ?(cancel_at_period_end = false) ?canceled_at_s ?ended_at_s
    ?latest_invoice_id () =
  subscription_json_with_items ~id ~customer_id ~livemode ~subscription_name
    ~status ~currency
    ~items:
      [
        {
          item_id;
          price_id;
          product_id;
          billing_scheme = Subscription.Licensed;
          meter_event_name = None;
          quantity = Some quantity;
          current_period_start_s;
          current_period_end_s;
        };
      ]
    ?trial_end_s ?current_period_start_s ?current_period_end_s
    ~cancel_at_period_end ?canceled_at_s ?ended_at_s ?latest_invoice_id ()

let respond_not_found msg =
  Camavel_http.Client.Fake.Respond
    (Camavel_http.Client.Fake.json_response
       ~status:Camavel_http.Status.not_found
       (`Assoc
          [
            ( "error",
              `Assoc
                [
                  ("type", `String "invalid_request_error");
                  ("code", `String "resource_missing");
                  ("message", `String msg);
                ] );
          ]))

let invoice_json ~id ~customer_id ?subscription_id ?payment_intent_id
    ?(livemode = false) ?number ~status ?(currency = "usd")
    ?(subtotal_minor = 2900L) ?(tax_minor = 0L) ?total_minor ?amount_due_minor
    ?amount_paid_minor ?hosted_invoice_url ?invoice_pdf ?receipt_url
    ?period_start_s ?period_end_s ?due_date_s ?paid_at_s ?created_s () =
  let total_minor =
    Option.value ~default:(Int64.add subtotal_minor tax_minor) total_minor
  in
  let amount_due_minor =
    Option.value
      ~default:(if String.equal status "paid" then 0L else total_minor)
      amount_due_minor
  in
  let amount_paid_minor =
    Option.value
      ~default:(if String.equal status "paid" then total_minor else 0L)
      amount_paid_minor
  in
  let opt_int64 k = function
    | Some n -> [ (k, `Intlit (Int64.to_string n)) ]
    | None -> []
  in
  let opt_str k = function Some s -> [ (k, `String s) ] | None -> [] in
  `Assoc
    ([
       ("id", `String (Ids.Invoice_id.to_string id));
       ("object", `String "invoice");
       ("customer", `String (Ids.Customer_id.to_string customer_id));
       ("livemode", `Bool livemode);
       ("status", `String status);
       ("currency", `String currency);
       ("subtotal", `Intlit (Int64.to_string subtotal_minor));
       ("tax", `Intlit (Int64.to_string tax_minor));
       ("total", `Intlit (Int64.to_string total_minor));
       ("amount_due", `Intlit (Int64.to_string amount_due_minor));
       ("amount_paid", `Intlit (Int64.to_string amount_paid_minor));
     ]
    @ opt_str "number" number
    @ opt_str "subscription"
        (Option.map Ids.Subscription_id.to_string subscription_id)
    @ opt_str "payment_intent"
        (Option.map Ids.Payment_intent_id.to_string payment_intent_id)
    @ opt_str "hosted_invoice_url" hosted_invoice_url
    @ opt_str "invoice_pdf" invoice_pdf
    @ (match receipt_url with
      | Some u ->
          [
            ( "payments",
              `Assoc
                [
                  ("object", `String "list");
                  ( "data",
                    `List
                      [
                        `Assoc
                          [
                            ("object", `String "invoice_payment");
                            ( "payment",
                              `Assoc
                                [
                                  ("type", `String "charge");
                                  ( "charge",
                                    `Assoc
                                      [
                                        ("id", `String "ch_fake_receipt");
                                        ("object", `String "charge");
                                        ("receipt_url", `String u);
                                      ] );
                                ] );
                          ];
                      ] );
                ] );
          ]
      | None -> [])
    @ opt_int64 "period_start" period_start_s
    @ opt_int64 "period_end" period_end_s
    @ opt_int64 "due_date" due_date_s
    @ opt_int64 "created" created_s
    @
    match paid_at_s with
    | Some ts ->
        [
          ( "status_transitions",
            `Assoc [ ("paid_at", `Intlit (Int64.to_string ts)) ] );
        ]
    | None -> [])

let respond_invalid_request ?(code = "parameter_invalid_empty") msg =
  Camavel_http.Client.Fake.Respond
    (Camavel_http.Client.Fake.json_response
       ~status:Camavel_http.Status.bad_request
       (`Assoc
          [
            ( "error",
              `Assoc
                [
                  ("type", `String "invalid_request_error");
                  ("code", `String code);
                  ("message", `String msg);
                ] );
          ]))

let handle_request t (req : Camavel_http.Client.recorded_request) =
  let uri = Uri.of_string req.url in
  let path = Uri.path uri in
  let idem_key = Camavel_http.Headers.get req.headers "idempotency-key" in
  let cache_lookup () =
    match idem_key with
    | Some k -> Hashtbl.find_opt t.idempotency_cache (path ^ ":" ^ k)
    | None -> None
  in
  let cache_store resp =
    Option.iter
      (fun k -> Hashtbl.replace t.idempotency_cache (path ^ ":" ^ k) resp)
      idem_key;
    Camavel_http.Client.Fake.Respond resp
  in
  let maybe_fail_get f =
    match !(t.next_get_failure) with
    | Some outcome ->
        t.next_get_failure := None;
        outcome
    | None -> f ()
  in
  match (req.meth, path) with
  | Camavel_http.Method.POST, "/v1/customers" -> (
      match cache_lookup () with
      | Some resp -> Camavel_http.Client.Fake.Respond resp
      | None ->
          let fields = parse_form req.body in
          let cid = Printf.sprintf "cus_fake_%04d" (next_seq t) in
          let email =
            Option.value ~default:"test@example.test" (form_opt "email" fields)
          in
          let json =
            `Assoc
              [
                ("id", `String cid);
                ("object", `String "customer");
                ("livemode", `Bool t.livemode);
                ("email", `String email);
                ("tax_exempt", `String "none");
              ]
          in
          Hashtbl.replace t.customers cid json;
          cache_store (Camavel_http.Client.Fake.json_response json))
  | Camavel_http.Method.POST, "/v1/checkout/sessions" -> (
      match !(t.next_checkout_failure) with
      | Some outcome ->
          t.next_checkout_failure := None;
          outcome
      | None -> (
          match cache_lookup () with
          | Some resp -> Camavel_http.Client.Fake.Respond resp
          | None ->
              let fields = parse_form req.body in
              let csid =
                Printf.sprintf "cs_%s_%04d"
                  (if t.livemode then "live" else "test")
                  (next_seq t)
              in
              let mode =
                Option.value ~default:"payment" (form_opt "mode" fields)
              in
              let customer =
                Option.value ~default:"" (form_opt "customer" fields)
              in
              let auto_tax_enabled =
                form_opt "automatic_tax[enabled]" fields = Some "true"
              in
              let tax_id_enabled =
                form_opt "tax_id_collection[enabled]" fields = Some "true"
              in
              let update_addr_auto =
                form_opt "customer_update[address]" fields = Some "auto"
              in
              let update_name_auto =
                form_opt "customer_update[name]" fields = Some "auto"
              in
              if
                String.length customer > 0
                && auto_tax_enabled && not update_addr_auto
              then
                respond_invalid_request
                  "automatic_tax[enabled]=true with an existing customer \
                   requires customer_update[address]=auto"
              else if
                String.length customer > 0
                && tax_id_enabled && not update_name_auto
              then
                respond_invalid_request
                  "tax_id_collection[enabled]=true with an existing customer \
                   requires customer_update[name]=auto"
              else
                let sub_name =
                  Option.value ~default:Subscription.default_name
                    (form_opt "subscription_data[metadata][subscription_name]"
                       fields)
                in
                let line_items_parsed =
                  let rec collect idx acc =
                    match
                      form_opt
                        (Printf.sprintf "line_items[%d][price]" idx)
                        fields
                    with
                    | Some p ->
                        let q =
                          Option.bind
                            (form_opt
                               (Printf.sprintf "line_items[%d][quantity]" idx)
                               fields)
                            int_of_string_opt
                        in
                        collect (idx + 1) ((p, q) :: acc)
                    | None -> List.rev acc
                  in
                  collect 0 []
                in
                let price_s =
                  Option.value ~default:"price_default_monthly"
                    (form_opt "line_items[0][price]" fields)
                in
                let qty =
                  Option.bind
                    (form_opt "line_items[0][quantity]" fields)
                    int_of_string_opt
                  |> Option.value ~default:1
                in
                let inline_unit =
                  Option.bind
                    (form_opt "line_items[0][price_data][unit_amount]" fields)
                    Int64.of_string_opt
                in
                let inline_curr =
                  Option.value ~default:"usd"
                    (form_opt "line_items[0][price_data][currency]" fields)
                in
                let amount_total =
                  match inline_unit with
                  | Some u -> Int64.mul u (Int64.of_int qty)
                  | None -> Int64.mul 2900L (Int64.of_int qty)
                in
                let client_ref = form_opt "client_reference_id" fields in
                let reservation_id =
                  form_opt "metadata[reservation_id]" fields
                in
                let trial_days =
                  Option.bind
                    (form_opt "subscription_data[trial_period_days]" fields)
                    int_of_string_opt
                in
                let json =
                  `Assoc
                    ([
                       ("id", `String csid);
                       ("object", `String "checkout.session");
                       ("livemode", `Bool t.livemode);
                       ("mode", `String mode);
                       ("status", `String "open");
                       ("payment_status", `String "unpaid");
                       ("customer", `String customer);
                       ("currency", `String inline_curr);
                       ("amount_total", `Intlit (Int64.to_string amount_total));
                       ( "url",
                         `String ("https://checkout.stripe.com/c/pay/" ^ csid)
                       );
                       ( "metadata",
                         `Assoc
                           ((match reservation_id with
                              | Some r -> [ ("reservation_id", `String r) ]
                              | None -> [])
                           @ [
                               ("subscription_name", `String sub_name);
                               ("price_id", `String price_s);
                               ("quantity", `String (string_of_int qty));
                             ]
                           @
                           match trial_days with
                           | Some d ->
                               [ ("trial_days", `String (string_of_int d)) ]
                           | None -> []) );
                     ]
                    @
                    match client_ref with
                    | Some r -> [ ("client_reference_id", `String r) ]
                    | None -> [])
                in
                Hashtbl.replace t.checkouts csid json;
                if line_items_parsed <> [] then
                  Hashtbl.replace t.checkout_items csid line_items_parsed;
                cache_store (Camavel_http.Client.Fake.json_response json)))
  | Camavel_http.Method.POST, p
    when String.starts_with ~prefix:"/v1/checkout/sessions/" p
         && String.ends_with ~suffix:"/expire" p -> (
      let id = String.sub p 22 (String.length p - 22 - 7) in
      match (!(t.next_expire_failure), Hashtbl.find_opt t.checkouts id) with
      | Some outcome, _ ->
          t.next_expire_failure := None;
          outcome
      | None, None -> respond_not_found ("No such checkout.session: " ^ id)
      | None, Some (`Assoc fields)
        when List.assoc_opt "status" fields = Some (`String "open") ->
          let json =
            `Assoc fields
            |> json_assoc_replace "status" (`String "expired")
            |> json_assoc_replace "url" `Null
          in
          Hashtbl.replace t.checkouts id json;
          Camavel_http.Client.Fake.Respond
            (Camavel_http.Client.Fake.json_response json)
      | None, Some _ ->
          respond_invalid_request ~code:"checkout_session_not_open"
            "Only Checkout Sessions with a status in [\"open\"] can be expired."
      )
  | Camavel_http.Method.POST, "/v1/billing_portal/sessions" -> (
      match !(t.next_portal_failure) with
      | Some outcome ->
          t.next_portal_failure := None;
          outcome
      | None -> (
          match cache_lookup () with
          | Some resp -> Camavel_http.Client.Fake.Respond resp
          | None ->
              let fields = parse_form req.body in
              let customer =
                Option.value ~default:"" (form_opt "customer" fields)
              in
              let return_url =
                Option.value ~default:"" (form_opt "return_url" fields)
              in
              let configuration = form_opt "configuration" fields in
              let flow_type = form_opt "flow_data[type]" fields in
              let bps_id =
                Printf.sprintf "bps_%s_%04d"
                  (if t.livemode then "live" else "test")
                  (next_seq t)
              in
              let json =
                `Assoc
                  ([
                     ("id", `String bps_id);
                     ("object", `String "billing_portal.session");
                     ("livemode", `Bool t.livemode);
                     ("customer", `String customer);
                     ("return_url", `String return_url);
                     ( "url",
                       `String ("https://billing.stripe.com/p/session/" ^ bps_id)
                     );
                   ]
                  @ (match configuration with
                    | Some c -> [ ("configuration", `String c) ]
                    | None -> [])
                  @
                  match flow_type with
                  | Some ft -> [ ("flow", `Assoc [ ("type", `String ft) ]) ]
                  | None -> [])
              in
              t.portal_sessions_rev := json :: !(t.portal_sessions_rev);
              cache_store (Camavel_http.Client.Fake.json_response json)))
  | Camavel_http.Method.POST, p
    when String.starts_with ~prefix:"/v1/subscriptions/" p -> (
      match !(t.next_sub_update_failure) with
      | Some outcome ->
          t.next_sub_update_failure := None;
          outcome
      | None -> (
          match cache_lookup () with
          | Some resp -> Camavel_http.Client.Fake.Respond resp
          | None -> (
              let id = String.sub p 18 (String.length p - 18) in
              match Hashtbl.find_opt t.subscriptions id with
              | None -> respond_not_found ("No such subscription: " ^ id)
              | Some existing ->
                  let fields = parse_form req.body in
                  let has_cape =
                    Option.is_some (form_opt "cancel_at_period_end" fields)
                  in
                  let has_cancel_at =
                    Option.is_some (form_opt "cancel_at" fields)
                  in
                  if has_cape && has_cancel_at then
                    respond_invalid_request
                      "You cannot specify both cancel_at and \
                       cancel_at_period_end."
                  else
                    let now_s = now_unix_s t in
                    let payment_behavior = form_opt "payment_behavior" fields in
                    let updated =
                      match
                        (!(t.pending_update_next_swap), payment_behavior)
                      with
                      | Some inv_opt, Some "pending_if_incomplete" ->
                          t.pending_update_next_swap := None;
                          let j =
                            json_assoc_replace "pending_update"
                              (`Assoc
                                 [
                                   ( "expires_at",
                                     `Intlit
                                       (Int64.to_string
                                          (Int64.add now_s 82_800L)) );
                                 ])
                              existing
                          in
                          let j =
                            match inv_opt with
                            | Some inv_id ->
                                json_assoc_replace "latest_invoice"
                                  (`String (Ids.Invoice_id.to_string inv_id))
                                  j
                            | None -> j
                          in
                          j
                      | _ ->
                          let current_items =
                            match json_member "items" existing with
                            | Some items_obj -> json_list "data" items_obj
                            | None -> []
                          in
                          let rec apply_indexed idx items =
                            let k_id = Printf.sprintf "items[%d][id]" idx in
                            let k_price =
                              Printf.sprintf "items[%d][price]" idx
                            in
                            let k_qty =
                              Printf.sprintf "items[%d][quantity]" idx
                            in
                            let k_del =
                              Printf.sprintf "items[%d][deleted]" idx
                            in
                            match
                              ( form_opt k_id fields,
                                form_opt k_price fields,
                                form_opt k_qty fields,
                                form_opt k_del fields )
                            with
                            | None, None, None, None -> items
                            | Some item_id, _, _, Some "true" ->
                                let remaining =
                                  List.filter
                                    (fun it ->
                                      json_string "id" it <> Some item_id)
                                    items
                                in
                                apply_indexed (idx + 1) remaining
                            | Some item_id, price_opt, qty_opt, _ ->
                                let updated_items =
                                  List.map
                                    (fun it ->
                                      if json_string "id" it <> Some item_id
                                      then it
                                      else
                                        let it =
                                          match price_opt with
                                          | None -> it
                                          | Some new_price ->
                                              let price_obj =
                                                match
                                                  json_member "price" it
                                                with
                                                | Some (`Assoc _ as po) ->
                                                    json_assoc_replace "id"
                                                      (`String new_price) po
                                                | _ ->
                                                    `Assoc
                                                      [
                                                        ("id", `String new_price);
                                                        ( "product",
                                                          `String "prod_default"
                                                        );
                                                        ( "recurring",
                                                          `Assoc
                                                            [
                                                              ( "usage_type",
                                                                `String
                                                                  "licensed" );
                                                            ] );
                                                      ]
                                              in
                                              json_assoc_replace "price"
                                                price_obj it
                                        in
                                        match
                                          Option.bind qty_opt int_of_string_opt
                                        with
                                        | Some q ->
                                            json_assoc_replace "quantity"
                                              (`Int q) it
                                        | None -> it)
                                    items
                                in
                                apply_indexed (idx + 1) updated_items
                            | None, Some new_price, qty_opt, _ ->
                                let new_item_id =
                                  Printf.sprintf "si_fake_%04d" (next_seq t)
                                in
                                let qty =
                                  Option.bind qty_opt int_of_string_opt
                                  |> Option.value ~default:1
                                in
                                let ps =
                                  json_int64 "current_period_start" existing
                                  |> Option.value ~default:now_s
                                in
                                let pe =
                                  json_int64 "current_period_end" existing
                                  |> Option.value
                                       ~default:
                                         (Int64.add now_s
                                            (Int64.of_int (30 * 86_400)))
                                in
                                let new_item =
                                  `Assoc
                                    [
                                      ("id", `String new_item_id);
                                      ("quantity", `Int qty);
                                      ( "current_period_start",
                                        `Intlit (Int64.to_string ps) );
                                      ( "current_period_end",
                                        `Intlit (Int64.to_string pe) );
                                      ( "price",
                                        `Assoc
                                          [
                                            ("id", `String new_price);
                                            ("product", `String "prod_default");
                                            ( "recurring",
                                              `Assoc
                                                [
                                                  ( "usage_type",
                                                    `String "licensed" );
                                                ] );
                                          ] );
                                    ]
                                in
                                apply_indexed (idx + 1) (items @ [ new_item ])
                            | None, None, _, _ -> apply_indexed (idx + 1) items
                          in
                          let next_items = apply_indexed 0 current_items in
                          let next_items, j =
                            match
                              form_opt "billing_cycle_anchor[type]" fields
                            with
                            | Some "now" ->
                                let new_end =
                                  Int64.add now_s (Int64.of_int (30 * 86_400))
                                in
                                let stamped_items =
                                  List.map
                                    (fun it ->
                                      it
                                      |> json_assoc_replace
                                           "current_period_start"
                                           (`Intlit (Int64.to_string now_s))
                                      |> json_assoc_replace "current_period_end"
                                           (`Intlit (Int64.to_string new_end)))
                                    next_items
                                in
                                let j =
                                  existing
                                  |> json_assoc_replace "current_period_start"
                                       (`Intlit (Int64.to_string now_s))
                                  |> json_assoc_replace "current_period_end"
                                       (`Intlit (Int64.to_string new_end))
                                in
                                (stamped_items, j)
                            | _ -> (next_items, existing)
                          in
                          let j =
                            json_assoc_replace "items"
                              (`Assoc
                                 [
                                   ("object", `String "list");
                                   ("data", `List next_items);
                                 ])
                              j
                          in
                          let j =
                            match form_opt "cancel_at_period_end" fields with
                            | Some "true" ->
                                j
                                |> json_assoc_replace "cancel_at_period_end"
                                     (`Bool true)
                                |> json_assoc_replace "canceled_at"
                                     (`Intlit (Int64.to_string now_s))
                            | Some "false" ->
                                j
                                |> json_assoc_replace "cancel_at_period_end"
                                     (`Bool false)
                                |> json_assoc_replace "cancel_at" `Null
                                |> json_assoc_replace "canceled_at" `Null
                            | _ -> j
                          in
                          let j =
                            match form_opt "cancel_at" fields with
                            | Some "" ->
                                j
                                |> json_assoc_replace "cancel_at" `Null
                                |> json_assoc_replace "canceled_at" `Null
                                |> json_assoc_replace "cancel_at_period_end"
                                     (`Bool false)
                            | Some raw -> (
                                match Int64.of_string_opt raw with
                                | Some ts ->
                                    j
                                    |> json_assoc_replace "cancel_at"
                                         (`Intlit (Int64.to_string ts))
                                    |> json_assoc_replace "cancel_at_period_end"
                                         (`Bool false)
                                    |> json_assoc_replace "canceled_at"
                                         (`Intlit (Int64.to_string now_s))
                                | None -> j)
                            | None -> j
                          in
                          let j =
                            match form_opt "trial_end" fields with
                            | Some "now" ->
                                j
                                |> json_assoc_replace "trial_end"
                                     (`Intlit (Int64.to_string now_s))
                                |> json_assoc_replace "status"
                                     (`String "active")
                            | Some raw -> (
                                match Int64.of_string_opt raw with
                                | Some ts ->
                                    j
                                    |> json_assoc_replace "trial_end"
                                         (`Intlit (Int64.to_string ts))
                                | None -> j)
                            | None -> j
                          in
                          j
                    in
                    Hashtbl.replace t.subscriptions id updated;
                    cache_store (Camavel_http.Client.Fake.json_response updated)
              )))
  | Camavel_http.Method.DELETE, p
    when String.starts_with ~prefix:"/v1/subscriptions/" p -> (
      match !(t.next_sub_delete_failure) with
      | Some outcome ->
          t.next_sub_delete_failure := None;
          outcome
      | None -> (
          let id = String.sub p 18 (String.length p - 18) in
          match Hashtbl.find_opt t.subscriptions id with
          | None -> respond_not_found ("No such subscription: " ^ id)
          | Some existing ->
              let now_s = now_unix_s t in
              let updated =
                existing
                |> json_assoc_replace "status" (`String "canceled")
                |> json_assoc_replace "cancel_at_period_end" (`Bool false)
                |> json_assoc_replace "cancel_at" `Null
                |> json_assoc_replace "canceled_at"
                     (`Intlit (Int64.to_string now_s))
                |> json_assoc_replace "ended_at"
                     (`Intlit (Int64.to_string now_s))
              in
              Hashtbl.replace t.subscriptions id updated;
              Camavel_http.Client.Fake.Respond
                (Camavel_http.Client.Fake.json_response updated)))
  | Camavel_http.Method.GET, p
    when String.starts_with ~prefix:"/v1/checkout/sessions/" p ->
      maybe_fail_get (fun () ->
          let id = String.sub p 22 (String.length p - 22) in
          match Hashtbl.find_opt t.checkouts id with
          | Some json ->
              Camavel_http.Client.Fake.Respond
                (Camavel_http.Client.Fake.json_response json)
          | None -> respond_not_found ("No such checkout.session: " ^ id))
  | Camavel_http.Method.GET, p
    when String.starts_with ~prefix:"/v1/subscriptions/" p ->
      maybe_fail_get (fun () ->
          let id = String.sub p 18 (String.length p - 18) in
          match Hashtbl.find_opt t.subscriptions id with
          | Some json ->
              Camavel_http.Client.Fake.Respond
                (Camavel_http.Client.Fake.json_response json)
          | None -> respond_not_found ("No such subscription: " ^ id))
  | Camavel_http.Method.GET, p
    when String.starts_with ~prefix:"/v1/billing/meters/" p -> (
      let id = Filename.basename p in
      match Hashtbl.find_opt t.meter_names id with
      | None -> respond_not_found ("No such meter: " ^ id)
      | Some name ->
          Camavel_http.Client.Fake.Respond
            (Camavel_http.Client.Fake.json_response
               (`Assoc [ ("id", `String id); ("event_name", `String name) ])))
  | Camavel_http.Method.GET, "/v1/subscriptions" ->
      maybe_fail_get (fun () ->
          let cust_filter = Uri.get_query_param uri "customer" in
          let limit =
            Option.bind (Uri.get_query_param uri "limit") int_of_string_opt
            |> Option.value ~default:100
          in
          let matching =
            Hashtbl.fold
              (fun _id json acc ->
                match cust_filter with
                | None -> json :: acc
                | Some cid ->
                    if json_string "customer" json = Some cid then json :: acc
                    else acc)
              t.subscriptions []
            |> List.sort (fun a b ->
                String.compare
                  (Option.value ~default:"" (json_string "id" a))
                  (Option.value ~default:"" (json_string "id" b)))
          in
          let rec take n acc = function
            | [] -> List.rev acc
            | _ when n <= 0 -> List.rev acc
            | x :: xs -> take (n - 1) (x :: acc) xs
          in
          Camavel_http.Client.Fake.Respond
            (Camavel_http.Client.Fake.json_response
               (`Assoc
                  [
                    ("object", `String "list");
                    ("data", `List (take limit [] matching));
                  ])))
  | Camavel_http.Method.GET, "/v1/invoices" ->
      maybe_fail_get (fun () ->
          let cust_filter = Uri.get_query_param uri "customer" in
          let limit =
            Option.bind (Uri.get_query_param uri "limit") int_of_string_opt
            |> Option.value ~default:25
          in
          let matching =
            Hashtbl.fold
              (fun _id json acc ->
                match cust_filter with
                | None -> json :: acc
                | Some cid ->
                    if json_string "customer" json = Some cid then json :: acc
                    else acc)
              t.invoices []
            |> List.sort (fun a b ->
                String.compare
                  (Option.value ~default:"" (json_string "id" a))
                  (Option.value ~default:"" (json_string "id" b)))
          in
          let rec take n acc = function
            | [] -> List.rev acc
            | _ when n <= 0 -> List.rev acc
            | x :: xs -> take (n - 1) (x :: acc) xs
          in
          Camavel_http.Client.Fake.Respond
            (Camavel_http.Client.Fake.json_response
               (`Assoc
                  [
                    ("object", `String "list");
                    ("data", `List (take limit [] matching));
                  ])))
  | Camavel_http.Method.POST, "/v1/billing/meter_events" -> (
      match !(t.next_meter_failure) with
      | Some outcome ->
          t.next_meter_failure := None;
          outcome
      | None -> (
          match cache_lookup () with
          | Some resp -> Camavel_http.Client.Fake.Respond resp
          | None -> (
              let fields = parse_form req.body in
              let event_name =
                Option.map String.trim (form_opt "event_name" fields)
              in
              let identifier =
                Option.map String.trim (form_opt "identifier" fields)
              in
              let cust_id = form_opt "payload[stripe_customer_id]" fields in
              let raw_value = form_opt "payload[value]" fields in
              let raw_ts = form_opt "timestamp" fields in
              let now_s = now_unix_s t in
              match (event_name, identifier, cust_id, raw_value) with
              | Some en, Some ident, Some cid, Some v_str
                when String.length en > 0
                     && String.length ident > 0
                     && String.length cid > 0 -> (
                  if Hashtbl.mem t.meter_identifiers ident then
                    respond_invalid_request
                      ~code:"meter_event_duplicate_identifier"
                      ("An event with identifier " ^ ident ^ " already exists.")
                  else if not (Hashtbl.mem t.customers cid) then
                    respond_not_found ("No such customer: " ^ cid)
                  else
                    match Int64.of_string_opt v_str with
                    | None ->
                        respond_invalid_request
                          "payload[value] must be a valid integer"
                    | Some v when Int64.compare v 0L < 0 ->
                        respond_invalid_request
                          "payload[value] must be non-negative"
                    | Some v -> (
                        let ts_res =
                          match raw_ts with
                          | None -> Ok now_s
                          | Some s -> (
                              match Int64.of_string_opt s with
                              | None -> Error "timestamp must be a unix integer"
                              | Some ts_s ->
                                  let min_s =
                                    Int64.sub now_s (Int64.of_int (35 * 86_400))
                                  in
                                  let max_s = Int64.add now_s 300L in
                                  if
                                    Int64.compare ts_s min_s < 0
                                    || Int64.compare ts_s max_s > 0
                                  then
                                    Error
                                      "timestamp outside 35-day backdate or \
                                       5-minute future window"
                                  else Ok ts_s)
                        in
                        match ts_res with
                        | Error msg -> respond_invalid_request msg
                        | Ok ts_s ->
                            let json =
                              `Assoc
                                [
                                  ("object", `String "billing.meter_event");
                                  ("event_name", `String en);
                                  ("identifier", `String ident);
                                  ("livemode", `Bool t.livemode);
                                  ("timestamp", `Intlit (Int64.to_string ts_s));
                                  ( "payload",
                                    `Assoc
                                      [
                                        ("stripe_customer_id", `String cid);
                                        ("value", `String (Int64.to_string v));
                                      ] );
                                ]
                            in
                            Hashtbl.replace t.meter_identifiers ident ();
                            t.meter_events_rev := json :: !(t.meter_events_rev);
                            cache_store
                              (Camavel_http.Client.Fake.json_response json)))
              | _ ->
                  respond_invalid_request
                    "Missing required meter event fields (event_name, \
                     identifier, payload[stripe_customer_id], payload[value])"))
      )
  | Camavel_http.Method.POST, p
    when String.starts_with ~prefix:"/v1/customers/" p
         && String.ends_with ~suffix:"/tax_ids" p -> (
      match !(t.next_tax_failure) with
      | Some outcome ->
          t.next_tax_failure := None;
          outcome
      | None -> (
          match cache_lookup () with
          | Some resp -> Camavel_http.Client.Fake.Respond resp
          | None -> (
              let cid =
                Uri.pct_decode (String.sub p 14 (String.length p - 14 - 8))
              in
              if not (Hashtbl.mem t.customers cid) then
                respond_not_found ("No such customer: " ^ cid)
              else
                let fields = parse_form req.body in
                match (form_opt "type" fields, form_opt "value" fields) with
                | Some tax_type, Some value
                  when String.length (String.trim tax_type) > 0
                       && String.length (String.trim value) > 0 ->
                    let txi = Printf.sprintf "txi_fake_%04d" (next_seq t) in
                    let country =
                      if String.length value >= 2 then
                        Some (String.uppercase_ascii (String.sub value 0 2))
                      else None
                    in
                    let json =
                      `Assoc
                        ([
                           ("id", `String txi);
                           ("object", `String "tax_id");
                           ("customer", `String cid);
                           ("livemode", `Bool t.livemode);
                           ("type", `String tax_type);
                           ("value", `String value);
                           ( "verification",
                             `Assoc [ ("status", `String "pending") ] );
                         ]
                        @
                        match country with
                        | Some c -> [ ("country", `String c) ]
                        | None -> [])
                    in
                    let prev =
                      Option.value ~default:[] (Hashtbl.find_opt t.tax_ids cid)
                    in
                    Hashtbl.replace t.tax_ids cid (prev @ [ (txi, json) ]);
                    cache_store (Camavel_http.Client.Fake.json_response json)
                | _ ->
                    respond_invalid_request
                      "Missing required Tax ID fields: type and value")))
  | Camavel_http.Method.GET, p
    when String.starts_with ~prefix:"/v1/customers/" p
         && String.ends_with ~suffix:"/tax_ids" p -> (
      match !(t.next_tax_failure) with
      | Some outcome ->
          t.next_tax_failure := None;
          outcome
      | None ->
          maybe_fail_get (fun () ->
              let cid =
                Uri.pct_decode (String.sub p 14 (String.length p - 14 - 8))
              in
              if not (Hashtbl.mem t.customers cid) then
                respond_not_found ("No such customer: " ^ cid)
              else
                let limit =
                  Option.bind
                    (Uri.get_query_param uri "limit")
                    int_of_string_opt
                  |> Option.value ~default:25
                in
                let rows =
                  Option.value ~default:[] (Hashtbl.find_opt t.tax_ids cid)
                  |> List.map snd
                in
                let rec take n acc = function
                  | [] -> List.rev acc
                  | _ when n <= 0 -> List.rev acc
                  | x :: xs -> take (n - 1) (x :: acc) xs
                in
                Camavel_http.Client.Fake.Respond
                  (Camavel_http.Client.Fake.json_response
                     (`Assoc
                        [
                          ("object", `String "list");
                          ("data", `List (take limit [] rows));
                        ]))))
  | Camavel_http.Method.DELETE, p
    when String.starts_with ~prefix:"/v1/customers/" p -> (
      match !(t.next_tax_failure) with
      | Some outcome ->
          t.next_tax_failure := None;
          outcome
      | None -> (
          let rest = String.sub p 14 (String.length p - 14) in
          match String.split_on_char '/' rest with
          | [ cid_enc; "tax_ids"; txi_enc ] ->
              let cid = Uri.pct_decode cid_enc in
              let txi = Uri.pct_decode txi_enc in
              let rows =
                Option.value ~default:[] (Hashtbl.find_opt t.tax_ids cid)
              in
              if not (List.exists (fun (id, _) -> String.equal id txi) rows)
              then respond_not_found ("No such tax_id: " ^ txi)
              else (
                Hashtbl.replace t.tax_ids cid
                  (List.filter (fun (id, _) -> not (String.equal id txi)) rows);
                Camavel_http.Client.Fake.Respond
                  (Camavel_http.Client.Fake.json_response
                     (`Assoc
                        [
                          ("id", `String txi);
                          ("object", `String "tax_id");
                          ("deleted", `Bool true);
                        ])))
          | _ -> respond_not_found ("Unhandled fake Stripe endpoint: " ^ path)))
  | Camavel_http.Method.POST, p
    when String.starts_with ~prefix:"/v1/customers/" p -> (
      match !(t.next_tax_failure) with
      | Some outcome ->
          t.next_tax_failure := None;
          outcome
      | None -> (
          match cache_lookup () with
          | Some resp -> Camavel_http.Client.Fake.Respond resp
          | None -> (
              let cid =
                Uri.pct_decode (String.sub p 14 (String.length p - 14))
              in
              match Hashtbl.find_opt t.customers cid with
              | None -> respond_not_found ("No such customer: " ^ cid)
              | Some existing -> (
                  let fields = parse_form req.body in
                  match form_opt "tax_exempt" fields with
                  | Some (("none" | "exempt" | "reverse") as te) ->
                      let updated =
                        json_assoc_replace "tax_exempt" (`String te) existing
                      in
                      Hashtbl.replace t.customers cid updated;
                      cache_store
                        (Camavel_http.Client.Fake.json_response updated)
                  | Some other ->
                      respond_invalid_request
                        ("Invalid tax_exempt value: " ^ other)
                  | None ->
                      cache_store
                        (Camavel_http.Client.Fake.json_response existing)))))
  | Camavel_http.Method.GET, p
    when String.starts_with ~prefix:"/v1/customers/" p ->
      maybe_fail_get (fun () ->
          let id = Uri.pct_decode (String.sub p 14 (String.length p - 14)) in
          match Hashtbl.find_opt t.customers id with
          | Some json ->
              Camavel_http.Client.Fake.Respond
                (Camavel_http.Client.Fake.json_response json)
          | None -> respond_not_found ("No such customer: " ^ id))
  | Camavel_http.Method.GET, p when String.starts_with ~prefix:"/v1/invoices/" p
    ->
      maybe_fail_get (fun () ->
          let id = Uri.pct_decode (String.sub p 13 (String.length p - 13)) in
          match Hashtbl.find_opt t.invoices id with
          | Some json ->
              let expand_vals =
                List.filter_map
                  (fun (k, vs) ->
                    if String.equal k "expand[]" then Some vs else None)
                  (Uri.query uri)
                |> List.concat
              in
              let expanded_charge =
                List.mem "payments.data.payment.charge" expand_vals
              in
              let out_json =
                if expanded_charge then json
                else
                  match json with
                  | `Assoc fields ->
                      let strip_payments = function
                        | "payments", `Assoc pfields ->
                            let data =
                              match List.assoc_opt "data" pfields with
                              | Some (`List items) ->
                                  `List
                                    (List.map
                                       (function
                                         | `Assoc ifields ->
                                             `Assoc
                                               (List.map
                                                  (function
                                                    | "payment", `Assoc payf ->
                                                        ( "payment",
                                                          `Assoc
                                                            (List.map
                                                               (function
                                                                 | ( "charge",
                                                                     `Assoc _ )
                                                                   ->
                                                                     ( "charge",
                                                                       `String
                                                                         "ch_fake_receipt"
                                                                     )
                                                                 | kv -> kv)
                                                               payf) )
                                                    | kv -> kv)
                                                  ifields)
                                         | other -> other)
                                       items)
                              | Some other -> other
                              | None -> `List []
                            in
                            ( "payments",
                              `Assoc
                                (List.map
                                   (function
                                     | "data", _ -> ("data", data) | kv -> kv)
                                   pfields) )
                        | kv -> kv
                      in
                      `Assoc (List.map strip_payments fields)
                  | other -> other
              in
              Camavel_http.Client.Fake.Respond
                (Camavel_http.Client.Fake.json_response out_json)
          | None -> respond_not_found ("No such invoice: " ^ id))
  | _ -> respond_not_found ("Unhandled fake Stripe endpoint: " ^ path)

let create ~clock ?(livemode = false) ?secret_key ?webhook_secret () =
  let secret_key =
    match secret_key with
    | Some s -> s
    | None ->
        let raw =
          if livemode then "sk_live_camavel_facture_offline_key"
          else "sk_test_camavel_facture_offline_key"
        in
        Result.get_ok (Camavel.Secret.of_nonempty_token raw)
  in
  let webhook_secret =
    match webhook_secret with
    | Some s -> s
    | None ->
        Result.get_ok
          (Camavel.Secret.of_nonempty_token
             "whsec_camavel_facture_offline_secret")
  in
  let fake = Camavel_http.Client.Fake.make ~clock ~strict:true () in
  let state =
    {
      clock;
      livemode;
      secret_key;
      webhook_secret;
      fake;
      counter = ref 0;
      idempotency_cache = Hashtbl.create 32;
      customers = Hashtbl.create 16;
      checkouts = Hashtbl.create 16;
      checkout_items = Hashtbl.create 16;
      subscriptions = Hashtbl.create 16;
      invoices = Hashtbl.create 16;
      tax_ids = Hashtbl.create 16;
      meter_names = Hashtbl.create 8;
      meter_identifiers = Hashtbl.create 32;
      meter_events_rev = ref [];
      portal_sessions_rev = ref [];
      next_checkout_failure = ref None;
      next_expire_failure = ref None;
      next_get_failure = ref None;
      next_sub_update_failure = ref None;
      next_sub_delete_failure = ref None;
      next_portal_failure = ref None;
      next_meter_failure = ref None;
      next_tax_failure = ref None;
      pending_update_next_swap = ref None;
    }
  in
  Camavel_http.Client.Fake.stub fake ~url_prefix:"https://api.stripe.com"
    (handle_request state);
  state

let client t = Camavel_http.Client.Fake.client t.fake
let secret_key t = t.secret_key
let webhook_secret t = t.webhook_secret
let livemode t = t.livemode
let recorded_requests t = Camavel_http.Client.Fake.recorded t.fake
let clear_recorded t = Camavel_http.Client.Fake.clear_recorded t.fake
let fail_next_checkout_expire t outcome = t.next_expire_failure := Some outcome

let fail_next_checkout_create t outcome =
  t.next_checkout_failure := Some outcome

let fail_next_get t outcome = t.next_get_failure := Some outcome

let fail_next_subscription_update t outcome =
  t.next_sub_update_failure := Some outcome

let fail_next_subscription_delete t outcome =
  t.next_sub_delete_failure := Some outcome

let fail_next_portal_create t outcome = t.next_portal_failure := Some outcome
let fail_next_meter_event t outcome = t.next_meter_failure := Some outcome
let fail_next_tax_request t outcome = t.next_tax_failure := Some outcome

let simulate_pending_update_on_next_swap t ?latest_invoice_id () =
  t.pending_update_next_swap := Some latest_invoice_id

let get_subscription_json t ~id =
  Hashtbl.find_opt t.subscriptions (Ids.Subscription_id.to_string id)

let portal_sessions t = List.rev !(t.portal_sessions_rev)
let meter_events t = List.rev !(t.meter_events_rev)

let tax_ids_for_customer t ~customer_id =
  Option.value ~default:[]
    (Hashtbl.find_opt t.tax_ids (Ids.Customer_id.to_string customer_id))
  |> List.map snd

let set_checkout_json t ~id json =
  Hashtbl.replace t.checkouts (Ids.Checkout_session_id.to_string id) json

let set_meter t ~id ~event_name = Hashtbl.replace t.meter_names id event_name
let remove_meter t ~id = Hashtbl.remove t.meter_names id

let set_subscription_json t ~id json =
  Hashtbl.replace t.subscriptions (Ids.Subscription_id.to_string id) json

let set_customer_json t ~id json =
  Hashtbl.replace t.customers (Ids.Customer_id.to_string id) json

let set_invoice_json t ~id json =
  Hashtbl.replace t.invoices (Ids.Invoice_id.to_string id) json

let sign_webhook_request t ?timestamp ?secret ?event_id ?livemode
    ?(api_version = Stripe.Config.default_api_version) ~event_type ~object_id
    ?customer_id ?(extra_object_fields = []) () =
  let ts = Option.value ~default:(now_unix_s t) timestamp in
  let secret = Option.value ~default:t.webhook_secret secret in
  let livemode = Option.value ~default:t.livemode livemode in
  let evt_id =
    match event_id with
    | Some e -> Ids.Event_id.to_string e
    | None -> Printf.sprintf "evt_fake_%04d" (next_seq t)
  in
  let obj_fields =
    ("id", `String object_id)
    ::
    (match customer_id with
    | Some c -> [ ("customer", `String (Ids.Customer_id.to_string c)) ]
    | None -> [])
    @ extra_object_fields
  in
  let body =
    Yojson.Safe.to_string
      (`Assoc
         [
           ("id", `String evt_id);
           ("object", `String "event");
           ("api_version", `String api_version);
           ("created", `Intlit (Int64.to_string ts));
           ("livemode", `Bool livemode);
           ("type", `String event_type);
           ("data", `Assoc [ ("object", `Assoc obj_fields) ]);
         ])
  in
  let sig_hdr = Camavel_http.Webhook_sig.sign ~secret ~timestamp:ts ~body in
  Camavel_http.Request.make_test
    ~headers:
      [
        ("Content-Type", "application/json");
        (Camavel_http.Webhook_sig.default_header_name, sig_hdr);
      ]
    ~body Camavel_http.Method.POST "/webhooks/stripe"

let deliver_event t ~service ?timestamp ?secret ?event_id ?livemode ~event_type
    ~object_id ?customer_id () =
  let req =
    sign_webhook_request t ?timestamp ?secret ?event_id ?livemode ~event_type
      ~object_id ?customer_id ()
  in
  Stripe.Webhook.handle service req

let deliver_checkout_completed t ~service ~session_id ?(payment_status = "paid")
    ?amount_total_minor ?currency ?subscription_status ?trial_end_s ?event_id ()
    =
  let csid_s = Ids.Checkout_session_id.to_string session_id in
  let existing =
    match Hashtbl.find_opt t.checkouts csid_s with
    | Some j -> j
    | None ->
        failwith
          ("Fake_stripe.deliver_checkout_completed: unknown session " ^ csid_s)
  in
  let mode = Option.value ~default:"payment" (json_string "mode" existing) in
  let cust_s =
    Option.value ~default:"cus_fake_0001" (json_string "customer" existing)
  in
  let cust_id = Ids.Customer_id.of_string_exn cust_s in
  let updated =
    ( existing
    |> json_assoc_replace "status" (`String "complete")
    |> json_assoc_replace "payment_status" (`String payment_status)
    |> fun j ->
      match amount_total_minor with
      | Some a ->
          json_assoc_replace "amount_total" (`Intlit (Int64.to_string a)) j
      | None -> j )
    |> fun j ->
    match currency with
    | Some c -> json_assoc_replace "currency" (`String c) j
    | None -> j
  in
  let updated =
    if String.equal mode "payment" then
      let pi = Printf.sprintf "pi_fake_%04d" (next_seq t) in
      json_assoc_replace "payment_intent" (`String pi) updated
    else if String.equal mode "subscription" then (
      let sub_id_s = Printf.sprintf "sub_fake_%04d" (next_seq t) in
      let sub_id = Ids.Subscription_id.of_string_exn sub_id_s in
      let meta = json_member "metadata" existing in
      let sub_name =
        Option.bind meta (json_string "subscription_name")
        |> Option.value ~default:Subscription.default_name
      in
      let price_s =
        Option.bind meta (json_string "price_id")
        |> Option.value ~default:"price_default_monthly"
      in
      let qty =
        Option.bind meta (fun m ->
            Option.bind (json_string "quantity" m) int_of_string_opt)
        |> Option.value ~default:1
      in
      let trial_days =
        Option.bind meta (fun m ->
            Option.bind (json_string "trial_days" m) int_of_string_opt)
      in
      let now_s = now_unix_s t in
      let eff_trial_end =
        match trial_end_s with
        | Some _ as te -> te
        | None ->
            Option.map
              (fun d -> Int64.add now_s (Int64.of_int (d * 86_400)))
              trial_days
      in
      let eff_status =
        match subscription_status with
        | Some s -> s
        | None -> if Option.is_some eff_trial_end then "trialing" else "active"
      in
      let period_end_s = Int64.add now_s (Int64.of_int (30 * 86_400)) in
      let item_specs =
        match Hashtbl.find_opt t.checkout_items csid_s with
        | Some pairs when pairs <> [] ->
            List.mapi
              (fun i (p_s, q_opt) ->
                {
                  item_id =
                    Ids.Subscription_item_id.of_string_exn
                      (Printf.sprintf "si_fake_%04d_%d" (next_seq t) i);
                  price_id = Ids.Price_id.of_string_exn p_s;
                  product_id = Ids.Product_id.of_string_exn "prod_default";
                  billing_scheme = Subscription.Licensed;
                  meter_event_name = None;
                  quantity = Some (Option.value ~default:1 q_opt);
                  current_period_start_s = Some now_s;
                  current_period_end_s = Some period_end_s;
                })
              pairs
        | _ ->
            [
              {
                item_id =
                  Ids.Subscription_item_id.of_string_exn
                    (Printf.sprintf "si_fake_%04d" (next_seq t));
                price_id = Ids.Price_id.of_string_exn price_s;
                product_id = Ids.Product_id.of_string_exn "prod_default";
                billing_scheme = Subscription.Licensed;
                meter_event_name = None;
                quantity = Some qty;
                current_period_start_s = Some now_s;
                current_period_end_s = Some period_end_s;
              };
            ]
      in
      let sub_json =
        subscription_json_with_items ~id:sub_id ~customer_id:cust_id
          ~livemode:t.livemode ~subscription_name:sub_name ~status:eff_status
          ~items:item_specs ?trial_end_s:eff_trial_end
          ~current_period_start_s:now_s ~current_period_end_s:period_end_s ()
      in
      set_subscription_json t ~id:sub_id sub_json;
      json_assoc_replace "subscription" (`String sub_id_s) updated)
    else updated
  in
  Hashtbl.replace t.checkouts csid_s updated;
  deliver_event t ~service ?event_id ~event_type:"checkout.session.completed"
    ~object_id:csid_s ~customer_id:cust_id ()
