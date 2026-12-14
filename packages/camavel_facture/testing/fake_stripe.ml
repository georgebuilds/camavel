(* MIT License. Deterministic offline Stripe API fake for Camavel Facture.
   Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel Holdings Inc. *)

open Camavel_facture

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
  subscriptions : (string, Yojson.Safe.t) Hashtbl.t;
  invoices : (string, Yojson.Safe.t) Hashtbl.t;
  next_checkout_failure : Camavel_http.Client.Fake.stub_outcome option ref;
  next_get_failure : Camavel_http.Client.Fake.stub_outcome option ref;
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

let subscription_json ~id ~customer_id ?(livemode = false)
    ?(subscription_name = Subscription.default_name) ~status ?(currency = "usd")
    ?(price_id = Ids.Price_id.of_string_exn "price_default_monthly")
    ?(product_id = Ids.Product_id.of_string_exn "prod_default")
    ?(item_id = Ids.Subscription_item_id.of_string_exn "si_default_1")
    ?(quantity = 1) ?trial_end_s ?current_period_start_s ?current_period_end_s
    ?(cancel_at_period_end = false) ?canceled_at_s ?ended_at_s
    ?latest_invoice_id () =
  let opt_int64 = function
    | Some n -> `Intlit (Int64.to_string n)
    | None -> `Null
  in
  let opt_str = function Some s -> `String s | None -> `Null in
  `Assoc
    [
      ("id", `String (Ids.Subscription_id.to_string id));
      ("object", `String "subscription");
      ("customer", `String (Ids.Customer_id.to_string customer_id));
      ("livemode", `Bool livemode);
      ("status", `String status);
      ("currency", `String currency);
      ("cancel_at_period_end", `Bool cancel_at_period_end);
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
            ( "data",
              `List
                [
                  `Assoc
                    [
                      ( "id",
                        `String (Ids.Subscription_item_id.to_string item_id) );
                      ("quantity", `Int quantity);
                      ( "price",
                        `Assoc
                          [
                            ("id", `String (Ids.Price_id.to_string price_id));
                            ( "product",
                              `String (Ids.Product_id.to_string product_id) );
                            ( "recurring",
                              `Assoc [ ("usage_type", `String "licensed") ] );
                          ] );
                    ];
                ] );
          ] );
    ]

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
              let sub_name =
                Option.value ~default:Subscription.default_name
                  (form_opt "subscription_data[metadata][subscription_name]"
                     fields)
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
              let reservation_id = form_opt "metadata[reservation_id]" fields in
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
                       `String ("https://checkout.stripe.com/c/pay/" ^ csid) );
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
              cache_store (Camavel_http.Client.Fake.json_response json)))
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
    when String.starts_with ~prefix:"/v1/customers/" p ->
      maybe_fail_get (fun () ->
          let id = String.sub p 14 (String.length p - 14) in
          match Hashtbl.find_opt t.customers id with
          | Some json ->
              Camavel_http.Client.Fake.Respond
                (Camavel_http.Client.Fake.json_response json)
          | None -> respond_not_found ("No such customer: " ^ id))
  | Camavel_http.Method.GET, p when String.starts_with ~prefix:"/v1/invoices/" p
    ->
      maybe_fail_get (fun () ->
          let id = String.sub p 13 (String.length p - 13) in
          match Hashtbl.find_opt t.invoices id with
          | Some json ->
              Camavel_http.Client.Fake.Respond
                (Camavel_http.Client.Fake.json_response json)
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
      subscriptions = Hashtbl.create 16;
      invoices = Hashtbl.create 16;
      next_checkout_failure = ref None;
      next_get_failure = ref None;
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

let fail_next_checkout_create t outcome =
  t.next_checkout_failure := Some outcome

let fail_next_get t outcome = t.next_get_failure := Some outcome

let set_checkout_json t ~id json =
  Hashtbl.replace t.checkouts (Ids.Checkout_session_id.to_string id) json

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
      let sub_json =
        subscription_json ~id:sub_id ~customer_id:cust_id ~livemode:t.livemode
          ~subscription_name:sub_name ~status:eff_status
          ~price_id:(Ids.Price_id.of_string_exn price_s)
          ~quantity:qty ?trial_end_s:eff_trial_end ~current_period_start_s:now_s
          ~current_period_end_s:(Int64.add now_s (Int64.of_int (30 * 86_400)))
          ()
      in
      set_subscription_json t ~id:sub_id sub_json;
      json_assoc_replace "subscription" (`String sub_id_s) updated)
    else updated
  in
  Hashtbl.replace t.checkouts csid_s updated;
  deliver_event t ~service ?event_id ~event_type:"checkout.session.completed"
    ~object_id:csid_s ~customer_id:cust_id ()
