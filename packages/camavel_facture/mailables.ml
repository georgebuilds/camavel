(* MIT License. Typed billing receipt and dunning mailables for Camavel Facture.
   Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel Holdings Inc. *)

module Html = Camavel_html
module Contract = Camavel_shared.Contract

let has_control_char s =
  let found = ref false in
  for i = 0 to String.length s - 1 do
    let code = Char.code (String.unsafe_get s i) in
    if code < 0x20 || code = 0x7f then found := true
  done;
  !found

let validate_http_url ~field raw =
  if has_control_char raw then
    Error
      (`Invalid_header (field, "URL must be non-empty without control bytes"))
  else
    let trimmed = String.trim raw in
    if String.length trimmed = 0 then
      Error
        (`Invalid_header (field, "URL must be non-empty without control bytes"))
    else
      let uri = Uri.of_string trimmed in
      match (Uri.scheme uri, Uri.host uri, Uri.userinfo uri) with
      | Some ("https" | "http"), Some host, None when String.length host > 0 ->
          Ok trimmed
      | _ -> Error (`Invalid_header (field, "URL must be a valid http(s) URL"))

let validate_event_id raw =
  if has_control_char raw then
    Error
      (`Invalid_header
         ("X-Facture-Event-Id", "event_id must be 1..128 printable characters"))
  else
    let trimmed = String.trim raw in
    if String.length trimmed = 0 || String.length trimmed > 128 then
      Error
        (`Invalid_header
           ("X-Facture-Event-Id", "event_id must be 1..128 printable characters"))
    else Ok trimmed

let invoice_label ~invoice_id ~invoice_number =
  match invoice_number with
  | Some n when String.length (String.trim n) > 0 -> String.trim n
  | _ -> Ids.Invoice_id.to_string invoice_id

let render_mail_card ~app_name ~eyebrow ~heading ~paragraphs ~cta_label
    ~cta_href ~secondary_note =
  Html.html
    [ Html.lang "en" ]
    [
      Html.head []
        [
          Html.meta [ Html.charset "utf-8" ];
          Html.title [] [ Html.txt (heading ^ " - " ^ app_name) ];
        ];
      Html.body
        [
          Html.style
            "margin:0;padding:24px;background:#f8fafc;color:#0f172a;font-family:system-ui,-apple-system,sans-serif;";
        ]
        [
          Html.div
            [
              Html.style
                "max-width:560px;margin:0 auto;background:#ffffff;border:1px \
                 solid #e2e8f0;border-radius:10px;padding:24px;";
            ]
            ([
               Html.p
                 [
                   Html.style
                     "margin:0 0 \
                      8px;font-size:12px;text-transform:uppercase;letter-spacing:0.06em;color:#475569;";
                 ]
                 [ Html.txt eyebrow ];
               Html.h1
                 [
                   Html.style "margin:0 0 16px;font-size:20px;line-height:1.3;";
                 ]
                 [ Html.txt heading ];
             ]
            @ paragraphs
            @ [
                Html.p
                  [ Html.style "margin:20px 0;" ]
                  [
                    Html.a
                      [
                        Html.unsafe_external_href cta_href;
                        Html.style
                          "display:inline-block;padding:10px \
                           18px;background:#0f172a;color:#ffffff;text-decoration:none;border-radius:6px;font-weight:600;";
                      ]
                      [ Html.txt cta_label ];
                  ];
                Html.p
                  [
                    Html.style
                      "margin:16px 0 \
                       0;font-size:13px;color:#475569;line-height:1.5;";
                  ]
                  [ Html.txt secondary_note ];
              ]);
        ];
    ]

(* === 1. Payment receipt === *)

type receipt_payload = {
  recipient_email : string;
  recipient_name : string option;
  invoice_id : Ids.Invoice_id.t;
  invoice_number : string option;
  amount_formatted : string;
  tax_formatted : string option;
  currency : string;
  billing_url : string;
  event_id : string;
}

let receipt_contract : receipt_payload Contract.t =
  Contract.object_ ~name:"FacturePaymentReceiptPayload"
    (Contract.Obj.make
       (fun
         recipient_email
         recipient_name
         invoice_id
         invoice_number
         amount_formatted
         tax_formatted
         currency
         billing_url
         event_id
       ->
         {
           recipient_email;
           recipient_name;
           invoice_id;
           invoice_number;
           amount_formatted;
           tax_formatted;
           currency;
           billing_url;
           event_id;
         })
    |> Contract.Obj.field "recipient_email" Contract.string (fun p ->
        p.recipient_email)
    |> Contract.Obj.field "recipient_name" (Contract.option Contract.string)
         (fun p -> p.recipient_name)
    |> Contract.Obj.field "invoice_id"
         (Contract.id (module Ids.Invoice_id))
         (fun p -> p.invoice_id)
    |> Contract.Obj.field "invoice_number" (Contract.option Contract.string)
         (fun p -> p.invoice_number)
    |> Contract.Obj.field "amount_formatted" Contract.string (fun p ->
        p.amount_formatted)
    |> Contract.Obj.field "tax_formatted" (Contract.option Contract.string)
         (fun p -> p.tax_formatted)
    |> Contract.Obj.field "currency" Contract.string (fun p -> p.currency)
    |> Contract.Obj.field "billing_url" Contract.string (fun p -> p.billing_url)
    |> Contract.Obj.field "event_id" Contract.string (fun p -> p.event_id))

let receipt_payload_of_invoice ~recipient_email ?recipient_name ~billing_url
    ~event_id (inv : Store.invoice) =
  let amount_minor =
    if Int64.compare inv.amount_paid_minor 0L > 0 then inv.amount_paid_minor
    else inv.total_minor
  in
  let amount_formatted =
    Money.format_display (Money.make ~amount_minor ~currency:inv.currency)
  in
  let tax_formatted =
    if Int64.compare inv.tax_minor 0L > 0 then
      Some
        (Money.format_display
           (Money.make ~amount_minor:inv.tax_minor ~currency:inv.currency))
    else None
  in
  {
    recipient_email;
    recipient_name;
    invoice_id = inv.stripe_invoice_id;
    invoice_number = inv.number;
    amount_formatted;
    tax_formatted;
    currency = Money.Currency.to_string inv.currency;
    billing_url;
    event_id;
  }

let payment_receipt : receipt_payload Camavel.Mail.Mailable.t =
  Camavel.Mail.Mailable.make ~name:"facture.payment_receipt" ~sensitive:true
    ~contract:receipt_contract
    ~idempotency_key:(fun p -> "facture:receipt:" ^ String.trim p.event_id)
    ~envelope:(fun p ->
      match
        ( validate_event_id p.event_id,
          validate_http_url ~field:"X-Facture-Billing-Url" p.billing_url,
          Camavel.Mail.Address.make ?name:p.recipient_name p.recipient_email )
      with
      | Error err, _, _ -> Error err
      | _, Error err, _ -> Error err
      | _, _, Error (`Invalid_recipient r) -> Error (`Invalid_recipient r)
      | Ok _, Ok _, Ok recipient ->
          let label =
            invoice_label ~invoice_id:p.invoice_id
              ~invoice_number:p.invoice_number
          in
          Camavel.Mail.Envelope.make ~to_:[ recipient ]
            ~subject:(Printf.sprintf "Payment receipt for invoice %s" label)
            ())
    ~render_html:(fun ctx p ->
      let label =
        invoice_label ~invoice_id:p.invoice_id ~invoice_number:p.invoice_number
      in
      let tax_line =
        match p.tax_formatted with
        | Some t -> Printf.sprintf " (including %s tax)" t
        | None -> ""
      in
      render_mail_card ~app_name:ctx.app_name ~eyebrow:"Billing receipt"
        ~heading:(Printf.sprintf "Payment received for %s" label)
        ~paragraphs:
          [
            Html.p []
              [
                Html.txt
                  (Printf.sprintf
                     "Thank you. Your payment of %s%s for invoice %s has been \
                      settled."
                     p.amount_formatted tax_line label);
              ];
          ]
        ~cta_label:"View billing and hosted invoice"
        ~cta_href:(String.trim p.billing_url)
        ~secondary_note:
          "Stripe hosts your official invoice and tax receipt PDF. You can \
           view invoices or manage your subscription at any time from billing \
           settings.")
    ~render_text:(fun ctx p ->
      let label =
        invoice_label ~invoice_id:p.invoice_id ~invoice_number:p.invoice_number
      in
      let tax_line =
        match p.tax_formatted with
        | Some t -> Printf.sprintf " (including %s tax)" t
        | None -> ""
      in
      Printf.sprintf
        "%s - Payment receipt\n\n\
         Your payment of %s%s for invoice %s has been settled.\n\n\
         View billing and hosted invoice: %s\n\n\
         Stripe hosts your official invoice and tax receipt PDF. You can \
         manage or cancel your subscription at any time from billing settings.\n"
        ctx.app_name p.amount_formatted tax_line label
        (String.trim p.billing_url))
    ()

(* === 2. Failed renewal / dunning notice === *)

type payment_failed_payload = {
  recipient_email : string;
  recipient_name : string option;
  invoice_id : Ids.Invoice_id.t;
  invoice_number : string option;
  amount_due_formatted : string;
  billing_url : string;
  portal_url : string option;
  event_id : string;
}

let payment_failed_contract : payment_failed_payload Contract.t =
  Contract.object_ ~name:"FacturePaymentFailedPayload"
    (Contract.Obj.make
       (fun
         recipient_email
         recipient_name
         invoice_id
         invoice_number
         amount_due_formatted
         billing_url
         portal_url
         event_id
       ->
         {
           recipient_email;
           recipient_name;
           invoice_id;
           invoice_number;
           amount_due_formatted;
           billing_url;
           portal_url;
           event_id;
         })
    |> Contract.Obj.field "recipient_email" Contract.string (fun p ->
        p.recipient_email)
    |> Contract.Obj.field "recipient_name" (Contract.option Contract.string)
         (fun p -> p.recipient_name)
    |> Contract.Obj.field "invoice_id"
         (Contract.id (module Ids.Invoice_id))
         (fun p -> p.invoice_id)
    |> Contract.Obj.field "invoice_number" (Contract.option Contract.string)
         (fun p -> p.invoice_number)
    |> Contract.Obj.field "amount_due_formatted" Contract.string (fun p ->
        p.amount_due_formatted)
    |> Contract.Obj.field "billing_url" Contract.string (fun p -> p.billing_url)
    |> Contract.Obj.field "portal_url" (Contract.option Contract.string)
         (fun p -> p.portal_url)
    |> Contract.Obj.field "event_id" Contract.string (fun p -> p.event_id))

let payment_failed_payload_of_invoice ~recipient_email ?recipient_name
    ~billing_url ?portal_url ~event_id (inv : Store.invoice) =
  let due_minor =
    if Int64.compare inv.amount_due_minor 0L > 0 then inv.amount_due_minor
    else inv.total_minor
  in
  let amount_due_formatted =
    Money.format_display
      (Money.make ~amount_minor:due_minor ~currency:inv.currency)
  in
  {
    recipient_email;
    recipient_name;
    invoice_id = inv.stripe_invoice_id;
    invoice_number = inv.number;
    amount_due_formatted;
    billing_url;
    portal_url;
    event_id;
  }

let payment_failed : payment_failed_payload Camavel.Mail.Mailable.t =
  Camavel.Mail.Mailable.make ~name:"facture.payment_failed" ~sensitive:true
    ~contract:payment_failed_contract
    ~idempotency_key:(fun p ->
      "facture:payment_failed:" ^ String.trim p.event_id)
    ~envelope:(fun p ->
      let portal_check =
        match p.portal_url with
        | None -> Ok ()
        | Some u ->
            Result.map
              (fun _ -> ())
              (validate_http_url ~field:"X-Facture-Portal-Url" u)
      in
      match
        ( validate_event_id p.event_id,
          validate_http_url ~field:"X-Facture-Billing-Url" p.billing_url,
          portal_check,
          Camavel.Mail.Address.make ?name:p.recipient_name p.recipient_email )
      with
      | Error err, _, _, _ -> Error err
      | _, Error err, _, _ -> Error err
      | _, _, Error err, _ -> Error err
      | _, _, _, Error (`Invalid_recipient r) -> Error (`Invalid_recipient r)
      | Ok _, Ok _, Ok (), Ok recipient ->
          let label =
            invoice_label ~invoice_id:p.invoice_id
              ~invoice_number:p.invoice_number
          in
          Camavel.Mail.Envelope.make ~to_:[ recipient ]
            ~subject:(Printf.sprintf "Payment failed for invoice %s" label)
            ())
    ~render_html:(fun ctx p ->
      let label =
        invoice_label ~invoice_id:p.invoice_id ~invoice_number:p.invoice_number
      in
      let billing_url = String.trim p.billing_url in
      let cta_href =
        Option.value ~default:billing_url (Option.map String.trim p.portal_url)
      in
      render_mail_card ~app_name:ctx.app_name ~eyebrow:"Payment notice"
        ~heading:(Printf.sprintf "Renewal payment failed for %s" label)
        ~paragraphs:
          [
            Html.p []
              [
                Html.txt
                  (Printf.sprintf
                     "We could not collect %s for invoice %s. Update your \
                      payment method safely on Stripe to keep your \
                      subscription active."
                     p.amount_due_formatted label);
              ];
          ]
        ~cta_label:"Update payment method" ~cta_href
        ~secondary_note:
          (Printf.sprintf
             "You can also review billing details or cancel your subscription \
              at any time at %s."
             billing_url))
    ~render_text:(fun ctx p ->
      let label =
        invoice_label ~invoice_id:p.invoice_id ~invoice_number:p.invoice_number
      in
      let billing_url = String.trim p.billing_url in
      let cta_href =
        Option.value ~default:billing_url (Option.map String.trim p.portal_url)
      in
      Printf.sprintf
        "%s - Payment failed\n\n\
         We could not collect %s for invoice %s.\n\
         Update your payment method safely on Stripe: %s\n\n\
         You can also review billing details or cancel your subscription at \
         any time: %s\n"
        ctx.app_name p.amount_due_formatted label cta_href billing_url)
    ()

(* === 3. Payment action required (3DS / SCA) === *)

type payment_action_required_payload = {
  recipient_email : string;
  recipient_name : string option;
  invoice_id : Ids.Invoice_id.t;
  invoice_number : string option;
  amount_due_formatted : string;
  action_url : string;
  billing_url : string;
  event_id : string;
}

let payment_action_required_contract :
    payment_action_required_payload Contract.t =
  Contract.object_ ~name:"FacturePaymentActionRequiredPayload"
    (Contract.Obj.make
       (fun
         recipient_email
         recipient_name
         invoice_id
         invoice_number
         amount_due_formatted
         action_url
         billing_url
         event_id
       ->
         {
           recipient_email;
           recipient_name;
           invoice_id;
           invoice_number;
           amount_due_formatted;
           action_url;
           billing_url;
           event_id;
         })
    |> Contract.Obj.field "recipient_email" Contract.string (fun p ->
        p.recipient_email)
    |> Contract.Obj.field "recipient_name" (Contract.option Contract.string)
         (fun p -> p.recipient_name)
    |> Contract.Obj.field "invoice_id"
         (Contract.id (module Ids.Invoice_id))
         (fun p -> p.invoice_id)
    |> Contract.Obj.field "invoice_number" (Contract.option Contract.string)
         (fun p -> p.invoice_number)
    |> Contract.Obj.field "amount_due_formatted" Contract.string (fun p ->
        p.amount_due_formatted)
    |> Contract.Obj.field "action_url" Contract.string (fun p -> p.action_url)
    |> Contract.Obj.field "billing_url" Contract.string (fun p -> p.billing_url)
    |> Contract.Obj.field "event_id" Contract.string (fun p -> p.event_id))

let payment_action_required_payload_of_invoice ~recipient_email ?recipient_name
    ~action_url ~billing_url ~event_id (inv : Store.invoice) =
  let due_minor =
    if Int64.compare inv.amount_due_minor 0L > 0 then inv.amount_due_minor
    else inv.total_minor
  in
  let amount_due_formatted =
    Money.format_display
      (Money.make ~amount_minor:due_minor ~currency:inv.currency)
  in
  {
    recipient_email;
    recipient_name;
    invoice_id = inv.stripe_invoice_id;
    invoice_number = inv.number;
    amount_due_formatted;
    action_url;
    billing_url;
    event_id;
  }

let payment_action_required :
    payment_action_required_payload Camavel.Mail.Mailable.t =
  Camavel.Mail.Mailable.make ~name:"facture.payment_action_required"
    ~sensitive:true ~contract:payment_action_required_contract
    ~idempotency_key:(fun p ->
      "facture:action_required:" ^ String.trim p.event_id)
    ~envelope:(fun p ->
      match
        ( validate_event_id p.event_id,
          validate_http_url ~field:"X-Facture-Action-Url" p.action_url,
          validate_http_url ~field:"X-Facture-Billing-Url" p.billing_url,
          Camavel.Mail.Address.make ?name:p.recipient_name p.recipient_email )
      with
      | Error err, _, _, _ -> Error err
      | _, Error err, _, _ -> Error err
      | _, _, Error err, _ -> Error err
      | _, _, _, Error (`Invalid_recipient r) -> Error (`Invalid_recipient r)
      | Ok _, Ok _, Ok _, Ok recipient ->
          let label =
            invoice_label ~invoice_id:p.invoice_id
              ~invoice_number:p.invoice_number
          in
          Camavel.Mail.Envelope.make ~to_:[ recipient ]
            ~subject:
              (Printf.sprintf "Action required to confirm payment for %s" label)
            ())
    ~render_html:(fun ctx p ->
      let label =
        invoice_label ~invoice_id:p.invoice_id ~invoice_number:p.invoice_number
      in
      render_mail_card ~app_name:ctx.app_name
        ~eyebrow:"Bank verification required"
        ~heading:(Printf.sprintf "Confirm your payment for %s" label)
        ~paragraphs:
          [
            Html.p []
              [
                Html.txt
                  (Printf.sprintf
                     "Your bank requires additional verification (3D Secure / \
                      SCA) to complete your %s payment for invoice %s."
                     p.amount_due_formatted label);
              ];
          ]
        ~cta_label:"Confirm payment on Stripe"
        ~cta_href:(String.trim p.action_url)
        ~secondary_note:
          (Printf.sprintf
             "Or visit your billing settings to review or cancel your \
              subscription: %s"
             (String.trim p.billing_url)))
    ~render_text:(fun ctx p ->
      let label =
        invoice_label ~invoice_id:p.invoice_id ~invoice_number:p.invoice_number
      in
      Printf.sprintf
        "%s - Payment confirmation required\n\n\
         Your bank requires additional verification to complete your %s \
         payment for invoice %s.\n\
         Confirm payment on Stripe: %s\n\n\
         Billing settings (manage or cancel anytime): %s\n"
        ctx.app_name p.amount_due_formatted label (String.trim p.action_url)
        (String.trim p.billing_url))
    ()

let register_all registry ~config ~mail ?claim_stale_after_s () =
  Camavel.Mail.Outbox.register registry ~config ~mail ?claim_stale_after_s
    payment_receipt;
  Camavel.Mail.Outbox.register registry ~config ~mail ?claim_stale_after_s
    payment_failed;
  Camavel.Mail.Outbox.register registry ~config ~mail ?claim_stale_after_s
    payment_action_required
