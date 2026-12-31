(* MIT License. Model-based state-machine verification (qcheck-stm) of the
   Camavel Facture store, signed webhook ledger, and reconciler.

   A pure reference model predicts every observable effect of randomized
   command sequences (customer creation, GDPR unlinking, checkout
   reservations, subscription and invoice webhooks in any order, replays,
   injected hook failures, retention pruning, and clock jumps). Each command
   runs against the real [Camavel_facture.Stripe] service over the offline
   [Fake_stripe] API with [Inline_in_request] reconciliation, then a canonical
   snapshot of the billing tables and the transactional hook log is compared
   with the model.

   Environment:
   - [FACTURE_STM_SEED]: integer seed (a random one is chosen and printed when
     unset).
   - [FACTURE_STM_COUNT]: number of command sequences per dialect (default 40
     on SQLite and 10 on PostgreSQL so [dune runtest] stays fast).

   Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel
   Holdings Inc. *)

open Camavel_facture
module Fake_stripe = Camavel_facture_testing.Fake_stripe
module Db_harness = Camavel_test.Db_harness

(* ------------------------------------------------------------------ *)
(* Configuration                                                        *)
(* ------------------------------------------------------------------ *)

let env_int name =
  match Sys.getenv_opt name with
  | Some raw -> int_of_string_opt (String.trim raw)
  | None -> None

let stm_count_env =
  match env_int "FACTURE_STM_COUNT" with
  | Some n when n > 0 -> Some n
  | _ -> None

(* Fast CI defaults; an explicit FACTURE_STM_COUNT applies to both dialects. *)
let stm_count dialect =
  match (stm_count_env, dialect) with
  | Some n, _ -> n
  | None, Camavel_db.Dialect.Sqlite -> 40
  | None, Camavel_db.Dialect.Postgres -> 10

let stm_seed =
  match env_int "FACTURE_STM_SEED" with
  | Some s -> s
  | None ->
      Random.self_init ();
      Random.bits ()

let base_time = 1_800_000_000
let day = 86_400
let checkout_ttl = Stripe.Checkout.default_session_ttl_s
let webhook_retention_days = 90
let checkout_retention_days = 30

(* ------------------------------------------------------------------ *)
(* Fixed universe of owners                                             *)
(* ------------------------------------------------------------------ *)

let user_id_strings =
  [|
    "0194e7c2-5b1a-7c3e-9d40-6f2a8b1c5a01";
    "0194e7c2-5b1a-7c3e-9d40-6f2a8b1c5a02";
  |]

let org_ids = [| "stm_org_alpha"; "stm_org_beta" |]

let owners =
  [|
    Billable.user
      (Result.get_ok (Camavel_shared.Ids.User_id.of_string user_id_strings.(0)));
    Billable.user
      (Result.get_ok (Camavel_shared.Ids.User_id.of_string user_id_strings.(1)));
    Billable.org_exn org_ids.(0);
    Billable.org_exn org_ids.(1);
  |]

let owner_count = Array.length owners
let owner_is_user o = o < 2
let sub_slots = 2
let invoice_slots = 2

let sub_statuses =
  [
    "active";
    "trialing";
    "past_due";
    "unpaid";
    "incomplete";
    "paused";
    "canceled";
    "incomplete_expired";
  ]

let sub_event_types =
  [
    "customer.subscription.created";
    "customer.subscription.updated";
    "customer.subscription.deleted";
  ]

let invoice_statuses = [ "draft"; "open"; "paid"; "uncollectible"; "void" ]

let invoice_event_types =
  [
    "invoice.finalized";
    "invoice.paid";
    "invoice.payment_failed";
    "invoice.payment_action_required";
    "invoice.voided";
    "invoice.marked_uncollectible";
  ]

let no_object_event_types =
  [
    "customer.updated";
    "customer.subscription.updated";
    "invoice.paid";
    "checkout.session.completed";
  ]

let advances = [ 1; 60; checkout_ttl; 3_600; day; 30 * day; 31 * day; 91 * day ]

(* Card display summaries keyed by variant (0 = no default payment method). *)
let card_last4 = function 1 -> "4242" | 2 -> "1881" | _ -> "0000"
let card_brand = function 1 -> "visa" | 2 -> "mastercard" | _ -> "amex"
let sub_label ci k = Printf.sprintf "s%d.%d" ci k
let inv_label ci j = Printf.sprintf "i%d.%d" ci j
let ck_label k = Printf.sprintf "k%d" k

(* ------------------------------------------------------------------ *)
(* Commands                                                             *)
(* ------------------------------------------------------------------ *)

type cmd =
  | Advance of int
  | Ensure of int
  | Unlink of int
  | Cust_updated of int * int
  | Sub_evt of int * int * string * string * int
  | Inv_evt of int * int * string * string * bool * int option
  | Ck_start of int * int
  | Ck_completed of int * bool * bool
  | Ck_expired of int
  | Ck_async_failed of int
  | Replay of int
  | No_object of string
  | Fail_next_hook
  | Prune

let show_cmd = function
  | Advance d -> Printf.sprintf "Advance %d" d
  | Ensure o -> Printf.sprintf "Ensure owner%d" o
  | Unlink o -> Printf.sprintf "Unlink owner%d" o
  | Cust_updated (ci, v) -> Printf.sprintf "Cust_updated c%d pm%d" ci v
  | Sub_evt (ci, k, ev, st, n) ->
      Printf.sprintf "Sub_evt %s %s status=%s items=%d" (sub_label ci k) ev st n
  | Inv_evt (ci, j, ev, st, due, link) ->
      Printf.sprintf "Inv_evt %s %s status=%s due=%b sub=%s" (inv_label ci j) ev
        st due
        (match link with Some k -> sub_label ci k | None -> "-")
  | Ck_start (o, v) -> Printf.sprintf "Ck_start owner%d variant%d" o v
  | Ck_completed (k, paid, tamper) ->
      Printf.sprintf "Ck_completed %s paid=%b tamper=%b" (ck_label k) paid
        tamper
  | Ck_expired k -> Printf.sprintf "Ck_expired %s" (ck_label k)
  | Ck_async_failed k -> Printf.sprintf "Ck_async_failed %s" (ck_label k)
  | Replay e -> Printf.sprintf "Replay e%d" e
  | No_object t -> Printf.sprintf "No_object %s" t
  | Fail_next_hook -> "Fail_next_hook"
  | Prune -> "Prune"

(* ------------------------------------------------------------------ *)
(* Pure reference model                                                 *)
(* ------------------------------------------------------------------ *)

module Model = struct
  type customer = { owner : int; anon : bool; pm : int option }
  type sub = { sstatus : string; sitems : int }
  type inv = { istatus : string; idue : bool; isub : int option }

  type checkout = {
    ck_cust : int;
    ck_variant : int;
    ck_status : string;
    ck_pay : string;
    ck_expires : int;
    ck_uid : bool;
    ck_pruned : bool;
    t_status : string;  (** Stripe-side truth *)
    t_pay : string;
    t_tamper : bool;
  }

  type obj =
    | O_none
    | O_cust of int
    | O_sub of int * int
    | O_inv of int * int
    | O_ck of int

  type event = {
    etype : string;
    eobj : obj;
    estatus : string option;  (** [None] when absent (new or pruned) *)
    eproc : int;
  }

  type state = {
    now : int;
    customers : customer list;
    subs : ((int * int) * sub) list;
    invs : ((int * int) * inv) list;
    cust_truth : (int * int) list;
    sub_truth : ((int * int) * (string * int)) list;
    inv_truth : ((int * int) * (string * bool * int option)) list;
    checkouts : checkout list;
    events : event list;
    fail_next : bool;
    out : string;
  }

  let init =
    {
      now = 0;
      customers = [];
      subs = [];
      invs = [];
      cust_truth = [];
      sub_truth = [];
      inv_truth = [];
      checkouts = [];
      events = [];
      fail_next = false;
      out = "init";
    }

  let set_nth l i f = List.mapi (fun j x -> if j = i then f x else x) l
  let replace_assoc k v l = (k, v) :: List.remove_assoc k l
  let terminal_sub st = st = "canceled" || st = "incomplete_expired"

  let active_customer s o =
    let rec go i = function
      | [] -> None
      | c :: rest ->
          if c.owner = o && not c.anon then Some i else go (i + 1) rest
    in
    go 0 s.customers

  let ensure_customer s o =
    match active_customer s o with
    | Some ci -> (s, ci)
    | None ->
        let ci = List.length s.customers in
        ( {
            s with
            customers = s.customers @ [ { owner = o; anon = false; pm = None } ];
          },
          ci )

  let render_hooks hooks =
    "["
    ^ String.concat "," (List.map (fun (h, subj) -> h ^ ":" ^ subj) hooks)
    ^ "]"

  (* Returns the post-reconciliation state (entity tables only), the ledger
     status, and the transactional hooks expected to fire, in order. *)
  let reconcile s etype obj =
    match obj with
    | O_none -> (s, "ignored", [])
    | O_cust ci ->
        let c = List.nth s.customers ci in
        if c.anon then (s, "ignored", [])
        else
          let v = Option.value ~default:0 (List.assoc_opt ci s.cust_truth) in
          let pm = if v = 0 then c.pm else Some v in
          ( {
              s with
              customers = set_nth s.customers ci (fun c -> { c with pm });
            },
            "processed",
            [] )
    | O_sub (ci, k) ->
        let c = List.nth s.customers ci in
        if c.anon then (s, "ignored", [])
        else
          let st, n = List.assoc (ci, k) s.sub_truth in
          let prev = List.assoc_opt (ci, k) s.subs in
          let stored =
            match prev with
            | Some p when terminal_sub p.sstatus -> p
            | _ -> { sstatus = st; sitems = n }
          in
          let prev_status = Option.map (fun p -> p.sstatus) prev in
          let label = sub_label ci k in
          let hooks =
            ("sub_synced", label)
            ::
            (if prev_status <> Some "canceled" && stored.sstatus = "canceled"
             then [ ("sub_canceled", label) ]
             else [])
          in
          ( { s with subs = replace_assoc (ci, k) stored s.subs },
            "processed",
            hooks )
    | O_inv (ci, j) ->
        let c = List.nth s.customers ci in
        let st, due, link = List.assoc (ci, j) s.inv_truth in
        let prev = List.assoc_opt (ci, j) s.invs in
        let allowed =
          match prev with
          | None -> true
          | Some p ->
              (not (p.istatus = "paid" || p.istatus = "void"))
              && (not
                    (p.istatus = "uncollectible"
                    && (st = "draft" || st = "open")))
              && not (p.istatus = "open" && st = "draft")
        in
        let local_link =
          match link with
          | Some k when List.mem_assoc (ci, k) s.subs -> Some k
          | _ -> None
        in
        let sub_opt =
          Option.map (fun k -> List.assoc (ci, k) s.subs) local_link
        in
        let stored =
          match (allowed, prev) with
          | false, Some p -> p
          | _ ->
              {
                istatus = st;
                idue = due;
                isub =
                  (match local_link with
                  | Some _ -> local_link
                  | None -> Option.bind prev (fun p -> p.isub));
              }
        in
        let prev_status = Option.map (fun p -> p.istatus) prev in
        let label = inv_label ci j in
        let hooks =
          if c.anon then []
          else
            (* Specification: the transition into [paid] fires
               [on_invoice_paid] exactly once, whichever invoice webhook first
               observes it (Stripe events are delivered out of order and every
               reconciliation fetches the authoritative object). *)
            let paid =
              if stored.istatus = "paid" && prev_status <> Some "paid" then
                let recovered =
                  prev_status = Some "uncollectible"
                  || (match sub_opt with
                    | Some sb ->
                        List.mem sb.sstatus
                          [ "past_due"; "incomplete"; "unpaid" ]
                    | None -> false)
                  || List.exists
                       (fun e ->
                         e.eobj = O_inv (ci, j)
                         && e.estatus = Some "processed"
                         && (e.etype = "invoice.payment_failed"
                            || e.etype = "invoice.payment_action_required"))
                       s.events
                in
                ("invoice_paid", label)
                :: (if recovered then [ ("recovered", label) ] else [])
              else []
            in
            let sub_terminal =
              match sub_opt with
              | Some sb -> terminal_sub sb.sstatus
              | None -> false
            in
            let unsettled =
              prev_status <> Some "paid" && prev_status <> Some "void"
            in
            let dunning =
              match etype with
              | "invoice.payment_failed"
                when (not sub_terminal)
                     && (stored.istatus = "open"
                        || stored.istatus = "uncollectible")
                     && stored.idue && unsettled ->
                  [ ("payment_failed", label) ]
              | "invoice.payment_action_required"
                when (not sub_terminal) && stored.istatus = "open"
                     && stored.idue && unsettled ->
                  [ ("action_required", label) ]
              | _ -> []
            in
            paid @ dunning
        in
        ( { s with invs = replace_assoc (ci, j) stored s.invs },
          "processed",
          hooks )
    | O_ck k -> (
        let ck = List.nth s.checkouts k in
        let set f = { s with checkouts = set_nth s.checkouts k f } in
        match etype with
        | "checkout.session.completed" ->
            let settled = ck.t_pay = "paid" in
            if ck.ck_pruned then
              (* Reservation pruned: unreserved path skips amount checks. *)
              if settled then (s, "processed", []) else (s, "failed", [])
            else if not settled then (s, "failed", [])
            else if ck.t_tamper then (s, "failed", [])
            else
              let was_complete = ck.ck_status = "complete" in
              (* Paid history is recorded even for anonymized customers, but
                 fulfillment hooks stay suppressed after GDPR unlinking. *)
              let anonymized = (List.nth s.customers ck.ck_cust).anon in
              ( set (fun ck ->
                    { ck with ck_status = "complete"; ck_pay = "paid" }),
                "processed",
                if was_complete || anonymized then []
                else [ ("checkout_paid", ck_label k) ] )
        | "checkout.session.expired" ->
            if ck.ck_pruned || ck.ck_status = "complete" then
              (s, "processed", [])
            else
              ( set (fun ck -> { ck with ck_status = "expired" }),
                "processed",
                [] )
        | "checkout.session.async_payment_failed" ->
            if ck.ck_pruned || ck.ck_status = "complete" then
              (s, "processed", [])
            else
              ( set (fun ck ->
                    { ck with ck_status = "failed"; ck_pay = "failed" }),
                "processed",
                [] )
        | _ -> (s, "ignored", []))

  let deliver s ?replay etype obj =
    let ix = match replay with Some i -> i | None -> List.length s.events in
    let prior =
      match replay with Some i -> (List.nth s.events i).estatus | None -> None
    in
    let s =
      match replay with
      | None ->
          {
            s with
            events =
              s.events @ [ { etype; eobj = obj; estatus = None; eproc = 0 } ];
          }
      | Some _ -> s
    in
    match prior with
    | Some ("processed" | "ignored") ->
        { s with out = "http=200 duplicate hooks=[]" }
    | _ ->
        let s', status, hooks = reconcile s etype obj in
        let s', status, hooks, http =
          if hooks <> [] && s.fail_next then
            ({ s with fail_next = false }, "failed", [], 500)
          else (s', status, hooks, 200)
        in
        let s' =
          {
            s' with
            events =
              set_nth s'.events ix (fun e ->
                  { e with estatus = Some status; eproc = s.now });
          }
        in
        {
          s' with
          out = Printf.sprintf "http=%d hooks=%s" http (render_hooks hooks);
        }

  let unlink s o =
    match active_customer s o with
    | None -> { s with out = "unlink false" }
    | Some ci ->
        let customers =
          set_nth s.customers ci (fun c -> { c with anon = true; pm = None })
        in
        let checkouts =
          List.map
            (fun ck ->
              let ck_owner = (List.nth s.customers ck.ck_cust).owner in
              if ck.ck_cust = ci || (owner_is_user o && ck_owner = o) then
                { ck with ck_uid = false }
              else ck)
            s.checkouts
        in
        { s with customers; checkouts; out = "unlink true" }

  let start_checkout s o v =
    let s, ci = ensure_customer s o in
    (* Lapsed sessions are expired at Stripe before a replacement. *)
    let s =
      {
        s with
        checkouts =
          List.map
            (fun ck ->
              if
                ck.ck_cust = ci && (not ck.ck_pruned) && ck.ck_status = "open"
                && ck.ck_expires <= s.now && ck.t_status <> "complete"
              then { ck with ck_status = "expired"; t_status = "expired" }
              else ck)
            s.checkouts;
      }
    in
    let active =
      let rec go i best = function
        | [] -> best
        | ck :: rest ->
            let ok =
              ck.ck_cust = ci && (not ck.ck_pruned) && ck.ck_status = "open"
              && ck.ck_variant = v && ck.ck_expires > s.now
            in
            go (i + 1) (if ok then Some i else best) rest
      in
      go 0 None s.checkouts
    in
    let fresh s =
      let k = List.length s.checkouts in
      let ck =
        {
          ck_cust = ci;
          ck_variant = v;
          ck_status = "open";
          ck_pay = "unpaid";
          ck_expires = s.now + checkout_ttl;
          ck_uid = owner_is_user o;
          ck_pruned = false;
          t_status = "open";
          t_pay = "unpaid";
          t_tamper = false;
        }
      in
      { s with checkouts = s.checkouts @ [ ck ]; out = "new " ^ ck_label k }
    in
    match active with
    | None -> fresh s
    | Some k -> (
        let ck = List.nth s.checkouts k in
        match ck.t_status with
        | "open" -> { s with out = "reused " ^ ck_label k }
        | "complete" -> { s with out = "error:invalid" }
        | _ ->
            let s =
              {
                s with
                checkouts =
                  set_nth s.checkouts k (fun ck ->
                      { ck with ck_status = "expired" });
              }
            in
            fresh s)

  let prune s =
    let cut_w = s.now - (webhook_retention_days * day) in
    let cut_c = s.now - (checkout_retention_days * day) in
    let w = ref 0 and c = ref 0 in
    let events =
      List.map
        (fun e ->
          match e.estatus with
          | Some ("processed" | "ignored") when e.eproc < cut_w ->
              incr w;
              { e with estatus = None }
          | _ -> e)
        s.events
    in
    let checkouts =
      List.map
        (fun ck ->
          if
            (not ck.ck_pruned)
            && List.mem ck.ck_status [ "reserved"; "open"; "expired"; "failed" ]
            && ck.ck_pay = "unpaid" && ck.ck_expires < cut_c
          then (
            incr c;
            { ck with ck_pruned = true })
          else ck)
        s.checkouts
    in
    { s with events; checkouts; out = Printf.sprintf "prune w=%d c=%d" !w !c }

  let set_ck_truth s k f = { s with checkouts = set_nth s.checkouts k f }

  let next_state cmd s =
    match cmd with
    | Advance d -> { s with now = s.now + d; out = "ok" }
    | Ensure o ->
        let s, ci = ensure_customer s o in
        { s with out = Printf.sprintf "cust c%d" ci }
    | Unlink o -> unlink s o
    | Cust_updated (ci, v) ->
        let s = { s with cust_truth = replace_assoc ci v s.cust_truth } in
        deliver s "customer.updated" (O_cust ci)
    | Sub_evt (ci, k, ev, st, n) ->
        let s =
          { s with sub_truth = replace_assoc (ci, k) (st, n) s.sub_truth }
        in
        deliver s ev (O_sub (ci, k))
    | Inv_evt (ci, j, ev, st, due, link) ->
        let s =
          {
            s with
            inv_truth = replace_assoc (ci, j) (st, due, link) s.inv_truth;
          }
        in
        deliver s ev (O_inv (ci, j))
    | Ck_start (o, v) -> start_checkout s o v
    | Ck_completed (k, paid, tamper) ->
        let s =
          set_ck_truth s k (fun ck ->
              {
                ck with
                t_status = "complete";
                t_pay = (if paid then "paid" else "unpaid");
                t_tamper = tamper;
              })
        in
        deliver s "checkout.session.completed" (O_ck k)
    | Ck_expired k ->
        let s =
          set_ck_truth s k (fun ck ->
              if ck.t_status = "complete" then ck
              else { ck with t_status = "expired" })
        in
        deliver s "checkout.session.expired" (O_ck k)
    | Ck_async_failed k ->
        let s =
          set_ck_truth s k (fun ck ->
              if ck.t_pay = "paid" then ck
              else { ck with t_status = "complete"; t_pay = "unpaid" })
        in
        deliver s "checkout.session.async_payment_failed" (O_ck k)
    | Replay e ->
        let ev = List.nth s.events e in
        deliver s ~replay:e ev.etype ev.eobj
    | No_object t -> deliver s t O_none
    | Fail_next_hook -> { s with fail_next = true; out = "armed" }
    | Prune -> prune s

  let precond cmd s =
    let nc = List.length s.customers
    and nk = List.length s.checkouts
    and ne = List.length s.events in
    match cmd with
    | Advance d -> d > 0
    | Ensure o | Unlink o -> o >= 0 && o < owner_count
    | Cust_updated (ci, v) -> ci >= 0 && ci < nc && v >= 0 && v <= 2
    | Sub_evt (ci, k, _, _, n) ->
        ci >= 0 && ci < nc && k >= 0 && k < sub_slots && n >= 1 && n <= 3
    | Inv_evt (ci, j, _, _, _, link) -> (
        ci >= 0 && ci < nc && j >= 0 && j < invoice_slots
        && match link with Some k -> k >= 0 && k < sub_slots | None -> true)
    | Ck_start (o, v) -> o >= 0 && o < owner_count && v >= 0 && v <= 1
    | Ck_completed (k, _, _) | Ck_expired k | Ck_async_failed k ->
        k >= 0 && k < nk
    | Replay e -> e >= 0 && e < ne
    | No_object _ | Fail_next_hook | Prune -> true

  let render s =
    let customers =
      List.mapi
        (fun i c ->
          Printf.sprintf "c%d:%s:pm%s:u%d" i
            (if c.anon then "tomb" else Printf.sprintf "o%d" c.owner)
            (match c.pm with Some v -> string_of_int v | None -> "-")
            (if owner_is_user c.owner && not c.anon then 1 else 0))
        s.customers
    in
    let subs =
      List.sort compare s.subs
      |> List.map (fun ((ci, k), sb) ->
          Printf.sprintf "%s:%s:%d" (sub_label ci k) sb.sstatus sb.sitems)
    in
    let invs =
      List.sort compare s.invs
      |> List.map (fun ((ci, j), iv) ->
          Printf.sprintf "%s:%s:%s:%s" (inv_label ci j) iv.istatus
            (if iv.idue then "due" else "nodue")
            (match iv.isub with Some k -> sub_label ci k | None -> "-"))
    in
    let checkouts =
      List.mapi
        (fun k ck ->
          if ck.ck_pruned then ck_label k ^ ":pruned"
          else
            Printf.sprintf "%s:%s:%s:u%d" (ck_label k) ck.ck_status ck.ck_pay
              (if ck.ck_uid then 1 else 0))
        s.checkouts
    in
    let events =
      List.mapi
        (fun i e ->
          Printf.sprintf "e%d:%s" i (Option.value ~default:"absent" e.estatus))
        s.events
    in
    String.concat "\n"
      [
        s.out;
        "C " ^ String.concat " " customers;
        "S " ^ String.concat " " subs;
        "I " ^ String.concat " " invs;
        "K " ^ String.concat " " checkouts;
        "E " ^ String.concat " " events;
      ]
end

(* ------------------------------------------------------------------ *)
(* Command generator                                                    *)
(* ------------------------------------------------------------------ *)

let gen_cmd (s : Model.state) =
  let open QCheck.Gen in
  let nc = List.length s.customers
  and nk = List.length s.checkouts
  and ne = List.length s.events in
  let owner = int_bound (owner_count - 1) in
  let base =
    [
      (2, map (fun d -> Advance d) (oneof_list advances));
      ((if nc = 0 then 4 else 2), map (fun o -> Ensure o) owner);
      (1, map (fun o -> Unlink o) owner);
      (2, map2 (fun o v -> Ck_start (o, v)) owner (int_bound 1));
      (1, return Fail_next_hook);
      (1, return Prune);
      (1, map (fun t -> No_object t) (oneof_list no_object_event_types));
    ]
  in
  let cust = int_bound (max 0 (nc - 1)) in
  let with_customers =
    if nc = 0 then []
    else
      [
        (2, map2 (fun ci v -> Cust_updated (ci, v)) cust (int_bound 2));
        ( 5,
          cust >>= fun ci ->
          int_bound (sub_slots - 1) >>= fun k ->
          oneof_list sub_event_types >>= fun ev ->
          oneof_list sub_statuses >>= fun st ->
          int_range 1 3 >>= fun n -> return (Sub_evt (ci, k, ev, st, n)) );
        ( 6,
          cust >>= fun ci ->
          int_bound (invoice_slots - 1) >>= fun j ->
          oneof_list invoice_event_types >>= fun ev ->
          oneof_list invoice_statuses >>= fun st ->
          bool >>= fun due ->
          option (int_bound (sub_slots - 1)) >>= fun link ->
          return (Inv_evt (ci, j, ev, st, due, link)) );
      ]
  in
  let ck = int_bound (max 0 (nk - 1)) in
  let with_checkouts =
    if nk = 0 then []
    else
      [
        ( 3,
          ck >>= fun k ->
          oneof_weighted [ (4, return true); (1, return false) ] >>= fun paid ->
          oneof_weighted [ (5, return false); (1, return true) ]
          >>= fun tamper -> return (Ck_completed (k, paid, tamper)) );
        (2, map (fun k -> Ck_expired k) ck);
        (1, map (fun k -> Ck_async_failed k) ck);
      ]
  in
  let with_events =
    if ne = 0 then [] else [ (3, map (fun e -> Replay e) (int_bound (ne - 1))) ]
  in
  oneof_weighted (base @ with_customers @ with_checkouts @ with_events)

let arb_cmd s = QCheck.make ~print:show_cmd (gen_cmd s)

(* ------------------------------------------------------------------ *)
(* System under test                                                    *)
(* ------------------------------------------------------------------ *)

let base_migrations_sql =
  "CREATE TABLE users (\n\
  \  id UUID PRIMARY KEY,\n\
  \  email TEXT NOT NULL UNIQUE\n\
   );\n\
   CREATE TABLE jobs (\n\
  \  id BIGSERIAL PRIMARY KEY,\n\
  \  queue TEXT NOT NULL DEFAULT 'default',\n\
  \  job_name TEXT NOT NULL,\n\
  \  payload_version INTEGER NOT NULL DEFAULT 1,\n\
  \  payload JSONB NOT NULL,\n\
  \  attempts INTEGER NOT NULL DEFAULT 0,\n\
  \  max_attempts INTEGER NOT NULL DEFAULT 5,\n\
  \  available_at TIMESTAMPTZ NOT NULL DEFAULT now(),\n\
  \  leased_until TIMESTAMPTZ,\n\
  \  leased_by TEXT,\n\
  \  created_at TIMESTAMPTZ NOT NULL DEFAULT now()\n\
   );\n\
   CREATE TABLE stm_hook_log (\n\
  \  id BIGSERIAL PRIMARY KEY,\n\
  \  hook TEXT NOT NULL,\n\
  \  subject TEXT NOT NULL\n\
   );\n"

let base_migrations_sqlite =
  "CREATE TABLE users (\n\
  \  id TEXT PRIMARY KEY,\n\
  \  email TEXT NOT NULL UNIQUE\n\
   );\n\
   CREATE TABLE jobs (\n\
  \  id INTEGER PRIMARY KEY AUTOINCREMENT,\n\
  \  queue TEXT NOT NULL DEFAULT 'default',\n\
  \  job_name TEXT NOT NULL,\n\
  \  payload_version INTEGER NOT NULL DEFAULT 1,\n\
  \  payload TEXT NOT NULL,\n\
  \  attempts INTEGER NOT NULL DEFAULT 0,\n\
  \  max_attempts INTEGER NOT NULL DEFAULT 5,\n\
  \  available_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),\n\
  \  leased_until TEXT,\n\
  \  leased_by TEXT,\n\
  \  created_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))\n\
   );\n\
   CREATE TABLE stm_hook_log (\n\
  \  id INTEGER PRIMARY KEY AUTOINCREMENT,\n\
  \  hook TEXT NOT NULL,\n\
  \  subject TEXT NOT NULL\n\
   );\n"

let migration_files =
  [
    ("0000_create_base.sql", base_migrations_sql);
    ("0000_create_base.sqlite.sql", base_migrations_sqlite);
    ("0001_create_billing_tables.sql", Store.Migration.postgres_sql);
    ("0001_create_billing_tables.sqlite.sql", Store.Migration.sqlite_sql);
  ]

(* Per-process directory so concurrent runs from other worktrees never share
   or overwrite migration files; removed at exit. *)
let migrations_dir =
  let dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel-facture-stm-migrations-%d" (Unix.getpid ()))
  in
  if not (Sys.file_exists dir) then Unix.mkdir dir 0o700;
  List.iter
    (fun (name, contents) ->
      let oc = open_out_bin (Filename.concat dir name) in
      output_string oc contents;
      close_out oc)
    migration_files;
  at_exit (fun () ->
      List.iter
        (fun (name, _) ->
          try Sys.remove (Filename.concat dir name) with Sys_error _ -> ())
        migration_files;
      try Unix.rmdir dir with Unix.Unix_error _ -> ());
  dir

let unit_req sql =
  Caqti_request.Infix.((Caqti_type.unit ->. Caqti_type.unit) @@ sql)

let reset_tables pool =
  List.iter
    (fun table ->
      Camavel_db.Query.On_pool.exec ~name:"stm.reset" pool
        (unit_req ("DELETE FROM " ^ table))
        ())
    [
      "stm_hook_log";
      "billing_invoices";
      "billing_subscription_items";
      "billing_subscriptions";
      "billing_checkout_sessions";
      "billing_webhook_events";
      "billing_customers";
    ]

let seed_users pool =
  let req =
    if Camavel_db.Pool.dialect pool = Camavel_db.Dialect.Postgres then
      Caqti_request.Infix.(
        (Caqti_type.(t2 string string) ->. Caqti_type.unit)
        @@ "INSERT INTO users (id, email) VALUES (?::text::uuid, ?)")
    else
      Caqti_request.Infix.(
        (Caqti_type.(t2 string string) ->. Caqti_type.unit)
        @@ "INSERT INTO users (id, email) VALUES (?, ?)")
  in
  Array.iteri
    (fun i id ->
      Camavel_db.Query.On_pool.exec ~name:"stm.seed_user" pool req
        (id, Printf.sprintf "stm-user-%d@example.test" i))
    user_id_strings

let insert_hook_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string string) ->. Caqti_type.unit)
    @@ "INSERT INTO stm_hook_log (hook, subject) VALUES (?, ?)")

let list_hooks_req =
  Caqti_request.Infix.(
    (Caqti_type.unit ->* Caqti_type.(t2 string string))
    @@ "SELECT hook, subject FROM stm_hook_log ORDER BY id")

(* One-shot hook failure injection shared with the service hooks. *)
let fail_next_hook = ref false

let record_hook tx name subject =
  if !fail_next_hook then (
    fail_next_hook := false;
    Error "stm_injected_hook_failure")
  else (
    Camavel_db.Query.exec ~name:"stm.insert_hook" tx insert_hook_req
      (name, subject);
    Ok ())

let hooks =
  {
    Stripe.Hooks.empty with
    on_checkout_payment_succeeded =
      Some
        (fun tx (c : Stripe.Hooks.checkout_completed) ->
          record_hook tx "checkout_paid" ("res:" ^ c.checkout.id));
    on_subscription_synced =
      Some
        (fun tx (sub : Subscription.t) ->
          record_hook tx "sub_synced"
            (Ids.Subscription_id.to_string sub.stripe_subscription_id));
    on_subscription_canceled =
      Some
        (fun tx (sub : Subscription.t) ->
          record_hook tx "sub_canceled"
            (Ids.Subscription_id.to_string sub.stripe_subscription_id));
    on_invoice_paid =
      Some
        (fun tx (inv : Store.invoice) ->
          record_hook tx "invoice_paid"
            (Ids.Invoice_id.to_string inv.stripe_invoice_id));
    on_payment_recovered =
      Some
        (fun tx (inv : Store.invoice) ->
          record_hook tx "recovered"
            (Ids.Invoice_id.to_string inv.stripe_invoice_id));
    on_payment_failed =
      Some
        (fun tx (inv : Store.invoice) ->
          record_hook tx "payment_failed"
            (Ids.Invoice_id.to_string inv.stripe_invoice_id));
    on_payment_action_required =
      Some
        (fun tx (inv : Store.invoice) ->
          record_hook tx "action_required"
            (Ids.Invoice_id.to_string inv.stripe_invoice_id));
  }

let sub_stripe_id ci k = Printf.sprintf "sub_stm_%d_%d" ci k
let inv_stripe_id ci j = Printf.sprintf "in_stm_%d_%d" ci j
let event_id_string i = Printf.sprintf "evt_stm_%06d" i

(* A minimal settable clock. Unlike [Eio_mock.Clock] it does not trace every
   update, which keeps soak logs readable without private Eio APIs. *)
module Silent_clock = struct
  type t = float ref
  type time = float

  let now t = !t

  (* Time only moves through [Advance], so timeouts never fire on their own
     (matching [Eio_mock.Clock], which also blocks sleepers until set). *)
  let sleep_until _ _ = Eio.Fiber.await_cancel ()
end

let make_silent_clock start =
  let state = ref start in
  let clock : float Eio.Time.clock_ty Eio.Resource.t =
    Eio.Resource.T (state, Eio.Time.Pi.clock (module Silent_clock))
  in
  (state, clock)

type sut_checkout = {
  res_id : string;
  cs_id : string;
  cust_ix : int;
  variant : int;
  mutable t_status : string;
  mutable t_pay : string;
  mutable t_tamper : bool;
}

type sut_event = {
  ev_type : string;
  ev_object : string option;
  ev_customer : string option;
}

type sut = {
  pool : Camavel_db.Pool.t;
  clock_state : float ref;
  fake : Fake_stripe.t;
  service : Stripe.service;
  mutable now : int;
  mutable custs : string list;
  mutable cks : sut_checkout list;
  mutable events : sut_event list;
}

let index_of p l =
  let rec go i = function
    | [] -> None
    | x :: rest -> if p x then Some i else go (i + 1) rest
  in
  go 0 l

let cust_index sut cus =
  match index_of (String.equal cus) sut.custs with
  | Some i -> i
  | None ->
      sut.custs <- sut.custs @ [ cus ];
      List.length sut.custs - 1

let make_sut pool =
  fail_next_hook := false;
  reset_tables pool;
  let clock_state, clock = make_silent_clock (float_of_int base_time) in
  let fake = Fake_stripe.create ~clock ~livemode:false () in
  let service =
    Stripe.create_for_test ~pool ~clock ~client:(Fake_stripe.client fake)
      ~secret_key:(Fake_stripe.secret_key fake)
      ~webhook_secret:(Fake_stripe.webhook_secret fake)
      ~execution_mode:Stripe.Config.Inline_in_request ~hooks ()
  in
  {
    pool;
    clock_state;
    fake;
    service;
    now = 0;
    custs = [];
    cks = [];
    events = [];
  }

let now_ptime sut =
  Option.get (Ptime.of_float_s (float_of_int (base_time + sut.now)))

let checkout_json sut (ck : sut_checkout) =
  let cus = List.nth sut.custs ck.cust_ix in
  let amount = (2900 * (ck.variant + 1)) + if ck.t_tamper then 1 else 0 in
  `Assoc
    ([
       ("id", `String ck.cs_id);
       ("object", `String "checkout.session");
       ("livemode", `Bool false);
       ("mode", `String "payment");
       ("status", `String ck.t_status);
       ("payment_status", `String ck.t_pay);
       ("customer", `String cus);
       ("currency", `String "usd");
       ("amount_total", `Int amount);
       ("url", `String ("https://checkout.stripe.com/c/pay/" ^ ck.cs_id));
       ("metadata", `Assoc [ ("reservation_id", `String ck.res_id) ]);
     ]
    @
    if ck.t_pay = "paid" then
      [ ("payment_intent", `String ("pi_stm_" ^ ck.res_id)) ]
    else [])

let http_of_response resp = Camavel_http.Response.status resp

let deliver sut ~ix ev =
  let event_id = Ids.Event_id.of_string_exn (event_id_string ix) in
  let resp =
    match ev.ev_object with
    | Some object_id ->
        Fake_stripe.deliver_event sut.fake ~service:sut.service ~event_id
          ~event_type:ev.ev_type ~object_id
          ?customer_id:(Option.map Ids.Customer_id.of_string_exn ev.ev_customer)
          ()
    | None ->
        (* A verified envelope whose data.object carries no [id]. *)
        let ts = Int64.of_int (base_time + sut.now) in
        let body =
          Yojson.Safe.to_string
            (`Assoc
               [
                 ("id", `String (event_id_string ix));
                 ("object", `String "event");
                 ("api_version", `String Stripe.Config.default_api_version);
                 ("created", `Intlit (Int64.to_string ts));
                 ("livemode", `Bool false);
                 ("type", `String ev.ev_type);
                 ( "data",
                   `Assoc [ ("object", `Assoc [ ("object", `String "x") ]) ] );
               ])
        in
        let sig_hdr =
          Camavel_http.Webhook_sig.sign
            ~secret:(Fake_stripe.webhook_secret sut.fake)
            ~timestamp:ts ~body
        in
        Stripe.Webhook.handle sut.service
          (Camavel_http.Request.make_test
             ~headers:
               [
                 ("Content-Type", "application/json");
                 (Camavel_http.Webhook_sig.default_header_name, sig_hdr);
               ]
             ~body Camavel_http.Method.POST "/webhooks/stripe")
  in
  let http = http_of_response resp in
  let dup =
    Yojson.Safe.(
      try
        match from_string (Camavel_http.Response.body_string resp) with
        | `Assoc fields -> List.assoc_opt "duplicate" fields = Some (`Bool true)
        | _ -> false
      with _ -> false)
  in
  (http, dup)

let new_event sut ev =
  let ix = List.length sut.events in
  sut.events <- sut.events @ [ ev ];
  ix

let read_hooks sut =
  let rows =
    Camavel_db.Query.On_pool.collect_list ~name:"stm.list_hooks" sut.pool
      list_hooks_req ()
  in
  Camavel_db.Query.On_pool.exec ~name:"stm.reset" sut.pool
    (unit_req "DELETE FROM stm_hook_log")
    ();
  List.map
    (fun (hook, subject) ->
      let label =
        if String.starts_with ~prefix:"res:" subject then
          let rid = String.sub subject 4 (String.length subject - 4) in
          match index_of (fun c -> String.equal c.res_id rid) sut.cks with
          | Some k -> ck_label k
          | None -> "k?"
        else
          match String.split_on_char '_' subject with
          | [ "sub"; "stm"; ci; k ] -> Printf.sprintf "s%s.%s" ci k
          | [ "in"; "stm"; ci; j ] -> Printf.sprintf "i%s.%s" ci j
          | _ -> subject
      in
      (hook, label))
    rows

let deliver_and_render sut ~ix ev =
  let http, dup = deliver sut ~ix ev in
  let hooks = read_hooks sut in
  Printf.sprintf "http=%d%s hooks=%s" http
    (if dup then " duplicate" else "")
    (Model.render_hooks hooks)

let customer_json cus v =
  `Assoc
    [
      ("id", `String cus);
      ("object", `String "customer");
      ("livemode", `Bool false);
      ("tax_exempt", `String "none");
      ( "invoice_settings",
        `Assoc
          [
            ( "default_payment_method",
              if v = 0 then `Null
              else
                `Assoc
                  [
                    ("id", `String (Printf.sprintf "pm_stm_%d" v));
                    ("object", `String "payment_method");
                    ("type", `String "card");
                    ( "card",
                      `Assoc
                        [
                          ("brand", `String (card_brand v));
                          ("last4", `String (card_last4 v));
                          ("exp_month", `Int 12);
                          ("exp_year", `Int 2031);
                        ] );
                  ] );
          ] );
    ]

let exec_cmd sut cmd =
  match cmd with
  | Advance d ->
      sut.now <- sut.now + d;
      sut.clock_state := float_of_int (base_time + sut.now);
      "ok"
  | Ensure o -> (
      match Stripe.Customers.ensure sut.service ~owner:owners.(o) () with
      | Ok c ->
          Printf.sprintf "cust c%d"
            (cust_index sut (Ids.Customer_id.to_string c.stripe_customer_id))
      | Error _ -> "cust error")
  | Unlink o ->
      Printf.sprintf "unlink %b"
        (Stripe.Privacy.unlink_billable sut.service ~owner:owners.(o))
  | Cust_updated (ci, v) ->
      let cus = List.nth sut.custs ci in
      Fake_stripe.set_customer_json sut.fake
        ~id:(Ids.Customer_id.of_string_exn cus)
        (customer_json cus v);
      let ev =
        {
          ev_type = "customer.updated";
          ev_object = Some cus;
          ev_customer = None;
        }
      in
      deliver_and_render sut ~ix:(new_event sut ev) ev
  | Sub_evt (ci, k, etype, st, n) ->
      let cus = List.nth sut.custs ci in
      let sid = sub_stripe_id ci k in
      let start_s = Int64.of_int (base_time + sut.now) in
      let end_s = Int64.add start_s (Int64.of_int (30 * day)) in
      let items =
        List.init n (fun i ->
            {
              Fake_stripe.item_id =
                Ids.Subscription_item_id.of_string_exn
                  (Printf.sprintf "si_stm_%d_%d_%d" ci k i);
              price_id =
                Ids.Price_id.of_string_exn (Printf.sprintf "price_stm_%d" i);
              product_id = Ids.Product_id.of_string_exn "prod_stm";
              billing_scheme = Subscription.Licensed;
              meter_event_name = None;
              quantity = Some (i + 1);
              current_period_start_s = Some start_s;
              current_period_end_s = Some end_s;
            })
      in
      Fake_stripe.set_subscription_json sut.fake
        ~id:(Ids.Subscription_id.of_string_exn sid)
        (Fake_stripe.subscription_json_with_items
           ~id:(Ids.Subscription_id.of_string_exn sid)
           ~customer_id:(Ids.Customer_id.of_string_exn cus)
           ~status:st ~items ~current_period_start_s:start_s
           ~current_period_end_s:end_s ());
      let ev =
        { ev_type = etype; ev_object = Some sid; ev_customer = Some cus }
      in
      deliver_and_render sut ~ix:(new_event sut ev) ev
  | Inv_evt (ci, j, etype, st, due, link) ->
      let cus = List.nth sut.custs ci in
      let iid = inv_stripe_id ci j in
      Fake_stripe.set_invoice_json sut.fake
        ~id:(Ids.Invoice_id.of_string_exn iid)
        (Fake_stripe.invoice_json
           ~id:(Ids.Invoice_id.of_string_exn iid)
           ~customer_id:(Ids.Customer_id.of_string_exn cus)
           ?subscription_id:
             (Option.map
                (fun k ->
                  Ids.Subscription_id.of_string_exn (sub_stripe_id ci k))
                link)
           ~status:st
           ~amount_due_minor:(if due then 2900L else 0L)
           ~created_s:(Int64.of_int (base_time + sut.now))
           ());
      let ev =
        { ev_type = etype; ev_object = Some iid; ev_customer = Some cus }
      in
      deliver_and_render sut ~ix:(new_event sut ev) ev
  | Ck_start (o, v) -> (
      let owner = owners.(o) in
      let result =
        Stripe.Checkout.start_payment sut.service ~owner
          ~items:
            [
              Stripe.Checkout.Price
                {
                  price =
                    Ids.Price_id.of_string_exn
                      (Printf.sprintf "price_stm_v%d" v);
                  quantity = Some (v + 1);
                };
            ]
          ~expected_amount:(Money.usd_cents (Int64.of_int (2900 * (v + 1))))
          ~success_url:"https://app.example.test/billing/ok"
          ~cancel_url:"https://app.example.test/billing/cancel" ()
      in
      let cust_ix =
        match Store.find_customer_by_owner sut.pool owner with
        | Some c ->
            cust_index sut (Ids.Customer_id.to_string c.stripe_customer_id)
        | None -> -1
      in
      match result with
      | Ok started -> (
          let rid = started.reservation.id in
          match index_of (fun c -> String.equal c.res_id rid) sut.cks with
          | Some k ->
              (if started.reused then "reused " else "new-again ") ^ ck_label k
          | None ->
              sut.cks <-
                sut.cks
                @ [
                    {
                      res_id = rid;
                      cs_id =
                        Ids.Checkout_session_id.to_string started.stripe_id;
                      cust_ix;
                      variant = v;
                      t_status = "open";
                      t_pay = "unpaid";
                      t_tamper = false;
                    };
                  ];
              (if started.reused then "reused-unknown " else "new ")
              ^ ck_label (List.length sut.cks - 1))
      | Error (Stripe.Checkout.Invalid_input _) -> "error:invalid"
      | Error (Stripe.Checkout.Stripe_api _) -> "error:stripe")
  | Ck_completed (k, paid, tamper) ->
      let ck = List.nth sut.cks k in
      ck.t_status <- "complete";
      ck.t_pay <- (if paid then "paid" else "unpaid");
      ck.t_tamper <- tamper;
      Fake_stripe.set_checkout_json sut.fake
        ~id:(Ids.Checkout_session_id.of_string_exn ck.cs_id)
        (checkout_json sut ck);
      let ev =
        {
          ev_type = "checkout.session.completed";
          ev_object = Some ck.cs_id;
          ev_customer = Some (List.nth sut.custs ck.cust_ix);
        }
      in
      deliver_and_render sut ~ix:(new_event sut ev) ev
  | Ck_expired k ->
      let ck = List.nth sut.cks k in
      if ck.t_status <> "complete" then ck.t_status <- "expired";
      Fake_stripe.set_checkout_json sut.fake
        ~id:(Ids.Checkout_session_id.of_string_exn ck.cs_id)
        (checkout_json sut ck);
      let ev =
        {
          ev_type = "checkout.session.expired";
          ev_object = Some ck.cs_id;
          ev_customer = Some (List.nth sut.custs ck.cust_ix);
        }
      in
      deliver_and_render sut ~ix:(new_event sut ev) ev
  | Ck_async_failed k ->
      let ck = List.nth sut.cks k in
      if ck.t_pay <> "paid" then (
        ck.t_status <- "complete";
        ck.t_pay <- "unpaid");
      Fake_stripe.set_checkout_json sut.fake
        ~id:(Ids.Checkout_session_id.of_string_exn ck.cs_id)
        (checkout_json sut ck);
      let ev =
        {
          ev_type = "checkout.session.async_payment_failed";
          ev_object = Some ck.cs_id;
          ev_customer = Some (List.nth sut.custs ck.cust_ix);
        }
      in
      deliver_and_render sut ~ix:(new_event sut ev) ev
  | Replay e -> deliver_and_render sut ~ix:e (List.nth sut.events e)
  | No_object t ->
      let ev = { ev_type = t; ev_object = None; ev_customer = None } in
      deliver_and_render sut ~ix:(new_event sut ev) ev
  | Fail_next_hook ->
      fail_next_hook := true;
      "armed"
  | Prune -> (
      match
        Prune.run ~pool:sut.pool ~now:(now_ptime sut)
          ~webhook_days:webhook_retention_days
          ~checkout_days:checkout_retention_days ~dry_run:false ()
      with
      | Ok r ->
          Printf.sprintf "prune w=%d c=%d" r.webhook_events r.expired_checkouts
      | Error _ -> "prune error")

let pm_variant_of_last4 = function
  | Some "4242" -> "1"
  | Some "1881" -> "2"
  | Some other -> "?" ^ other
  | None -> "-"

let owner_label (c : Store.customer) =
  if String.starts_with ~prefix:"erased:" c.owner_id then "tomb"
  else
    match
      index_of
        (fun o ->
          String.equal (Billable.owner_kind o) c.owner_kind
          && String.equal (Billable.owner_id o) c.owner_id)
        (Array.to_list owners)
    with
    | Some i -> Printf.sprintf "o%d" i
    | None -> "o?" ^ c.owner_id

let snapshot sut =
  let customers =
    List.mapi
      (fun i cus ->
        match
          Store.find_customer_by_stripe_id sut.pool
            (Ids.Customer_id.of_string_exn cus)
        with
        | None -> Printf.sprintf "c%d:missing" i
        | Some c ->
            let tomb = Option.is_some c.anonymized_at in
            let label = owner_label c in
            let label =
              if tomb && label <> "tomb" then "anon-but-" ^ label
              else if (not tomb) && label = "tomb" then "tomb-not-anon"
              else label
            in
            Printf.sprintf "c%d:%s:pm%s:u%d" i label
              (pm_variant_of_last4 c.pm_last4)
              (if Option.is_some c.user_id then 1 else 0))
      sut.custs
  in
  let local_subs =
    List.concat
      (List.mapi
         (fun ci _ ->
           List.filter_map
             (fun k ->
               Option.map
                 (fun sub -> ((ci, k), sub))
                 (Store.find_subscription_by_stripe_id sut.pool
                    (Ids.Subscription_id.of_string_exn (sub_stripe_id ci k))))
             (List.init sub_slots Fun.id))
         sut.custs)
  in
  let subs =
    List.map
      (fun ((ci, k), (sub : Subscription.t)) ->
        Printf.sprintf "%s:%s:%d" (sub_label ci k)
          (Subscription.status_to_string sub.stripe_status)
          (List.length sub.items))
      local_subs
  in
  let invs =
    List.concat
      (List.mapi
         (fun ci _ ->
           List.filter_map
             (fun j ->
               Option.map
                 (fun (inv : Store.invoice) ->
                   let link =
                     match inv.subscription_id with
                     | None -> "-"
                     | Some sid -> (
                         match
                           List.find_opt
                             (fun (_, (sub : Subscription.t)) ->
                               String.equal sub.id sid)
                             local_subs
                         with
                         | Some ((sci, k), _) when sci = ci -> sub_label ci k
                         | Some ((sci, k), _) -> "foreign-" ^ sub_label sci k
                         | None -> "unknown")
                   in
                   Printf.sprintf "%s:%s:%s:%s" (inv_label ci j)
                     (Store.invoice_status_to_string inv.status)
                     (if Int64.compare inv.amount_due_minor 0L > 0 then "due"
                      else "nodue")
                     link)
                 (Store.find_invoice_by_stripe_id sut.pool
                    (Ids.Invoice_id.of_string_exn (inv_stripe_id ci j))))
             (List.init invoice_slots Fun.id))
         sut.custs)
  in
  let checkouts =
    List.mapi
      (fun k ck ->
        match
          Camavel_db.Tx.transaction sut.pool (fun tx ->
              Ok (Store.find_checkout_by_id_tx tx ck.res_id))
        with
        | Ok None -> ck_label k ^ ":pruned"
        | Ok (Some (cs : Store.checkout_session)) ->
            Printf.sprintf "%s:%s:%s:u%d" (ck_label k)
              (Store.checkout_status_to_string cs.status)
              (Store.payment_status_to_string cs.payment_status)
              (if Option.is_some cs.user_id then 1 else 0)
        | Error () -> ck_label k ^ ":read-error")
      sut.cks
  in
  let events =
    List.mapi
      (fun i _ ->
        match
          Store.find_webhook_event_by_stripe_id sut.pool
            (Ids.Event_id.of_string_exn (event_id_string i))
        with
        | None -> Printf.sprintf "e%d:absent" i
        | Some e ->
            Printf.sprintf "e%d:%s" i (Store.webhook_status_to_string e.status))
      sut.events
  in
  String.concat "\n"
    [
      "C " ^ String.concat " " customers;
      "S " ^ String.concat " " subs;
      "I " ^ String.concat " " invs;
      "K " ^ String.concat " " checkouts;
      "E " ^ String.concat " " events;
    ]

(* ------------------------------------------------------------------ *)
(* STM specification                                                    *)
(* ------------------------------------------------------------------ *)

let last_mismatch : string option ref = ref None
let coverage : (string, int) Hashtbl.t = Hashtbl.create 64

let bump key =
  Hashtbl.replace coverage key
    (1 + Option.value ~default:0 (Hashtbl.find_opt coverage key))

let contains_sub needle hay =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  go 0

let record_coverage c out =
  bump "commands";
  bump ("cmd:" ^ List.hd (String.split_on_char ' ' (show_cmd c)));
  List.iter
    (fun (needle, key) -> if contains_sub needle out then bump key)
    [
      ("http=500", "outcome:http500");
      ("duplicate", "outcome:duplicate");
      ("reused ", "outcome:checkout_reused");
      ("error:invalid", "outcome:checkout_rejected");
      ("unlink true", "outcome:unlinked");
      ("checkout_paid:", "hook:checkout_paid");
      ("sub_synced:", "hook:sub_synced");
      ("sub_canceled:", "hook:sub_canceled");
      ("invoice_paid:", "hook:invoice_paid");
      ("recovered:", "hook:recovered");
      ("payment_failed:", "hook:payment_failed");
      ("action_required:", "hook:action_required");
    ];
  if String.starts_with ~prefix:"prune" out && not (contains_sub "w=0 c=0" out)
  then bump "outcome:prune_deleted_rows"

let print_coverage () =
  let rows =
    Hashtbl.fold (fun k v acc -> (k, v) :: acc) coverage [] |> List.sort compare
  in
  Printf.printf "coverage: %s\n%!"
    (String.concat ", "
       (List.map (fun (k, v) -> Printf.sprintf "%s=%d" k v) rows))

module Make_spec (E : sig
  val pool : Camavel_db.Pool.t
end) =
struct
  type nonrec cmd = cmd
  type state = Model.state
  type nonrec sut = sut

  let arb_cmd = arb_cmd
  let init_state = Model.init
  let show_cmd = show_cmd
  let next_state = Model.next_state
  let precond = Model.precond
  let init_sut () = make_sut E.pool
  let cleanup _ = fail_next_hook := false

  let run c sut =
    let out =
      try exec_cmd sut c with exn -> "exception " ^ Printexc.to_string exn
    in
    record_coverage c out;
    STM.Res (STM.string, out ^ "\n" ^ snapshot sut)

  let postcond c (s : state) (res : STM.res) =
    let expected = Model.render (Model.next_state c s) in
    match res with
    | STM.Res ((STM.String, _), (actual : string)) ->
        if String.equal actual expected then true
        else (
          last_mismatch :=
            Some
              (Printf.sprintf
                 "command: %s\n--- expected (model)\n%s\n--- actual (sut)\n%s"
                 (show_cmd c) expected actual);
          false)
    | _ -> false
end

(* ------------------------------------------------------------------ *)
(* Deterministic regression ratchet (shrunk traces)                     *)
(* ------------------------------------------------------------------ *)

(* Each entry is a shrunk counterexample found by the soak. They run on every
   [dune runtest] against SQLite and PostgreSQL 16. *)
let regressions : (string * cmd list) list =
  [
    (* Bug 1 (shrunk, FACTURE_STM_SEED=1): a delayed [invoice.finalized]
       reconciled after the payment settled stores the authoritative [paid]
       status without firing [on_invoice_paid]; the later [invoice.paid]
       delivery then sees [prev_status = paid] and the receipt hook is lost. *)
    ( "late invoice.finalized observing paid fires on_invoice_paid",
      [
        Ck_start (1, 0);
        Inv_evt (0, 1, "invoice.finalized", "paid", true, None);
        Inv_evt (0, 1, "invoice.paid", "paid", false, None);
      ] );
    (* Bug 1, dunning variant: a delayed [invoice.payment_failed] processed after
       a past_due subscription recovered must fire [on_invoice_paid] and
       [on_payment_recovered] exactly once, and the real [invoice.paid] must
       not fire them again. *)
    ( "late invoice.payment_failed after recovery fires paid and recovered once",
      [
        Ensure 2;
        Sub_evt (0, 0, "customer.subscription.updated", "past_due", 1);
        Inv_evt (0, 0, "invoice.payment_failed", "paid", false, Some 0);
        Inv_evt (0, 0, "invoice.paid", "paid", false, Some 0);
        Replay 2;
      ] );
    (* Bug 2: a checkout completed after the customer was GDPR-unlinked still
       fired [on_checkout_payment_succeeded]. Paid history must be recorded
       while user-facing fulfillment hooks stay suppressed. *)
    ( "checkout completed after GDPR unlink records history without hooks",
      [ Ck_start (0, 0); Unlink 0; Ck_completed (0, true, false); Replay 0 ] );
  ]

(* ------------------------------------------------------------------ *)
(* Test drivers                                                         *)
(* ------------------------------------------------------------------ *)

module type AGREE = sig
  val agree_prop : cmd list -> bool
  val agree_test : count:int -> name:string -> QCheck.Test.t
end

let with_spec pool f =
  seed_users pool;
  let module Spec = Make_spec (struct
    let pool = pool
  end) in
  let module Seq = STM_sequential.Make (Spec) in
  f (module Seq : AGREE)

let report_mismatch () =
  match !last_mismatch with
  | Some m -> Printf.printf "\nLast model/SUT mismatch:\n%s\n%!" m
  | None -> ()

let soak dialect pool =
  with_spec pool (fun (module Seq : AGREE) ->
      let stm_count = stm_count dialect in
      let name =
        Printf.sprintf "facture state machine [%s]"
          (match dialect with
          | Camavel_db.Dialect.Sqlite -> "sqlite"
          | Camavel_db.Dialect.Postgres -> "postgres")
      in
      Printf.printf "FACTURE_STM_SEED=%d FACTURE_STM_COUNT=%d (%s)\n%!" stm_seed
        stm_count name;
      last_mismatch := None;
      Hashtbl.reset coverage;
      let started = Unix.gettimeofday () in
      let rand = Random.State.make [| stm_seed |] in
      let code =
        QCheck_base_runner.run_tests ~colors:false ~verbose:true ~rand
          [ Seq.agree_test ~count:stm_count ~name ]
      in
      Printf.printf "%s: %d sequences in %.2fs\n%!" name stm_count
        (Unix.gettimeofday () -. started);
      print_coverage ();
      if code <> 0 then (
        report_mismatch ();
        Alcotest.failf
          "state machine disagreement (reproduce with FACTURE_STM_SEED=%d \
           FACTURE_STM_COUNT=%d)"
          stm_seed stm_count))

let regression cmds _dialect pool =
  with_spec pool (fun (module Seq : AGREE) ->
      last_mismatch := None;
      let ok =
        try Seq.agree_prop cmds
        with exn ->
          Printf.printf "%s\n%!" (Printexc.to_string exn);
          false
      in
      if not ok then (
        report_mismatch ();
        Alcotest.fail "regression trace disagrees with the model"))

let () =
  Mirage_crypto_rng_unix.use_default ();
  Alcotest.run "camavel_facture_stm"
    [
      ( "regressions",
        List.concat_map
          (fun (name, cmds) ->
            Db_harness.dual_dialect_cases ~migrations_dir name (regression cmds))
          regressions );
      ( "soak",
        Db_harness.dual_dialect_cases ~migrations_dir
          "randomized command sequences agree with the reference model" soak );
    ]
