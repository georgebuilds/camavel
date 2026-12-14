(* MIT License. Subscription entitlement requirements and evaluation. *)

type requirement =
  | Subscribed of { name : string; allow_grace : bool }
  | Has_price of { name : string; price : Ids.Price_id.t; allow_grace : bool }
  | Any_active of { allow_grace : bool }
  | Custom of
      (Store.customer option -> Subscription.t list -> now:Ptime.t -> bool)

let subscribed ?(name = Subscription.default_name) ?(allow_grace = true) () =
  Subscribed { name; allow_grace }

let has_price ?(name = Subscription.default_name) ?(allow_grace = true) price =
  Has_price { name; price; allow_grace }

let any_active ?(allow_grace = true) () = Any_active { allow_grace }

let generic_trial_active ~now customer =
  match customer with
  | Some (c : Store.customer) when Option.is_none c.anonymized_at ->
      Subscription.on_generic_trial ~now ~trial_ends_at:c.trial_ends_at
  | _ -> false

let satisfies ~now ~customer ~subscriptions = function
  | Subscribed { name; allow_grace } ->
      let matching =
        List.exists
          (fun (sub : Subscription.t) ->
            String.equal sub.subscription_name name
            && Subscription.valid ~allow_grace ~now sub)
          subscriptions
      in
      matching
      || String.equal name Subscription.default_name
         && generic_trial_active ~now customer
  | Has_price { name; price; allow_grace } ->
      List.exists
        (fun (sub : Subscription.t) ->
          String.equal sub.subscription_name name
          && Subscription.valid ~allow_grace ~now sub
          && Subscription.has_price price sub)
        subscriptions
  | Any_active { allow_grace } ->
      List.exists (Subscription.valid ~allow_grace ~now) subscriptions
      || generic_trial_active ~now customer
  | Custom pred -> pred customer subscriptions ~now

let check pool ~now ~owner req =
  match Store.find_customer_by_owner pool owner with
  | None -> satisfies ~now ~customer:None ~subscriptions:[] req
  | Some customer ->
      let subscriptions =
        Store.list_subscriptions_for_customer pool ~customer_id:customer.id
      in
      satisfies ~now ~customer:(Some customer) ~subscriptions req

let check_tx tx ~now ~owner req =
  match Store.find_customer_by_owner_tx tx owner with
  | None -> satisfies ~now ~customer:None ~subscriptions:[] req
  | Some customer ->
      let subscriptions =
        Store.list_subscriptions_for_customer_tx tx ~customer_id:customer.id
      in
      satisfies ~now ~customer:(Some customer) ~subscriptions req
