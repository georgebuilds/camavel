(* MIT License. Test helpers for issuing camavel_sanctum tokens. *)

type issued = { token : Camavel_sanctum.Store.token; plain : string }

let authorization_header issued = ("Authorization", "Bearer " ^ issued.plain)

let now clock =
  match Ptime.of_float_s (Eio.Time.now clock) with
  | Some now -> now
  | None -> Ptime.epoch

let add_days time days =
  match Ptime.add_span time (Ptime.Span.of_int_s (days * 86_400)) with
  | Some later -> later
  | None -> time

let issue ~clock ~pool ~user_id ?(name = "test token")
    ?(abilities = [ "posts:read" ]) ?(origin = Camavel_sanctum.Store.Cli)
    ?origin_ref ?created_at ?expires_at () =
  let created_at = Option.value created_at ~default:(now clock) in
  let expires_at = Option.value expires_at ~default:(add_days created_at 90) in
  let generated = Camavel_sanctum.Token.generate () in
  let id = Camavel.Uuid_v7.generate_string ~clock () in
  let inserted =
    Camavel_db.Tx.transaction pool (fun tx ->
        let row =
          Camavel_sanctum.Store.insert tx ~id ~user_id ~name
            ~lookup_id:(Camavel_sanctum.Token.lookup_id generated)
            ~token_hash:(Camavel_sanctum.Token.hash generated)
            ~abilities ~origin ?origin_ref ~created_at ~expires_at ()
        in
        Ok row)
  in
  match inserted with
  | Ok token ->
      let plain =
        Camavel_sanctum.Token.Plain.reveal
          (Camavel_sanctum.Token.plain generated)
      in
      { token; plain }
  | Error () -> failwith "Camavel_sanctum_testing.issue: transaction failed"
