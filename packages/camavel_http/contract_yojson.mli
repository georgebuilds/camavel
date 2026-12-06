(** Server-side [Yojson.Safe.t] encoder, decoder, and round-trip fixture
    verifier for [Camavel_shared.Contract.t] schemas. *)

(** {1 Types and operations} *)

type decode_error = { path : string list; message : string }

type fixture_error = {
  contract_name : string;
  fixture : string;
  reason : string;
}

val wire_to_yojson : Camavel_shared.Contract.Wire.t -> Yojson.Safe.t

val wire_of_yojson :
  Yojson.Safe.t -> (Camavel_shared.Contract.Wire.t, string) result

val encode : 'a Camavel_shared.Contract.t -> 'a -> Yojson.Safe.t

val decode :
  'a Camavel_shared.Contract.t ->
  Yojson.Safe.t ->
  ('a, decode_error list) result
(** Applicatively decodes a JSON payload, accumulating all field errors across
    objects and nested lists rather than halting on the first invalid property.
*)

val verify_custom_fixtures :
  fixtures_dir:string ->
  Camavel_shared.Contract.any list ->
  (int, fixture_error list) result
(** Verifies that every [Custom] contract reachable from the registered list has
    a non-empty JSON array fixture under [fixtures_dir] whose entries all
    round-trip cleanly. *)
