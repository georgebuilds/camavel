Compile-fail proofs that Camavel.Secret.t cannot enter a Mailable payload Contract.t
and raw strings cannot be substituted for Camavel.Mail.Address.t:

  $ unset CLICOLOR_FORCE OCAML_COLOR
  $ export OCAML_COLOR=never
  $ cat > dune-project <<'EOF'
  > (lang dune 3.25)
  > EOF
  $ cat > dune <<'EOF'
  > (executable
  >  (name bad_secret_mailable)
  >  (modules bad_secret_mailable)
  >  (libraries camavel camavel_shared camavel_html))
  > (executable
  >  (name bad_raw_address)
  >  (modules bad_raw_address)
  >  (libraries camavel))
  > EOF
  $ cat > bad_secret_mailable.ml <<'EOF'
  > type leaky_payload = { recipient : string; secret : Camavel.Secret.t }
  > let leaky_contract : leaky_payload Camavel_shared.Contract.t =
  >   let open Camavel_shared.Contract in
  >   object_ ~name:"LeakyMailPayload"
  >     (Obj.make (fun recipient secret -> { recipient; secret })
  >     |> Obj.field "recipient" string (fun p -> p.recipient)
  >     |> Obj.field "secret" string (fun p -> p.secret))
  > EOF
  $ cat > bad_raw_address.ml <<'EOF'
  > let (_ : (Camavel.Mail.Envelope.t, Camavel.Mail.error) result) =
  >   Camavel.Mail.Envelope.make ~to_:[ "ada@example.com" ] ~subject:"Hi" ()
  > EOF

1. Secret.t cannot be used as a field codec inside a typed Mailable payload contract:

  $ dune build ./bad_secret_mailable.exe > secret.out 2>&1; echo "secret_rc=$?"; grep -E "Error:|Camavel\.Secret\.t" secret.out
  secret_rc=1
  Error: The field access p.secret has type Camavel.Secret.t

2. Raw strings cannot be passed where Camavel.Mail.Address.t is required:

  $ dune build ./bad_raw_address.exe > addr.out 2>&1; echo "addr_rc=$?"; tr '\n' ' ' < addr.out | sed 's/  */ /g' | grep -Eo "Error: This constant has type string but an expression was expected of type Camavel\.Mail\.Address\.t"
  addr_rc=1
  Error: This constant has type string but an expression was expected of type Camavel.Mail.Address.t
