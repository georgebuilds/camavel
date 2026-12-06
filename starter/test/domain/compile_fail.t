Negative compile-fail proofs for abstract .mli starter domain smart constructors:

  $ unset CLICOLOR_FORCE OCAML_COLOR
  $ export OCAML_COLOR=never
  $ mv starter_shared_src shared
  $ mv starter_domain_src domain
  $ cat > dune-project <<'EOF'
  > (lang dune 3.25)
  > (using melange 1.0)
  > EOF
  $ cat > domain/dune <<'EOF'
  > (library
  >  (name starter_domain)
  >  (libraries camavel camavel_shared starter_shared ptime unix))
  > EOF

1. Raw strings cannot be substituted for Email.t, Team_slug.t, Post_title.t, Post_subtitle.t, Post_slug.t, or Post_body.t:

  $ cat > dune <<'EOF'
  > (executable
  >  (name bad_email)
  >  (modules bad_email)
  >  (libraries starter_domain))
  > (executable
  >  (name bad_team_slug)
  >  (modules bad_team_slug)
  >  (libraries starter_domain))
  > (executable
  >  (name bad_post_title)
  >  (modules bad_post_title)
  >  (libraries starter_domain))
  > (executable
  >  (name bad_post_subtitle)
  >  (modules bad_post_subtitle)
  >  (libraries starter_domain))
  > (executable
  >  (name bad_post_slug)
  >  (modules bad_post_slug)
  >  (libraries starter_domain))
  > (executable
  >  (name bad_post_body)
  >  (modules bad_post_body)
  >  (libraries starter_domain))
  > EOF

  $ printf '%s\n' 'let (_ : Starter_domain.Email.t) = "ada@example.com"' > bad_email.ml
  $ printf '%s\n' 'let (_ : Starter_domain.Team_slug.t) = "acme"' > bad_team_slug.ml
  $ printf '%s\n' 'let (_ : Starter_domain.Posts.Post_title.t) = "Raw title"' > bad_post_title.ml
  $ printf '%s\n' 'let (_ : Starter_domain.Posts.Post_subtitle.t) = "Raw sub"' > bad_post_subtitle.ml
  $ printf '%s\n' 'let (_ : Starter_domain.Posts.Post_slug.t) = "raw-slug"' > bad_post_slug.ml
  $ printf '%s\n' 'let (_ : Starter_domain.Posts.Post_body.t) = "Raw body"' > bad_post_body.ml

  $ dune build bad_email.exe > bad_email.out 2>&1; echo "email_rc=$?"; tr '\n' ' ' < bad_email.out | sed 's/  */ /g' | grep -Eo "Error: This constant has type string but an expression was expected of type Starter_domain\.Email\.t"
  email_rc=1
  Error: This constant has type string but an expression was expected of type Starter_domain.Email.t

  $ dune build bad_team_slug.exe > bad_team_slug.out 2>&1; echo "team_slug_rc=$?"; tr '\n' ' ' < bad_team_slug.out | sed 's/  */ /g' | grep -Eo "Error: This constant has type string but an expression was expected of type Starter_domain\.Team_slug\.t"
  team_slug_rc=1
  Error: This constant has type string but an expression was expected of type Starter_domain.Team_slug.t

  $ dune build bad_post_title.exe > bad_post_title.out 2>&1; echo "post_title_rc=$?"; tr '\n' ' ' < bad_post_title.out | sed 's/  */ /g' | grep -Eo "Error: This constant has type string but an expression was expected of type Starter_domain\.Posts\.Post_title\.t"
  post_title_rc=1
  Error: This constant has type string but an expression was expected of type Starter_domain.Posts.Post_title.t

  $ dune build bad_post_subtitle.exe > bad_post_subtitle.out 2>&1; echo "post_subtitle_rc=$?"; tr '\n' ' ' < bad_post_subtitle.out | sed 's/  */ /g' | grep -Eo "Error: This constant has type string but an expression was expected of type Starter_domain\.Posts\.Post_subtitle\.t"
  post_subtitle_rc=1
  Error: This constant has type string but an expression was expected of type Starter_domain.Posts.Post_subtitle.t

  $ dune build bad_post_slug.exe > bad_post_slug.out 2>&1; echo "post_slug_rc=$?"; tr '\n' ' ' < bad_post_slug.out | sed 's/  */ /g' | grep -Eo "Error: This constant has type string but an expression was expected of type Starter_domain\.Posts\.Post_slug\.t"
  post_slug_rc=1
  Error: This constant has type string but an expression was expected of type Starter_domain.Posts.Post_slug.t

  $ dune build bad_post_body.exe > bad_post_body.out 2>&1; echo "post_body_rc=$?"; tr '\n' ' ' < bad_post_body.out | sed 's/  */ /g' | grep -Eo "Error: This constant has type string but an expression was expected of type Starter_domain\.Posts\.Post_body\.t"
  post_body_rc=1
  Error: This constant has type string but an expression was expected of type Starter_domain.Posts.Post_body.t

2. Password_plain.t is abstract, omits to_string, and cannot be serialized as a Contract.t:

  $ rm -f bad_email.ml bad_team_slug.ml bad_post_title.ml bad_post_subtitle.ml bad_post_slug.ml bad_post_body.ml
  $ cat > dune <<'EOF'
  > (executable
  >  (name bad_pwd_raw)
  >  (modules bad_pwd_raw)
  >  (libraries starter_domain))
  > (executable
  >  (name bad_pwd_to_string)
  >  (modules bad_pwd_to_string)
  >  (libraries starter_domain))
  > (executable
  >  (name bad_pwd_contract)
  >  (modules bad_pwd_contract)
  >  (libraries starter_domain camavel_shared))
  > EOF

  $ printf '%s\n' 'let (_ : Starter_domain.Password_plain.t) = "correct-horse-battery"' > bad_pwd_raw.ml
  $ printf '%s\n' 'let _use f (p : Starter_domain.Password_plain.t) = f (Starter_domain.Password_plain.to_string p)' > bad_pwd_to_string.ml
  $ printf '%s\n' 'let (_ : Starter_domain.Password_plain.t Camavel_shared.Contract.t) = Camavel_shared.Contract.string' > bad_pwd_contract.ml

  $ dune build bad_pwd_raw.exe > bad_pwd_raw.out 2>&1; echo "pwd_raw_rc=$?"; tr '\n' ' ' < bad_pwd_raw.out | sed 's/  */ /g' | grep -Eo "Error: This constant has type string but an expression was expected of type Starter_domain\.Password_plain\.t"
  pwd_raw_rc=1
  Error: This constant has type string but an expression was expected of type Starter_domain.Password_plain.t

  $ dune build bad_pwd_to_string.exe > bad_pwd_to_string.out 2>&1; echo "pwd_to_string_rc=$?"; grep -Eo "Error: Unbound value Starter_domain\.Password_plain\.to_string" bad_pwd_to_string.out
  pwd_to_string_rc=1
  Error: Unbound value Starter_domain.Password_plain.to_string

  $ dune build bad_pwd_contract.exe > bad_pwd_contract.out 2>&1; echo "pwd_contract_rc=$?"; tr '\n' ' ' < bad_pwd_contract.out | sed 's/  */ /g' | grep -Eo "Type string is not compatible with type Starter_domain\.Password_plain\.t"
  pwd_contract_rc=1
  Type string is not compatible with type Starter_domain.Password_plain.t
