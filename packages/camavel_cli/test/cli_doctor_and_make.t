Tests for camavel doctor --json and camavel make:* security, overwrite, and formatting guards:

1. camavel doctor --json succeeds with schemaVersion 1 and 12 checks:

  $ unset CLICOLOR_FORCE OCAML_COLOR
  $ export OCAML_COLOR=never
  $ camavel doctor --json | python3 -c 'import json, sys; d = json.load(sys.stdin); ids = [c["id"] for c in d["data"]["checks"]]; assert d["schemaVersion"] == 1 and d["ok"] is True and d["command"] == "doctor" and len(d["data"]["checks"]) == 12 and d["data"]["summary"]["failed"] == 0 and "melange_compiler" in ids and "mlx_react_ppx" in ids and "typescript_compiler" in ids; print("doctor_ok", len(d["data"]["checks"]))'
  doctor_ok 12

2. Scaffold a temporary project workspace to test make:* generators and guards:

  $ camavel new ./demo-app --db sqlite --json > /dev/null
  $ cd demo-app

3. Path traversal and reserved identifier rejection (exit 2, deterministic JSON codes):

  $ camavel make:controller ../Evil --json 2>/dev/null; echo "rc=$?"
  {"schemaVersion":1,"ok":false,"command":"make:controller","data":null,"errors":[{"code":"path_traversal_rejected","message":"Generator name '../Evil' must not contain path separators or '..' segments.","details":{"input":"../Evil"}}]}
  rc=2

  $ camavel make:controller Sub/Evil --json 2>/dev/null; echo "rc=$?"
  {"schemaVersion":1,"ok":false,"command":"make:controller","data":null,"errors":[{"code":"path_traversal_rejected","message":"Generator name 'Sub/Evil' must not contain path separators or '..' segments.","details":{"input":"Sub/Evil"}}]}
  rc=2

  $ camavel make:controller 'Sub\Evil' --json 2>/dev/null; echo "rc=$?"
  {"schemaVersion":1,"ok":false,"command":"make:controller","data":null,"errors":[{"code":"path_traversal_rejected","message":"Generator name 'Sub\\Evil' must not contain path separators or '..' segments.","details":{"input":"Sub\\Evil"}}]}
  rc=2

  $ camavel make:model Match --json 2>/dev/null; echo "rc=$?"
  {"schemaVersion":1,"ok":false,"command":"make:model","data":null,"errors":[{"code":"invalid_generator_name","message":"Generator name 'Match' collides with an OCaml reserved keyword.","details":{"input":"Match"}}]}
  rc=2

  $ camavel make:request lowercase --json 2>/dev/null; echo "rc=$?"
  {"schemaVersion":1,"ok":false,"command":"make:request","data":null,"errors":[{"code":"invalid_generator_name","message":"Generator name 'lowercase' must begin with an uppercase ASCII letter (PascalCase OCaml module name).","details":{"input":"lowercase"}}]}
  rc=2

4. Generate all six module types formatted by ocamlformat 0.30.0:

  $ camavel make:controller Comments --resource --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["ok"] and d["data"]["createdFiles"] == ["app/http/controllers/comments.mli", "app/http/controllers/comments.ml"] and d["data"]["formattedWith"] == "ocamlformat 0.30.0"; print("controller_ok")'
  controller_ok

  $ camavel make:controller Notes --html --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["ok"] and d["data"]["createdFiles"] == ["app/http/controllers/notes.mli", "app/http/controllers/notes.ml"]; print("html_controller_ok")'
  html_controller_ok

  $ camavel make:request StoreComment --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["ok"] and d["data"]["createdFiles"] == ["app/http/requests/store_comment.mli", "app/http/requests/store_comment.ml"]; print("request_ok")'
  request_ok

  $ camavel make:model Comment --migration --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["ok"] and len(d["data"]["createdFiles"]) == 4; print("model_with_migration_ok")'
  model_with_migration_ok

  $ camavel make:job SendCommentDigest --queue mail --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["ok"] and d["data"]["createdFiles"] == ["app/jobs/send_comment_digest.mli", "app/jobs/send_comment_digest.ml"]; print("job_ok")'
  job_ok

  $ camavel make:policy Comment --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["ok"] and d["data"]["createdFiles"] == ["app/policies/comment_policy.mli", "app/policies/comment_policy.ml"]; print("policy_ok")'
  policy_ok

  $ camavel make:mail InvoiceReady --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["ok"] and d["data"]["createdFiles"] == ["app/mail/invoice_ready_mail.mli", "app/mail/invoice_ready_mail.ml"]; body = open("app/mail/invoice_ready_mail.ml").read(); assert "Camavel.Mail.Mailable.make" in body and "Camavel_html" in body; print("mail_ok")'
  mail_ok

5. Existing-file overwrite guard (exit 1 without mutating disk) and --force override (exit 0):

  $ echo "(* sentinel *)" > app/http/controllers/comments.ml
  $ camavel make:controller Comments --json 2>/dev/null; echo "rc=$?"
  {"schemaVersion":1,"ok":false,"command":"make:controller","data":null,"errors":[{"code":"target_already_exists","message":"Target file(s) already exist (app/http/controllers/comments.mli, app/http/controllers/comments.ml). Pass --force to overwrite.","details":{"existingFiles":["app/http/controllers/comments.mli","app/http/controllers/comments.ml"]}}]}
  rc=1

  $ cat app/http/controllers/comments.ml
  (* sentinel *)

  $ camavel make:controller Comments --force --json | python3 -c 'import json, sys; d = json.load(sys.stdin); assert d["ok"]; print("force_ok")'
  force_ok
