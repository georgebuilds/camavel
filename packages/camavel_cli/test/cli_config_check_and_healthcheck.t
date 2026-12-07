CLI verification for camavel config:check and camavel healthcheck:

  $ unset CLICOLOR_FORCE OCAML_COLOR
  $ export OCAML_COLOR=never
  $ unset DATABASE_URL APP_KEY APP_URL APP_ENV TRUSTED_PROXIES PUBLIC_DIR CAMAVEL_VITE_ORIGIN CAMAVEL_ENABLE_CHAOS_PROBES

1. Prepare a valid Vite manifest and non-empty bundle assets:

  $ mkdir -p pub/build/.vite pub/build/assets
  $ printf '{"resources/js/app.ts":{"file":"assets/app-1234.js","css":["assets/app-1234.css"],"isEntry":true}}\n' > pub/build/.vite/manifest.json
  $ printf 'console.log("ok");\n' > pub/build/assets/app-1234.js
  $ printf 'body{margin:0}\n' > pub/build/assets/app-1234.css
  $ GOOD_KEY=$(python3 -c 'import base64; print("base64:" + base64.b64encode(bytes((i*73+19)%256 for i in range(32))).decode())')

2. Valid production dotenv passes config:check with exit 0 and schemaVersion 1:

  $ cat > prod.env <<EOF
  > APP_ENV=production
  > APP_NAME=CamavelProd
  > APP_URL=https://publish.example.com
  > APP_KEY=$GOOD_KEY
  > DATABASE_URL=postgresql://camavel:TopSecretPgPw@postgres:5432/camavel
  > TRUSTED_PROXIES=172.28.0.0/24
  > SESSION_DRIVER=database
  > MAIL_DRIVER=smtp
  > SECURE_COOKIES=true
  > EOF
  $ camavel config:check --env production --dotenv prod.env --public-dir pub --json > ok_cfg.json
  $ python3 -c '
  > import json
  > raw = open("ok_cfg.json").read()
  > assert "TopSecretPgPw" not in raw
  > d = json.loads(raw)
  > assert d["schemaVersion"] == 1 and d["ok"] is True and d["command"] == "config:check"
  > assert d["data"]["targetEnv"] == "production"
  > assert d["data"]["summary"] == {"passed": 7, "warnings": 0, "failed": 0}
  > assert isinstance(d["data"]["fingerprint"], str) and len(d["data"]["fingerprint"]) == 64
  > print("config_check_ok")
  > '
  config_check_ok

3. Unknown --env returns exit 2 (Usage_error):

  $ camavel config:check --env staging --json > bad_env.json 2>/dev/null
  [2]
  $ python3 -c '
  > import json
  > d = json.load(open("bad_env.json"))
  > assert d["schemaVersion"] == 1 and d["ok"] is False and d["errors"][0]["code"] == "invalid_env"
  > print("bad_env_exit_2")
  > '
  bad_env_exit_2

4. Invalid production config returns exit 3 (Config_error) without leaking secret material:

  $ cat > bad.env <<EOF
  > APP_ENV=production
  > APP_URL=http://localhost:8000
  > APP_KEY=0123456789abcdef0123456789abcdef
  > DATABASE_URL=sqlite3:///tmp/bad.sqlite3
  > TRUSTED_PROXIES=0.0.0.0/0
  > SESSION_DRIVER=memory
  > CAMAVEL_ENABLE_CHAOS_PROBES=true
  > EOF
  $ camavel config:check --env production --dotenv bad.env --public-dir missing_pub --json > bad_cfg.json 2>/dev/null
  [3]
  $ python3 -c '
  > import json
  > raw = open("bad_cfg.json").read()
  > assert "0123456789abcdef0123456789abcdef" not in raw
  > d = json.loads(raw)
  > assert d["schemaVersion"] == 1 and d["ok"] is False and d["data"]["summary"]["failed"] == 6
  > codes = {c["id"]: c["code"] for c in d["data"]["checks"]}
  > assert codes["app_key_entropy"] == "app_key_low_entropy"
  > assert codes["app_url_https"] == "app_url_not_https"
  > assert codes["database_url_postgres"] == "sqlite_forbidden_in_production"
  > assert codes["vite_manifest_present"] == "vite_manifest_missing"
  > assert codes["trusted_proxies_cidr"] == "wildcard_trusted_proxy_forbidden"
  > assert codes["production_drivers_and_probes"] == "ephemeral_session_driver_in_production"
  > print("config_check_fail_matrix_ok")
  > '
  config_check_fail_matrix_ok

5. camavel healthcheck verifies HTTP 200 (exit 0), HTTP 503 draining (exit 1), malformed URL (exit 2), and unreachable socket (exit 4):

  $ camavel healthcheck --url "ftp://bad" --json > hc_bad_url.json 2>/dev/null
  [2]
  $ python3 -c '
  > import json
  > d = json.load(open("hc_bad_url.json"))
  > assert d["schemaVersion"] == 1 and d["ok"] is False and d["errors"][0]["code"] == "invalid_url"
  > print("healthcheck_bad_url_exit_2")
  > '
  healthcheck_bad_url_exit_2

  $ python3 -c '
  > import http.server, json, socket, subprocess, threading
  > class Handler(http.server.BaseHTTPRequestHandler):
  >     def log_message(self, fmt, *args):
  >         pass
  >     def do_GET(self):
  >         if self.path == "/healthz":
  >             body = b"{\"status\":\"ok\"}"
  >             self.send_response(200)
  >         else:
  >             body = b"{\"status\":\"draining\",\"draining\":true}"
  >             self.send_response(503)
  >         self.send_header("Content-Type", "application/json")
  >         self.send_header("Content-Length", str(len(body)))
  >         self.end_headers()
  >         self.wfile.write(body)
  > srv = http.server.HTTPServer(("127.0.0.1", 0), Handler)
  > port = srv.server_address[1]
  > t = threading.Thread(target=srv.serve_forever, daemon=True)
  > t.start()
  > try:
  >     p200 = subprocess.run(["camavel", "healthcheck", "--probe", "liveness", "--url", f"http://127.0.0.1:{port}/healthz", "--json"], capture_output=True, text=True)
  >     assert p200.returncode == 0, (p200.returncode, p200.stdout, p200.stderr)
  >     j200 = json.loads(p200.stdout)
  >     assert j200["schemaVersion"] == 1 and j200["ok"] is True and j200["data"]["statusCode"] == 200 and j200["data"]["healthy"] is True
  >     p503 = subprocess.run(["camavel", "healthcheck", "--probe", "readiness", "--url", f"http://127.0.0.1:{port}/readyz", "--json"], capture_output=True, text=True)
  >     assert p503.returncode == 1, (p503.returncode, p503.stdout, p503.stderr)
  >     j503 = json.loads(p503.stdout)
  >     assert j503["schemaVersion"] == 1 and j503["ok"] is False and j503["data"]["statusCode"] == 503 and j503["data"]["healthy"] is False
  > finally:
  >     srv.shutdown()
  >     srv.server_close()
  > s = socket.socket()
  > s.bind(("127.0.0.1", 0))
  > closed_port = s.getsockname()[1]
  > s.close()
  > pio = subprocess.run(["camavel", "healthcheck", "--probe", "readiness", "--url", f"http://127.0.0.1:{closed_port}/readyz", "--timeout-ms", "400", "--json"], capture_output=True, text=True)
  > assert pio.returncode == 4, (pio.returncode, pio.stdout, pio.stderr)
  > jio = json.loads(pio.stdout)
  > assert jio["schemaVersion"] == 1 and jio["ok"] is False and jio["errors"][0]["code"] == "probe_io_error"
  > print("healthcheck_all_codes_ok")
  > '
  healthcheck_all_codes_ok

5. Verify camavel config:check --env production --tls-min-days 14 rejects incomplete and missing TLS files with exit 3:

  $ env -i PATH="$PATH" \
  >   APP_ENV=production \
  >   APP_URL=https://app.example.com \
  >   APP_KEY="$GOOD_KEY" \
  >   DATABASE_URL="postgresql://app:pw@db.internal:5432/prod" \
  >   TRUSTED_PROXIES="172.28.0.0/24" \
  >   PUBLIC_DIR="$PWD/pub" \
  >   TLS_CERT_PATH="$PWD/missing.crt" \
  >   camavel config:check --env production --tls-min-days 14 --json > cfg_tls_incomplete.json 2>/dev/null
  [3]
  $ env -i PATH="$PATH" \
  >   APP_ENV=production \
  >   APP_URL=https://app.example.com \
  >   APP_KEY="$GOOD_KEY" \
  >   DATABASE_URL="postgresql://app:pw@db.internal:5432/prod" \
  >   TRUSTED_PROXIES="" \
  >   PUBLIC_DIR="$PWD/pub" \
  >   TLS_CERT_PATH="$PWD/missing.crt" \
  >   TLS_KEY_PATH="$PWD/missing.key" \
  >   camavel config:check --env production --tls-min-days 14 --json > cfg_tls_missing.json 2>/dev/null
  [3]
  $ python3 -c '
  > import json
  > inc = json.load(open("cfg_tls_incomplete.json"))
  > mis = json.load(open("cfg_tls_missing.json"))
  > assert inc["ok"] is False and any(e["code"] == "tls_config_incomplete" for e in inc["errors"])
  > assert mis["ok"] is False and any(e["code"] == "tls_cert_missing" for e in mis["errors"])
  > print("config_check_tls_cli_ok")
  > '
  config_check_tls_cli_ok
