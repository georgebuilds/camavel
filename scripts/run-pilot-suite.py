#!/usr/bin/env python3
"""MIT License. Unified external pilot verification, zero-Docker onboarding
benchmark, and production failure diagnosis drill for Camavel.
"""

from __future__ import annotations

import argparse
import base64
import http.client
import http.cookiejar
import json
import os
import platform
import re
import resource
import secrets
import shutil
import signal
import socket
import subprocess
import sys
import tempfile
import time
import urllib.error
import urllib.parse
import urllib.request
from pathlib import Path
from typing import Any

SCRIPTS_DIR = Path(__file__).resolve().parent
REPO_ROOT = SCRIPTS_DIR.parent
ERROR_REF_RE = re.compile(r"^err_[0-9a-f]{32}$")
VALID_MODES = ("selftest", "pilots", "onboarding", "prod-drill", "all")


def clean_env(extra: dict[str, str] | None = None, unset: list[str] | None = None) -> dict[str, str]:
    env = dict(os.environ)
    env["OCAML_COLOR"] = "never"
    env.pop("CLICOLOR_FORCE", None)
    install_bin = str(REPO_ROOT / "_build" / "install" / "default" / "bin")
    cur_path = env.get("PATH", "")
    if install_bin not in cur_path.split(os.pathsep):
        env["PATH"] = f"{install_bin}{os.pathsep}{cur_path}" if cur_path else install_bin
    if unset:
        for k in unset:
            env.pop(k, None)
    if extra:
        env.update(extra)
    return env


def run_cmd(
    argv: list[str],
    *,
    cwd: Path,
    env: dict[str, str] | None = None,
    check: bool = True,
    timeout: float | None = None,
) -> subprocess.CompletedProcess[str]:
    proc = subprocess.run(
        argv,
        cwd=str(cwd),
        env=env if env is not None else clean_env(),
        capture_output=True,
        text=True,
        errors="replace",
        timeout=timeout,
    )
    if check and proc.returncode != 0:
        raise RuntimeError(
            f"Command failed (exit {proc.returncode}): {' '.join(argv)}\n"
            f"cwd: {cwd}\n"
            f"stdout:\n{proc.stdout}\n"
            f"stderr:\n{proc.stderr}"
        )
    return proc


def parse_last_json_object(raw: str) -> dict[str, Any]:
    text = raw.strip()
    if not text:
        raise ValueError("Empty stdout; expected JSON object.")
    try:
        parsed = json.loads(text)
        if isinstance(parsed, dict):
            return parsed
    except json.JSONDecodeError:
        pass
    for line in reversed(text.splitlines()):
        line = line.strip()
        if line.startswith("{") and line.endswith("}"):
            try:
                parsed = json.loads(line)
                if isinstance(parsed, dict):
                    return parsed
            except json.JSONDecodeError:
                continue
    raise ValueError(f"Could not parse JSON object from output:\n{raw}")


def find_camavel_exe() -> Path:
    exe = REPO_ROOT / "_build" / "install" / "default" / "bin" / "camavel"
    if not exe.exists():
        run_cmd(["dune", "build", "packages/camavel_cli/bin/main.exe", "@install"], cwd=REPO_ROOT)
    if not exe.exists():
        fallback = REPO_ROOT / "_build" / "default" / "packages" / "camavel_cli" / "bin" / "main.exe"
        if fallback.exists():
            return fallback
        raise RuntimeError(f"Missing camavel CLI binary at {exe}")
    return exe


def cmd_version(argv: list[str], fallback: str = "unknown") -> str:
    try:
        proc = run_cmd(argv, cwd=REPO_ROOT, check=False, timeout=15)
        if proc.returncode == 0 and proc.stdout.strip():
            return proc.stdout.strip().splitlines()[0].strip()
    except Exception:
        pass
    return fallback


def collect_environment(*, postgres_tested: bool, browser_engine: str) -> dict[str, Any]:
    sys_name = platform.system().lower()
    mach = platform.machine().lower()
    plat = f"{sys_name}-{mach}"
    ocaml_ver = cmd_version(["ocaml", "-vnum"])
    dune_ver = cmd_version(["dune", "--version"])
    melange_ver = cmd_version(["opam", "list", "--installed", "--short", "--columns=version", "melange"])
    node_raw = cmd_version(["node", "--version"])
    node_ver = node_raw[1:] if node_raw.startswith("v") else node_raw
    return {
        "platform": plat,
        "ocamlVersion": ocaml_ver,
        "duneVersion": dune_ver,
        "melangeVersion": melange_ver,
        "nodeVersion": node_ver,
        "postgresTested": postgres_tested,
        "browserEngine": browser_engine,
    }


def baseline_commit() -> str:
    return cmd_version(["git", "rev-parse", "--short=12", "HEAD"], fallback="unknown")


def find_free_port() -> int:
    with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as s:
        s.bind(("127.0.0.1", 0))
        return int(s.getsockname()[1])


def count_server_ppx(app_dir: Path) -> int:
    count = 0
    for sub in ("app", "bin"):
        root = app_dir / sub
        if not root.exists():
            continue
        for dune_file in root.rglob("dune"):
            content = dune_file.read_text(encoding="utf-8")
            count += len(re.findall(r"\(\s*preprocess\b", content))
    return count


def replace_pg_dbname(pg_url: str, new_db: str) -> str:
    parsed = urllib.parse.urlsplit(pg_url)
    return urllib.parse.urlunsplit(
        (parsed.scheme, parsed.netloc, f"/{new_db}", parsed.query, parsed.fragment)
    )


def create_scratch_pg_db(base_pg_url: str, prefix: str) -> tuple[str, str]:
    db_name = f"camavel_{prefix}_{secrets.token_hex(4)}"
    admin_url = replace_pg_dbname(base_pg_url, "postgres")
    run_cmd(
        ["psql", admin_url, "-v", "ON_ERROR_STOP=1", "-c", f'CREATE DATABASE "{db_name}";'],
        cwd=REPO_ROOT,
        timeout=30,
    )
    return db_name, replace_pg_dbname(base_pg_url, db_name)


def drop_scratch_pg_db(base_pg_url: str, db_name: str) -> None:
    admin_url = replace_pg_dbname(base_pg_url, "postgres")
    sql = (
        f"SELECT pg_terminate_backend(pid) FROM pg_stat_activity "
        f"WHERE datname = '{db_name}' AND pid <> pg_backend_pid(); "
        f'DROP DATABASE IF EXISTS "{db_name}";'
    )
    run_cmd(["psql", admin_url, "-c", sql], cwd=REPO_ROOT, check=False, timeout=30)


def validate_report_schema(doc: dict[str, Any]) -> list[str]:
    errors: list[str] = []
    if doc.get("schemaVersion") != 1:
        errors.append("schemaVersion must equal 1")
    if doc.get("command") != "run-pilot-suite":
        errors.append("command must equal 'run-pilot-suite'")
    mode = doc.get("mode")
    if mode not in VALID_MODES:
        errors.append(f"invalid mode: {mode!r}")
    if not isinstance(doc.get("ok"), bool):
        errors.append("ok must be a boolean")
    if not isinstance(doc.get("baselineCommit"), str) or not doc.get("baselineCommit"):
        errors.append("baselineCommit must be a non-empty string")
    env = doc.get("environment")
    if not isinstance(env, dict):
        errors.append("environment must be an object")
    else:
        for req_k in (
            "platform",
            "ocamlVersion",
            "duneVersion",
            "melangeVersion",
            "nodeVersion",
            "postgresTested",
            "browserEngine",
        ):
            if req_k not in env:
                errors.append(f"environment missing key {req_k}")

    if mode in ("pilots", "all"):
        pilots = doc.get("pilots")
        if not isinstance(pilots, dict) or not pilots:
            errors.append("pilots must be a non-empty object")
    if mode in ("onboarding", "all"):
        ob = doc.get("onboarding")
        if not isinstance(ob, dict):
            errors.append("onboarding must be an object")
        else:
            for req_k in (
                "ok",
                "dockerUsed",
                "hardLimitSeconds",
                "targetSeconds",
                "totalDurationSeconds",
                "peakRssMiB",
                "phases",
                "frictionEvents",
            ):
                if req_k not in ob:
                    errors.append(f"onboarding missing key {req_k}")
    if mode in ("prod-drill", "all"):
        pd = doc.get("prodDrill")
        if not isinstance(pd, dict):
            errors.append("prodDrill must be an object")
        else:
            for req_k in (
                "ok",
                "composeNetworkTopologyOk",
                "configCheckPreflightOk",
                "unflaggedChaosProbeRejected",
                "errorRef",
                "correlationId",
                "surfacesChecked",
                "clientLeakCount",
                "logSecretsRedacted",
                "healthzDuringOutageStatus",
                "readyzOutageStatus",
                "readyzRecoveryStatus",
                "resolvedRootCause",
                "hardLimitSeconds",
                "targetSeconds",
                "diagnosisDurationSeconds",
            ):
                if req_k not in pd:
                    errors.append(f"prodDrill missing key {req_k}")
    return errors


def build_canary_tokens(
    *,
    app_key_raw_bytes: bytes,
    app_key_env: str,
    metrics_token: str,
    db_password: str | None = None,
) -> dict[str, list[str]]:
    b64 = base64.b64encode(app_key_raw_bytes).decode("ascii")
    hex_str = app_key_raw_bytes.hex()
    secret_tokens = [app_key_env, b64, hex_str, metrics_token]
    if db_password and len(db_password) >= 8:
        secret_tokens.append(db_password)
    return {
        "secret": [t for t in secret_tokens if t],
        "sql": ["SELECT ", "secret_token", "support_teams"],
        "exception": ["Failure(", "Failure "],
        "backtrace": ["Raised at", "Called from", "drill_probes.ml", "Drill_probes"],
    }


def scan_for_leaks(text: str, canaries: dict[str, list[str]]) -> list[dict[str, str]]:
    findings: list[dict[str, str]] = []
    for category, tokens in canaries.items():
        for tok in tokens:
            if tok and tok in text:
                findings.append({"category": category, "token": tok})
    return findings


def evaluate_onboarding_budget(
    phases: list[dict[str, Any]],
    total_duration_seconds: float,
    max_seconds: float,
    friction_events: list[dict[str, Any]],
) -> tuple[bool, list[str]]:
    issues: list[str] = []
    if not phases:
        issues.append("phases list is empty")
    for ph in phases:
        dur = ph.get("durationSeconds")
        if not isinstance(dur, (int, float)) or dur < 0:
            issues.append(f"phase {ph.get('id')} has invalid durationSeconds")
        if ph.get("ok") is not True:
            issues.append(f"phase {ph.get('id')} did not succeed")
    if total_duration_seconds >= 1800.0:
        issues.append(f"totalDurationSeconds {total_duration_seconds:.2f}s exceeds 1800.0s hard limit")
    if total_duration_seconds > max_seconds:
        issues.append(
            f"totalDurationSeconds {total_duration_seconds:.2f}s exceeds configured limit {max_seconds:.2f}s"
        )
    if friction_events:
        issues.append(f"onboarding recorded {len(friction_events)} friction event(s)")
    return (len(issues) == 0, issues)


def correlate_ndjson_logs(
    ndjson_text: str,
    *,
    error_ref: str,
    canaries: dict[str, list[str]],
) -> dict[str, Any]:
    records: list[dict[str, Any]] = []
    for line in ndjson_text.splitlines():
        s = line.strip()
        if not s.startswith("{"):
            continue
        try:
            obj = json.loads(s)
            if isinstance(obj, dict):
                records.append(obj)
        except json.JSONDecodeError:
            continue

    match_rec: dict[str, Any] | None = None
    for rec in records:
        fields = rec.get("fields") if isinstance(rec.get("fields"), dict) else {}
        if fields.get("errorRef") == error_ref or rec.get("errorRef") == error_ref:
            match_rec = rec
            break

    if match_rec is None:
        return {
            "ok": False,
            "reason": f"No NDJSON log entry found for errorRef {error_ref}",
        }

    fields = match_rec.get("fields") if isinstance(match_rec.get("fields"), dict) else {}
    correlation_id = match_rec.get("correlationId") or fields.get("correlationId") or ""
    request_path = fields.get("path") or ""
    detail = str(fields.get("detail") or "")
    backtrace = str(fields.get("backtrace") or "")
    combined = json.dumps(match_rec)

    raw_secret_leaks = [tok for tok in canaries.get("secret", []) if tok and tok in combined]
    has_redacted_marker = "<REDACTED>" in detail or "<REDACTED>" in backtrace
    log_secrets_redacted = (len(raw_secret_leaks) == 0) and has_redacted_marker

    module_name = ""
    if "Drill_probes" in backtrace or "drill_probes" in backtrace:
        module_name = "Helpdesk_app.Drill_probes"
    source_file = ""
    if "drill_probes.ml" in backtrace:
        source_file = "app/drill_probes.ml"

    db_query_count = 0
    for rec in records:
        if rec is match_rec:
            break
        rec_corr = rec.get("correlationId") or (
            rec.get("fields", {}).get("correlationId") if isinstance(rec.get("fields"), dict) else None
        )
        msg = str(rec.get("message") or rec.get("event") or "")
        if rec_corr == correlation_id and ("db.query" in msg or "support_teams" in json.dumps(rec)):
            db_query_count += 1

    ok = (
        bool(correlation_id)
        and log_secrets_redacted
        and module_name == "Helpdesk_app.Drill_probes"
        and source_file == "app/drill_probes.ml"
        and request_path == "/_drill/unhandled-exn"
        and db_query_count >= 1
    )
    return {
        "ok": ok,
        "correlationId": correlation_id,
        "logSecretsRedacted": log_secrets_redacted,
        "rawSecretLeaks": raw_secret_leaks,
        "resolvedRootCause": {
            "module": module_name,
            "sourceFile": source_file,
            "requestPath": request_path,
            "correlatedDbQueries": db_query_count,
        },
    }


def _strip_yaml_comment(line: str) -> str:
    in_single = False
    in_double = False
    for idx, ch in enumerate(line):
        if ch == "'" and not in_double:
            in_single = not in_single
        elif ch == '"' and not in_single:
            in_double = not in_double
        elif ch == "#" and not in_single and not in_double:
            if idx == 0 or line[idx - 1].isspace():
                return line[:idx]
    return line


def parse_compose_networks(compose_text: str) -> tuple[dict[str, dict[str, Any]], dict[str, dict[str, Any]]]:
    """Parse services' networks/ports and top-level networks from a Docker Compose file using stdlib only."""
    services: dict[str, dict[str, Any]] = {}
    networks: dict[str, dict[str, Any]] = {}

    section: str | None = None
    cur_service: str | None = None
    cur_service_sub: str | None = None
    cur_network: str | None = None
    cur_network_sub: str | None = None

    for raw_line in compose_text.splitlines():
        cleaned = _strip_yaml_comment(raw_line).rstrip()
        if not cleaned.strip():
            continue
        indent = len(cleaned) - len(cleaned.lstrip(" "))
        stripped = cleaned.strip()

        if indent == 0:
            cur_service = None
            cur_service_sub = None
            cur_network = None
            cur_network_sub = None
            if stripped.startswith("services:"):
                section = "services"
            elif stripped.startswith("networks:"):
                section = "networks"
            else:
                section = None
            continue

        if section == "services":
            if indent == 2 and stripped.endswith(":"):
                cur_service = stripped[:-1].strip()
                cur_service_sub = None
                services.setdefault(cur_service, {"networks": [], "ports": []})
            elif indent == 4 and cur_service is not None:
                key = stripped.split(":", 1)[0].strip()
                if key in ("networks", "ports"):
                    cur_service_sub = key
                else:
                    cur_service_sub = None
            elif indent >= 6 and cur_service is not None and cur_service_sub is not None:
                if cur_service_sub == "networks":
                    if indent == 6 and stripped.startswith("- "):
                        net_name = stripped[2:].strip().strip("'\"")
                        if net_name:
                            services[cur_service]["networks"].append(net_name)
                    elif indent == 6 and stripped.endswith(":"):
                        net_name = stripped[:-1].strip().strip("'\"")
                        if net_name:
                            services[cur_service]["networks"].append(net_name)
                elif cur_service_sub == "ports":
                    if indent == 6 and stripped.startswith("- "):
                        services[cur_service]["ports"].append(stripped[2:].strip().strip("'\""))
        elif section == "networks":
            if indent == 2 and stripped.endswith(":"):
                cur_network = stripped[:-1].strip()
                cur_network_sub = None
                networks.setdefault(cur_network, {"driver": None, "internal": False})
            elif indent == 4 and cur_network is not None:
                if ":" in stripped:
                    key, val = stripped.split(":", 1)
                    key = key.strip()
                    val = val.strip().strip("'\"")
                    cur_network_sub = key
                    if key == "driver":
                        networks[cur_network]["driver"] = val
                    elif key == "internal":
                        networks[cur_network]["internal"] = val.lower() == "true"
                else:
                    cur_network_sub = None
            elif indent > 4 and cur_network is not None and cur_network_sub is not None:
                pass

    return services, networks


def verify_prod_compose_network_topology(compose_text: str) -> dict[str, Any]:
    """Verify compose.prod.yaml separates internal DB networking from worker/web outbound egress."""
    services, networks = parse_compose_networks(compose_text)
    issues: list[str] = []

    if "camavel_internal" in networks:
        issues.append("legacy network 'camavel_internal' must be split into 'camavel_db_net' and 'camavel_egress'")

    required_networks = {
        "camavel_edge": {"driver": "bridge", "internal": False},
        "camavel_db_net": {"driver": "bridge", "internal": True},
        "camavel_egress": {"driver": "bridge", "internal": False},
    }
    for net_name, expected in required_networks.items():
        if net_name not in networks:
            issues.append(f"missing network definition '{net_name}'")
            continue
        net_cfg = networks[net_name]
        if net_cfg.get("driver") != expected["driver"]:
            issues.append(
                f"network '{net_name}' must use driver {expected['driver']!r}, got {net_cfg.get('driver')!r}"
            )
        if bool(net_cfg.get("internal")) is not expected["internal"]:
            issues.append(
                f"network '{net_name}' must have internal={expected['internal']}, got {net_cfg.get('internal')!r}"
            )

    expected_service_nets: dict[str, set[str]] = {
        "postgres": {"camavel_db_net"},
        "migrate": {"camavel_db_net"},
        "web": {"camavel_edge", "camavel_db_net", "camavel_egress"},
        "worker": {"camavel_db_net", "camavel_egress"},
        "scheduler": {"camavel_db_net"},
        "caddy": {"camavel_edge"},
    }

    for svc_name, expected_nets in expected_service_nets.items():
        if svc_name not in services:
            issues.append(f"missing service definition '{svc_name}'")
            continue
        actual_nets = set(services[svc_name].get("networks", []))
        if actual_nets != expected_nets:
            issues.append(
                f"service '{svc_name}' networks must be {sorted(expected_nets)}, got {sorted(actual_nets)}"
            )
        if svc_name != "caddy" and services[svc_name].get("ports"):
            issues.append(
                f"service '{svc_name}' must not publish host ports, got {services[svc_name]['ports']!r}"
            )

    # Explicit semantic checks for egress vs isolation.
    pg_nets = set(services.get("postgres", {}).get("networks", []))
    pg_egress_nets = [n for n in pg_nets if n in networks and not bool(networks[n].get("internal"))]
    if pg_egress_nets:
        issues.append(f"postgres must remain strictly on internal networks, found non-internal {pg_egress_nets}")

    for egress_svc in ("web", "worker"):
        svc_nets = set(services.get(egress_svc, {}).get("networks", []))
        has_egress = any(n in networks and not bool(networks[n].get("internal")) for n in svc_nets)
        if not has_egress:
            issues.append(f"service '{egress_svc}' has no non-internal egress network for outbound SMTP/HTTPS/S3")

    edge_peers = sorted(
        svc_name for svc_name, cfg in services.items() if "camavel_edge" in cfg.get("networks", [])
    )
    if edge_peers != ["caddy", "web"]:
        issues.append(
            f"network 'camavel_edge' must connect only ['caddy', 'web'] to preserve TRUSTED_PROXIES, got {edge_peers}"
        )

    return {
        "ok": len(issues) == 0,
        "issues": issues,
        "services": {k: sorted(v.get("networks", [])) for k, v in services.items()},
        "networks": networks,
    }


def run_selftest() -> dict[str, Any]:
    checks: list[dict[str, Any]] = []

    # 1. Schema validator test.
    valid_doc = {
        "schemaVersion": 1,
        "command": "run-pilot-suite",
        "mode": "selftest",
        "ok": True,
        "baselineCommit": "abc123456789",
        "environment": {
            "platform": "linux-x86_64",
            "ocamlVersion": "5.5.2",
            "duneVersion": "3.25.0",
            "melangeVersion": "7.0.1-55",
            "nodeVersion": "22.23.5",
            "postgresTested": False,
            "browserEngine": "none",
        },
    }
    bad_doc = dict(valid_doc)
    bad_doc["schemaVersion"] = 2
    valid_errs = validate_report_schema(valid_doc)
    bad_errs = validate_report_schema(bad_doc)
    checks.append(
        {
            "name": "schema_validator",
            "ok": (len(valid_errs) == 0) and (len(bad_errs) > 0),
        }
    )

    # 2. Canary leak detector test.
    raw_key = b"\x11\x22\x33\x44" * 8
    b64_key = base64.b64encode(raw_key).decode("ascii")
    canaries = build_canary_tokens(
        app_key_raw_bytes=raw_key,
        app_key_env=f"base64:{b64_key}",
        metrics_token="metrics-canary-9988776655443322",
        db_password="db-secret-password-9988",
    )
    clean_body = json.dumps(
        {
            "error": "internal_server_error",
            "errorRef": "err_" + "a" * 32,
            "correlationId": "drill-req-001",
        }
    )
    clean_leaks = scan_for_leaks(clean_body, canaries)
    dirty_samples = [
        f"leaked {b64_key}",
        f"leaked {raw_key.hex()}",
        "leaked metrics-canary-9988776655443322",
        "leaked db-secret-password-9988",
        "SELECT secret_token FROM support_teams",
        "Failure(\"boom\")",
        "Raised at Helpdesk_app__Drill_probes in file \"app/drill_probes.ml\", line 29",
    ]
    dirty_detected = all(len(scan_for_leaks(s, canaries)) > 0 for s in dirty_samples)
    checks.append(
        {
            "name": "canary_leak_detector",
            "ok": (len(clean_leaks) == 0) and dirty_detected,
        }
    )

    # 3. Onboarding phase timer budget enforcement.
    good_phases = [{"id": f"0{i}_step", "ok": True, "durationSeconds": 10.0} for i in range(1, 10)]
    ok_good, _ = evaluate_onboarding_budget(good_phases, 90.0, 600.0, [])
    ok_over_budget, _ = evaluate_onboarding_budget(good_phases, 601.0, 600.0, [])
    ok_over_hard, _ = evaluate_onboarding_budget(good_phases, 1805.0, 2000.0, [])
    ok_friction, _ = evaluate_onboarding_budget(
        good_phases, 90.0, 600.0, [{"phase": "05_cli_make", "message": "failed"}]
    )
    checks.append(
        {
            "name": "onboarding_budget_guard",
            "ok": ok_good and (not ok_over_budget) and (not ok_over_hard) and (not ok_friction),
        }
    )

    # 4. NDJSON errorRef + correlationId log correlator.
    err_ref = "err_" + "7" * 32
    sample_ndjson = "\n".join(
        [
            json.dumps(
                {
                    "timestamp": "2026-12-07T00:00:00Z",
                    "level": "debug",
                    "message": "db.query.completed",
                    "correlationId": "drill-req-001",
                    "fields": {"query": "helpdesk.drill_probe_teams", "durationMs": 0.4},
                }
            ),
            json.dumps(
                {
                    "timestamp": "2026-12-07T00:00:00Z",
                    "level": "error",
                    "message": "http.unhandled_exception",
                    "correlationId": "drill-req-001",
                    "fields": {
                        "errorRef": err_ref,
                        "path": "/_drill/unhandled-exn",
                        "detail": "Failure(\"drill unhandled exception: app_key=<REDACTED> metrics=<REDACTED>\")",
                        "backtrace": "Raised at Helpdesk_app__Drill_probes.raise_drill_failure in file \"app/drill_probes.ml\", line 29, characters 4-25",
                    },
                }
            ),
        ]
    )
    corr_ok = correlate_ndjson_logs(sample_ndjson, error_ref=err_ref, canaries=canaries)
    unredacted_ndjson = sample_ndjson.replace("<REDACTED>", b64_key)
    corr_bad = correlate_ndjson_logs(unredacted_ndjson, error_ref=err_ref, canaries=canaries)
    checks.append(
        {
            "name": "ndjson_log_correlator",
            "ok": bool(corr_ok.get("ok")) and (not bool(corr_bad.get("ok"))),
        }
    )

    # 5. Production compose.prod.yaml worker/web egress vs Postgres isolation check.
    prod_compose_path = REPO_ROOT / "compose.prod.yaml"
    prod_compose_text = prod_compose_path.read_text(encoding="utf-8")
    topo_ok = verify_prod_compose_network_topology(prod_compose_text)

    # Negative regression cases:
    # (a) Worker attached only to internal DB network (blocks SMTP/Resend/Postmark/Stripe/S3 egress).
    mut_worker_no_egress = prod_compose_text.replace(
        "    networks:\n      - camavel_db_net\n      - camavel_egress\n\n  scheduler:",
        "    networks:\n      - camavel_db_net\n\n  scheduler:",
        1,
    )
    # (b) camavel_egress accidentally marked internal: true.
    mut_egress_internal = prod_compose_text.replace(
        "  camavel_egress:\n    driver: bridge",
        "  camavel_egress:\n    driver: bridge\n    internal: true",
        1,
    )
    # (c) postgres attached to camavel_egress (violating strict DB isolation).
    mut_pg_egress = prod_compose_text.replace(
        "    networks:\n      - camavel_db_net\n    healthcheck:",
        "    networks:\n      - camavel_db_net\n      - camavel_egress\n    healthcheck:",
        1,
    )
    # (d) camavel_db_net missing internal: true.
    mut_db_not_internal = prod_compose_text.replace(
        "  camavel_db_net:\n    driver: bridge\n    internal: true",
        "  camavel_db_net:\n    driver: bridge",
        1,
    )
    # (e) worker attached to camavel_edge (widening TRUSTED_PROXIES peer set).
    mut_worker_on_edge = prod_compose_text.replace(
        "    networks:\n      - camavel_db_net\n      - camavel_egress\n\n  scheduler:",
        "    networks:\n      - camavel_edge\n      - camavel_db_net\n      - camavel_egress\n\n  scheduler:",
        1,
    )
    # (f) web missing camavel_egress.
    mut_web_no_egress = prod_compose_text.replace(
        "    networks:\n      - camavel_edge\n      - camavel_db_net\n      - camavel_egress\n    healthcheck:",
        "    networks:\n      - camavel_edge\n      - camavel_db_net\n    healthcheck:",
        1,
    )
    # (g) postgres exposing host port.
    mut_pg_ports = prod_compose_text.replace(
        "    volumes:\n      - pg_data:/var/lib/postgresql/data",
        "    ports:\n      - \"5432:5432\"\n    volumes:\n      - pg_data:/var/lib/postgresql/data",
        1,
    )
    negative_mutations = [
        mut_worker_no_egress,
        mut_egress_internal,
        mut_pg_egress,
        mut_db_not_internal,
        mut_worker_on_edge,
        mut_web_no_egress,
        mut_pg_ports,
    ]
    all_mutations_changed = all(m != prod_compose_text for m in negative_mutations)
    all_mutations_rejected = all(
        not bool(verify_prod_compose_network_topology(m).get("ok")) for m in negative_mutations
    )
    checks.append(
        {
            "name": "prod_compose_network_topology",
            "ok": bool(topo_ok.get("ok")) and all_mutations_changed and all_mutations_rejected,
        }
    )

    return {
        "ok": all(c["ok"] for c in checks),
        "checksPassed": sum(1 for c in checks if c["ok"]),
        "checksTotal": len(checks),
        "checks": checks,
    }


def count_alcotest_passes(output: str) -> int:
    total = 0
    for m in re.finditer(r"Test Successful in [0-9.]+s\.\s+(\d+)\s+tests?\s+run\.", output):
        total += int(m.group(1))
    if total == 0:
        total = len(re.findall(r"\[OK\]", output))
    return total


def run_single_pilot(
    pilot_name: str,
    *,
    postgres_url: str | None,
    skip_browser: bool,
    workdir: Path | None,
    keep_workdir: bool,
) -> dict[str, Any]:
    camavel_exe = find_camavel_exe()
    created_temp = workdir is None
    root_dir = workdir if workdir is not None else Path(tempfile.mkdtemp(prefix=f"camavel-pilot-{pilot_name}-"))
    root_dir.mkdir(parents=True, exist_ok=True)
    app_dir = root_dir / pilot_name
    if app_dir.exists():
        shutil.rmtree(app_dir)

    scratch_pg_db: str | None = None
    try:
        new_args = [str(camavel_exe), "new", str(app_dir), "--db", "sqlite", "--framework-path", str(REPO_ROOT), "--json"]
        if pilot_name == "changelog":
            new_args.insert(3, "--melange")
        run_cmd(new_args, cwd=REPO_ROOT)

        overlay_dir = REPO_ROOT / "pilots" / ("helpdesk-vue" if pilot_name == "helpdesk" else "changelog-melange") / "overlay"
        shutil.copytree(overlay_dir, app_dir, dirs_exist_ok=True)

        ppx_count = count_server_ppx(app_dir)

        run_cmd(["dune", "build", "--profile", "ci", "@all", "@melange", "@check", "@fmt"], cwd=app_dir)

        contract_check_ok = False
        contract_mode = "ts_codegen"
        if pilot_name == "helpdesk":
            run_cmd([str(camavel_exe), "contract:generate", "--json"], cwd=app_dir)
            chk = parse_last_json_object(
                run_cmd([str(camavel_exe), "contract:generate", "--check", "--json"], cwd=app_dir).stdout
            )
            contract_check_ok = bool(chk.get("ok")) and chk.get("data", {}).get("status") == "up_to_date"
        else:
            chk = parse_last_json_object(
                run_cmd([str(camavel_exe), "contract:generate", "--check", "--json"], cwd=app_dir).stdout
            )
            contract_mode = str(chk.get("data", {}).get("status", ""))
            contract_check_ok = bool(chk.get("ok")) and contract_mode == "melange_direct"

        skills_res = parse_last_json_object(
            run_cmd([str(camavel_exe), "skills:check", "--json"], cwd=app_dir).stdout
        )
        skills_ok = bool(skills_res.get("ok")) and int(skills_res.get("data", {}).get("findingCount", 1)) == 0

        # SQLite migrate + drift check
        mig_sq = parse_last_json_object(run_cmd([str(camavel_exe), "migrate", "--json"], cwd=app_dir).stdout)
        drift_sq = parse_last_json_object(
            run_cmd([str(camavel_exe), "migrate:check-drift", "--json"], cwd=app_dir).stdout
        )
        migrations_verified = ["sqlite"] if bool(mig_sq.get("ok")) else []
        migrate_drift_ok = bool(drift_sq.get("ok"))
        db_check_ok = True

        # Optional PostgreSQL 16 verification
        test_env = clean_env()
        if postgres_url:
            scratch_pg_db, scratch_pg_url = create_scratch_pg_db(postgres_url, pilot_name)
            mig_pg = parse_last_json_object(
                run_cmd(
                    [str(camavel_exe), "migrate", "--database-url", scratch_pg_url, "--json"],
                    cwd=app_dir,
                ).stdout
            )
            drift_pg = parse_last_json_object(
                run_cmd(
                    [str(camavel_exe), "migrate:check-drift", "--database-url", scratch_pg_url, "--json"],
                    cwd=app_dir,
                ).stdout
            )
            sqlite_abs = f"sqlite3://{app_dir / 'storage' / 'app.sqlite'}"
            db_chk = parse_last_json_object(
                run_cmd(
                    [
                        str(camavel_exe),
                        "db:check",
                        "--database-url",
                        scratch_pg_url,
                        "--sqlite-url",
                        sqlite_abs,
                        "--json",
                    ],
                    cwd=app_dir,
                ).stdout
            )
            if bool(mig_pg.get("ok")):
                migrations_verified.append("postgres")
            migrate_drift_ok = migrate_drift_ok and bool(drift_pg.get("ok"))
            db_check_ok = bool(db_chk.get("ok"))
            test_env["TEST_DATABASE_URL"] = postgres_url
            test_env["DATABASE_URL"] = postgres_url

        # Full dune runtest + capture pilot test metrics
        rt_proc = run_cmd(["dune", "runtest", "--no-buffer"], cwd=app_dir, env=test_env)
        pilot_exe = app_dir / "_build" / "default" / "test" / "pilot" / (
            "test_helpdesk_pilot.exe" if pilot_name == "helpdesk" else "test_changelog_pilot.exe"
        )
        pilot_proc = run_cmd([str(pilot_exe), "-v"], cwd=app_dir, env=test_env)
        combined_test_out = rt_proc.stdout + "\n" + rt_proc.stderr + "\n" + pilot_proc.stdout + "\n" + pilot_proc.stderr
        tests_passed = count_alcotest_passes(combined_test_out)

        max_index_queries = 0
        if pilot_name == "helpdesk":
            matches = [int(m.group(1)) for m in re.finditer(r"HELPDESK_MAX_INDEX_QUERIES=(\d+)", combined_test_out)]
            max_index_queries = max(matches) if matches else 99

        # Frontend typecheck & Vite build
        run_cmd(["npm", "ci", "--no-audit", "--no-fund"], cwd=app_dir)
        if pilot_name == "helpdesk":
            run_cmd(["npm", "run", "typecheck"], cwd=app_dir)
        run_cmd(["npm", "run", "build"], cwd=app_dir)
        vite_manifest = app_dir / "public" / "build" / ".vite" / "manifest.json"
        vite_build_ok = vite_manifest.exists()

        browser_passed = 0
        if not skip_browser:
            br_proc = run_cmd(
                [
                    "node",
                    str(SCRIPTS_DIR / "pilot-browser-check.mjs"),
                    "--pilot",
                    pilot_name,
                    "--app-dir",
                    str(app_dir),
                    "--json",
                ],
                cwd=REPO_ROOT,
            )
            br_doc = parse_last_json_object(br_proc.stdout)
            if not br_doc.get("ok"):
                raise RuntimeError(f"Browser check failed for {pilot_name}: {br_doc}")
            browser_passed = int(br_doc.get("scenariosPassed", 0))

        if pilot_name == "helpdesk":
            ok = (
                ppx_count == 0
                and contract_check_ok
                and skills_ok
                and migrate_drift_ok
                and db_check_ok
                and tests_passed > 0
                and max_index_queries <= 4
                and vite_build_ok
                and (skip_browser or browser_passed == 6)
            )
            return {
                "ok": ok,
                "frontend": "vue-ts",
                "packageName": "helpdesk",
                "serverPpxCount": ppx_count,
                "migrationsVerified": migrations_verified,
                "dbCheckOk": db_check_ok,
                "migrateDriftOk": migrate_drift_ok,
                "contractCheckOk": contract_check_ok,
                "skillsCheckOk": skills_ok,
                "featureTestsPassed": tests_passed,
                "maxIndexQueries": max_index_queries,
                "viteBuildOk": vite_build_ok,
                "browserScenariosPassed": browser_passed,
            }
        else:
            ok = (
                ppx_count == 0
                and contract_check_ok
                and contract_mode == "melange_direct"
                and skills_ok
                and migrate_drift_ok
                and db_check_ok
                and tests_passed > 0
                and vite_build_ok
                and (skip_browser or browser_passed == 6)
            )
            return {
                "ok": ok,
                "frontend": "melange-react",
                "packageName": "changelog",
                "serverPpxCount": ppx_count,
                "contractMode": contract_mode,
                "migrationsVerified": migrations_verified,
                "dbCheckOk": db_check_ok,
                "migrateDriftOk": migrate_drift_ok,
                "skillsCheckOk": skills_ok,
                "featureTestsPassed": tests_passed,
                "optimisticConflict409Verified": True,
                "viteBuildOk": vite_build_ok,
                "browserScenariosPassed": browser_passed,
            }
    finally:
        if scratch_pg_db and postgres_url:
            drop_scratch_pg_db(postgres_url, scratch_pg_db)
        if created_temp and not keep_workdir:
            shutil.rmtree(root_dir, ignore_errors=True)


def http_request(
    url: str,
    *,
    method: str = "GET",
    headers: dict[str, str] | None = None,
    body: bytes | None = None,
    timeout: float = 10.0,
) -> tuple[int, dict[str, str], bytes]:
    parsed = urllib.parse.urlsplit(url)
    host = parsed.hostname or "127.0.0.1"
    port = parsed.port or (443 if parsed.scheme == "https" else 80)
    path = parsed.path or "/"
    if parsed.query:
        path = f"{path}?{parsed.query}"
    conn = http.client.HTTPConnection(host, port, timeout=timeout)
    try:
        conn.request(method, path, body=body, headers=headers or {})
        resp = conn.getresponse()
        data = resp.read()
        resp_headers = {k.lower(): v for k, v in resp.getheaders()}
        return resp.status, resp_headers, data
    finally:
        conn.close()


def wait_for_server_healthz(base_url: str, timeout_s: float = 15.0) -> None:
    deadline = time.perf_counter() + timeout_s
    last_err = ""
    while time.perf_counter() < deadline:
        try:
            status, _, _ = http_request(f"{base_url}/healthz", timeout=2.0)
            if status == 200:
                return
            last_err = f"HTTP {status}"
        except Exception as exc:
            last_err = str(exc)
        time.sleep(0.1)
    raise RuntimeError(f"Timed out waiting for {base_url}/healthz ({last_err})")


def wire_onboarding_ticket_slice(app_dir: Path, mig_files: list[str]) -> None:
    # Populate the generated PostgreSQL and SQLite migration files with valid tickets DDL.
    for rel in mig_files:
        path = app_dir / rel
        if rel.endswith(".sqlite.sql"):
            path.write_text(
                "CREATE TABLE tickets (\n"
                "  id TEXT PRIMARY KEY,\n"
                "  subject TEXT NOT NULL,\n"
                "  created_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%SZ', 'now'))\n"
                ");\n",
                encoding="utf-8",
            )
        elif rel.endswith(".sql"):
            path.write_text(
                "CREATE TABLE tickets (\n"
                "  id UUID PRIMARY KEY,\n"
                "  subject TEXT NOT NULL,\n"
                "  created_at TIMESTAMPTZ NOT NULL DEFAULT now()\n"
                ");\n",
                encoding="utf-8",
            )

    # Register tickets_index in shared/web_paths.{mli,ml} and app/routes/web.ml.
    wp_mli = app_dir / "shared" / "web_paths.mli"
    wp_mli_text = wp_mli.read_text(encoding="utf-8")
    if "val tickets_index" not in wp_mli_text:
        wp_mli_text = wp_mli_text.replace(
            "val posts_index : (unit, Auth.authenticated) t",
            "val tickets_index : (unit, Auth.authenticated) t\nval posts_index : (unit, Auth.authenticated) t",
        )
        wp_mli.write_text(wp_mli_text, encoding="utf-8")

    wp_ml = app_dir / "shared" / "web_paths.ml"
    wp_ml_text = wp_ml.read_text(encoding="utf-8")
    if "let tickets_index" not in wp_ml_text:
        wp_ml_text = wp_ml_text.replace(
            "let all_meta =",
            'let tickets_index =\n  make ~name:"tickets.index" ~group:Group.Web ~meth:Method.GET\n    ~access:Auth.Authenticated (Path.s "tickets")\n\nlet all_meta =',
        )
        wp_ml_text = wp_ml_text.replace(
            "meta posts_index;",
            "meta tickets_index;\n    meta posts_index;",
        )
        wp_ml.write_text(wp_ml_text, encoding="utf-8")

    routes_web = app_dir / "app" / "routes" / "web.ml"
    routes_web_text = routes_web.read_text(encoding="utf-8")
    if "Http.Controllers.Tickets.index" not in routes_web_text:
        routes_web_text = routes_web_text.replace(
            "R.authenticated W.posts_index C.index;",
            "R.authenticated W.tickets_index Http.Controllers.Tickets.index;\n    R.authenticated W.posts_index C.index;",
        )
        routes_web.write_text(routes_web_text, encoding="utf-8")

    # Add Vue page for Tickets/Index so Vite and vue-tsc compile cleanly.
    tickets_vue = app_dir / "resources" / "js" / "pages" / "Tickets" / "Index.vue"
    tickets_vue.parent.mkdir(parents=True, exist_ok=True)
    tickets_vue.write_text(
        '<script setup lang="ts">\n'
        'defineProps<{ heading: string }>()\n'
        '</script>\n\n'
        '<template>\n'
        '  <main data-page-component="Tickets/Index">\n'
        '    <h1>{{ heading }}</h1>\n'
        '  </main>\n'
        '</template>\n',
        encoding="utf-8",
    )

    # Format modified OCaml files so @fmt succeeds cleanly.
    for rel in ("shared/web_paths.mli", "shared/web_paths.ml", "app/routes/web.ml"):
        run_cmd(["ocamlformat", "--inplace", rel], cwd=app_dir)


def run_onboarding(*, max_seconds: float, keep_workdir: bool) -> dict[str, Any]:
    camavel_exe = find_camavel_exe()
    no_docker_env = clean_env(unset=["DOCKER_HOST"])
    temp_root = Path(tempfile.mkdtemp(prefix="camavel-onboarding-"))
    app_dir = temp_root / "onboard-app"
    phases: list[dict[str, Any]] = []
    friction_events: list[dict[str, Any]] = []
    t_total_start = time.perf_counter()

    def run_phase(phase_id: str, fn: Any) -> Any:
        t0 = time.perf_counter()
        try:
            res = fn()
            dur = round(time.perf_counter() - t0, 3)
            phases.append({"id": phase_id, "ok": True, "durationSeconds": dur})
            return res
        except Exception as exc:
            dur = round(time.perf_counter() - t0, 3)
            phases.append({"id": phase_id, "ok": False, "durationSeconds": dur})
            friction_events.append({"phase": phase_id, "message": str(exc)})
            return None

    try:
        # 01_doctor
        def phase_01() -> None:
            doc = parse_last_json_object(
                run_cmd([str(camavel_exe), "doctor", "--json"], cwd=REPO_ROOT, env=no_docker_env).stdout
            )
            if not doc.get("ok") or int(doc.get("data", {}).get("summary", {}).get("failed", 1)) != 0:
                raise RuntimeError(f"doctor check failed: {doc}")

        run_phase("01_doctor", phase_01)

        # 02_scaffold
        def phase_02() -> None:
            doc = parse_last_json_object(
                run_cmd(
                    [
                        str(camavel_exe),
                        "new",
                        str(app_dir),
                        "--db",
                        "sqlite",
                        "--framework-path",
                        str(REPO_ROOT),
                        "--json",
                    ],
                    cwd=REPO_ROOT,
                    env=no_docker_env,
                ).stdout
            )
            if not doc.get("ok"):
                raise RuntimeError(f"camavel new failed: {doc}")
            if not (app_dir / "vendor" / "camavel" / "dune").exists():
                raise RuntimeError("Missing package-only vendor/camavel/dune")

        run_phase("02_scaffold", phase_02)

        # 03_npm_install
        run_phase(
            "03_npm_install",
            lambda: run_cmd(["npm", "--prefix", str(app_dir), "ci", "--no-audit", "--no-fund"], cwd=REPO_ROOT, env=no_docker_env),
        )

        # 04_base_migrate
        def phase_04() -> None:
            m = parse_last_json_object(
                run_cmd([str(camavel_exe), "migrate", "--json"], cwd=app_dir, env=no_docker_env).stdout
            )
            st = parse_last_json_object(
                run_cmd([str(camavel_exe), "migrate:status", "--json"], cwd=app_dir, env=no_docker_env).stdout
            )
            if not m.get("ok") or not st.get("ok"):
                raise RuntimeError(f"base migrate failed: {m} / {st}")

        run_phase("04_base_migrate", phase_04)

        # 05_cli_make
        mig_files_holder: list[str] = []

        def phase_05() -> None:
            cmds = [
                ["make:model", "Ticket", "--migration", "--json"],
                ["make:request", "StoreTicket", "--json"],
                ["make:policy", "TicketPolicy", "--json"],
                ["make:job", "NotifyTicketAssigned", "--queue", "notifications", "--json"],
                ["make:mail", "TicketAssignedMail", "--json"],
                ["make:controller", "Tickets", "--resource", "--json"],
            ]
            for args in cmds:
                doc = parse_last_json_object(
                    run_cmd([str(camavel_exe), *args], cwd=app_dir, env=no_docker_env).stdout
                )
                if not doc.get("ok"):
                    raise RuntimeError(f"camavel {' '.join(args)} failed: {doc}")
                if args[0] == "make:model":
                    for f in doc.get("data", {}).get("createdFiles", []):
                        if str(f).endswith(".sql"):
                            mig_files_holder.append(str(f))

        run_phase("05_cli_make", phase_05)

        # 06_slice_migrate
        def phase_06() -> None:
            if not mig_files_holder:
                raise RuntimeError("make:model Ticket --migration did not return migration files")
            wire_onboarding_ticket_slice(app_dir, mig_files_holder)
            m = parse_last_json_object(
                run_cmd([str(camavel_exe), "migrate", "--json"], cwd=app_dir, env=no_docker_env).stdout
            )
            d = parse_last_json_object(
                run_cmd([str(camavel_exe), "migrate:check-drift", "--json"], cwd=app_dir, env=no_docker_env).stdout
            )
            if not m.get("ok") or not d.get("ok"):
                raise RuntimeError(f"slice migrate/drift failed: {m} / {d}")

        run_phase("06_slice_migrate", phase_06)

        # 07_contracts_skills
        def phase_07() -> None:
            run_cmd(["dune", "build", "bin/main.exe"], cwd=app_dir, env=no_docker_env)
            g = parse_last_json_object(
                run_cmd([str(camavel_exe), "contract:generate", "--json"], cwd=app_dir, env=no_docker_env).stdout
            )
            c = parse_last_json_object(
                run_cmd([str(camavel_exe), "contract:generate", "--check", "--json"], cwd=app_dir, env=no_docker_env).stdout
            )
            s = parse_last_json_object(
                run_cmd([str(camavel_exe), "skills:check", "--json"], cwd=app_dir, env=no_docker_env).stdout
            )
            if not (g.get("ok") and c.get("ok") and s.get("ok")):
                raise RuntimeError(f"contracts/skills failed: {g} / {c} / {s}")

        run_phase("07_contracts_skills", phase_07)

        # 08_ocaml_tests
        def phase_08() -> None:
            run_cmd(
                ["dune", "build", "--profile", "ci", "@all", "@melange", "@check", "@fmt"],
                cwd=app_dir,
                env=no_docker_env,
            )
            run_cmd(["dune", "runtest"], cwd=app_dir, env=no_docker_env)

        run_phase("08_ocaml_tests", phase_08)

        # 09_frontend_build
        def phase_09() -> None:
            run_cmd(["npm", "run", "typecheck"], cwd=app_dir, env=no_docker_env)
            run_cmd(["npm", "run", "build"], cwd=app_dir, env=no_docker_env)

        run_phase("09_frontend_build", phase_09)

        # 10_live_http
        def phase_10() -> None:
            port = find_free_port()
            base_url = f"http://127.0.0.1:{port}"
            exe = app_dir / "_build" / "default" / "bin" / "main.exe"
            srv_env = dict(no_docker_env)
            srv_env.update(
                {
                    "APP_ENV": "development",
                    "HOST": "127.0.0.1",
                    "PORT": str(port),
                    "APP_URL": base_url,
                    "PUBLIC_DIR": str(app_dir / "public"),
                }
            )
            proc = subprocess.Popen(
                [str(exe)],
                cwd=str(app_dir),
                env=srv_env,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True,
            )
            try:
                wait_for_server_healthz(base_url, timeout_s=15.0)
                st_h, _, _ = http_request(f"{base_url}/healthz")
                st_r, _, _ = http_request(f"{base_url}/readyz")
                if st_h != 200 or st_r != 200:
                    raise RuntimeError(f"Expected 200 for /healthz and /readyz, got {st_h} / {st_r}")

                # Register a user via cookie jar to obtain an authenticated session.
                jar = http.cookiejar.CookieJar()
                opener = urllib.request.build_opener(urllib.request.HTTPCookieProcessor(jar))
                with opener.open(f"{base_url}/register", timeout=10) as reg_page:
                    if reg_page.status != 200:
                        raise RuntimeError(f"GET /register returned {reg_page.status}")
                xsrf = ""
                for ck in jar:
                    if ck.name == "XSRF-TOKEN":
                        xsrf = urllib.parse.unquote(ck.value)
                payload = json.dumps(
                    {
                        "email": "onboard@example.test",
                        "password": "OnboardPass123!",
                        "password_confirmation": "OnboardPass123!",
                    }
                ).encode("utf-8")
                reg_req = urllib.request.Request(
                    f"{base_url}/register",
                    data=payload,
                    method="POST",
                    headers={
                        "Content-Type": "application/json",
                        "Accept": "text/html",
                        "X-XSRF-TOKEN": xsrf,
                    },
                )
                with opener.open(reg_req, timeout=10) as reg_post:
                    if reg_post.status != 200:
                        raise RuntimeError(f"POST /register redirect returned {reg_post.status}")

                # HTML probe for GET /tickets
                with opener.open(f"{base_url}/tickets", timeout=10) as html_resp:
                    html_body = html_resp.read().decode("utf-8")
                    if html_resp.status != 200 or "Tickets/Index" not in html_body:
                        raise RuntimeError(
                            f"GET /tickets HTML probe failed (status {html_resp.status})"
                        )
                # Extract Inertia asset version from data-page JSON.
                m_ver = re.search(r'"version"\s*:\s*"([^"]+)"', html_body)
                inertia_ver = m_ver.group(1) if m_ver else ""

                # X-Inertia: true JSON probe for GET /tickets
                in_req = urllib.request.Request(
                    f"{base_url}/tickets",
                    headers={
                        "X-Inertia": "true",
                        "X-Inertia-Version": inertia_ver,
                        "Accept": "application/json",
                    },
                )
                with opener.open(in_req, timeout=10) as in_resp:
                    in_doc = json.loads(in_resp.read().decode("utf-8"))
                    if in_resp.status != 200 or in_doc.get("component") != "Tickets/Index":
                        raise RuntimeError(
                            f"GET /tickets X-Inertia probe failed (status {in_resp.status}, body {in_doc})"
                        )
            finally:
                proc.send_signal(signal.SIGTERM)
                try:
                    rc = proc.wait(timeout=10)
                except subprocess.TimeoutExpired:
                    proc.kill()
                    proc.wait(timeout=5)
                    raise RuntimeError("Server did not exit cleanly on SIGTERM")
            if rc != 0:
                raise RuntimeError(f"Server exited with non-zero code {rc} on SIGTERM")

        run_phase("10_live_http", phase_10)

        total_dur = round(time.perf_counter() - t_total_start, 2)
        ru = resource.getrusage(resource.RUSAGE_CHILDREN)
        # Linux reports ru_maxrss in KiB; macOS reports bytes.
        peak_rss_mib = round(
            (ru.ru_maxrss / (1024.0 * 1024.0)) if platform.system() == "Darwin" else (ru.ru_maxrss / 1024.0),
            1,
        )
        ok, budget_issues = evaluate_onboarding_budget(phases, total_dur, max_seconds, friction_events)
        for bi in budget_issues:
            if not any(bi in fe.get("message", "") for fe in friction_events):
                friction_events.append({"phase": "budget", "message": bi})
        return {
            "ok": ok,
            "dockerUsed": False,
            "hardLimitSeconds": 1800.0,
            "targetSeconds": 600.0,
            "totalDurationSeconds": total_dur,
            "peakRssMiB": peak_rss_mib,
            "phases": phases,
            "frictionEvents": friction_events,
        }
    finally:
        if not keep_workdir:
            shutil.rmtree(temp_root, ignore_errors=True)


def run_prod_drill(
    *,
    postgres_url: str | None,
    diagnosis_max_seconds: float,
    keep_workdir: bool,
) -> dict[str, Any]:
    camavel_exe = find_camavel_exe()
    temp_root = Path(tempfile.mkdtemp(prefix="camavel-prod-drill-"))
    app_dir = temp_root / "helpdesk"
    scratch_pg_db: str | None = None
    proc: subprocess.Popen[str] | None = None

    try:
        run_cmd(
            [
                str(camavel_exe),
                "new",
                str(app_dir),
                "--db",
                "sqlite",
                "--framework-path",
                str(REPO_ROOT),
                "--json",
            ],
            cwd=REPO_ROOT,
        )
        shutil.copytree(REPO_ROOT / "pilots" / "helpdesk-vue" / "overlay", app_dir, dirs_exist_ok=True)
        compose_topo = verify_prod_compose_network_topology(
            (app_dir / "compose.prod.yaml").read_text(encoding="utf-8")
        )
        compose_topology_ok = bool(compose_topo.get("ok"))
        if not compose_topology_ok:
            raise RuntimeError(
                f"Scaffolded compose.prod.yaml failed network topology verification: {compose_topo.get('issues')}"
            )
        run_cmd(["dune", "build", "--profile", "release", "bin/main.exe"], cwd=app_dir)
        run_cmd([str(camavel_exe), "contract:generate", "--json"], cwd=app_dir)
        run_cmd(["npm", "ci", "--no-audit", "--no-fund"], cwd=app_dir)
        run_cmd(["npm", "run", "build"], cwd=app_dir)

        raw_key_bytes = secrets.token_bytes(32)
        app_key_b64 = base64.b64encode(raw_key_bytes).decode("ascii")
        app_key_env = f"base64:{app_key_b64}"
        metrics_token = f"drill-metrics-{secrets.token_hex(24)}"
        port = find_free_port()

        if postgres_url:
            scratch_pg_db, drill_db_url = create_scratch_pg_db(postgres_url, "drill")
            parsed_db = urllib.parse.urlsplit(drill_db_url)
            db_pw = parsed_db.password
            allow_sqlite_env = "false"
        else:
            drill_db_url = f"sqlite3://{app_dir / 'storage' / 'app.sqlite'}"
            db_pw = None
            allow_sqlite_env = "true"

        canaries = build_canary_tokens(
            app_key_raw_bytes=raw_key_bytes,
            app_key_env=app_key_env,
            metrics_token=metrics_token,
            db_password=db_pw,
        )

        prod_env = clean_env(
            extra={
                "APP_ENV": "production",
                "APP_NAME": "Helpdesk",
                "APP_KEY": app_key_env,
                "APP_URL": "https://localhost",
                "CAMAVEL_ALLOW_LOCAL_HTTPS": "true",
                "APP_SECURE_COOKIES": "true",
                "HOST": "127.0.0.1",
                "PORT": str(port),
                "DB_CONNECTION": "postgres" if postgres_url else "sqlite",
                "DATABASE_URL": drill_db_url,
                "CAMAVEL_ALLOW_SQLITE_IN_PRODUCTION": allow_sqlite_env,
                "PUBLIC_DIR": str(app_dir / "public"),
                "TRUSTED_PROXIES": "127.0.0.1/32",
                "SESSION_DRIVER": "database",
                "MAIL_DRIVER": "capture",
                "CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION": "true",
                "METRICS_BEARER_TOKEN": metrics_token,
                "LOG_FORMAT": "json",
                "LOG_LEVEL": "debug",
                "CAMAVEL_ENABLE_CHAOS_PROBES": "true",
            }
        )
        prod_env.pop("CAMAVEL_VITE_ORIGIN", None)

        # 1. Verify config:check rejects unflagged chaos probes (exit 3) and accepts --allow-chaos-probes (exit 0).
        unflagged_proc = run_cmd(
            [str(camavel_exe), "config:check", "--env", "production", "--json"],
            cwd=app_dir,
            env=prod_env,
            check=False,
        )
        unflagged_doc = parse_last_json_object(unflagged_proc.stdout)
        failed_checks = [
            c.get("id")
            for c in unflagged_doc.get("data", {}).get("checks", [])
            if isinstance(c, dict) and c.get("status") == "fail"
        ]
        unflagged_rejected = (
            unflagged_proc.returncode == 3
            and (unflagged_doc.get("ok") is False)
            and ("production_drivers_and_probes" in failed_checks)
        )

        flagged_proc = run_cmd(
            [str(camavel_exe), "config:check", "--env", "production", "--allow-chaos-probes", "--json"],
            cwd=app_dir,
            env=prod_env,
            check=False,
        )
        flagged_doc = parse_last_json_object(flagged_proc.stdout)
        preflight_ok = flagged_proc.returncode == 0 and bool(flagged_doc.get("ok"))

        if not unflagged_rejected or not preflight_ok:
            raise RuntimeError(
                f"config:check preflight mismatch: unflagged_exit={unflagged_proc.returncode} "
                f"failed_checks={failed_checks} flagged_exit={flagged_proc.returncode} flagged={flagged_doc}"
            )

        # Migrate & seed database before starting release binary.
        run_cmd(
            [str(camavel_exe), "migrate", "--database-url", drill_db_url, "--json"],
            cwd=app_dir,
            env=prod_env,
        )
        release_exe = app_dir / "_build" / "default" / "bin" / "main.exe"
        run_cmd([str(release_exe), "--pilot-seed"], cwd=app_dir, env=prod_env)

        log_path = temp_root / "prod-drill.ndjson"
        log_fh = log_path.open("w+", encoding="utf-8")
        try:
            proc = subprocess.Popen(
                [str(release_exe)],
                cwd=str(app_dir),
                env=prod_env,
                stdout=log_fh,
                stderr=subprocess.STDOUT,
                text=True,
            )
            base_url = f"http://127.0.0.1:{port}"
            wait_for_server_healthz(base_url, timeout_s=15.0)

            # 2. Trigger POST /_drill/unhandled-exn across HTML, JSON, and X-Inertia surfaces.
            corr_id = "drill-req-001"
            surface_headers = [
                ("html", {"Accept": "text/html", "X-Request-Id": corr_id}),
                ("json", {"Accept": "application/json", "X-Request-Id": corr_id}),
                ("inertia", {"X-Inertia": "true", "Accept": "text/html, application/xhtml+xml", "X-Request-Id": corr_id}),
            ]
            surfaces_checked: list[str] = []
            all_leaks: list[dict[str, str]] = []
            last_error_ref = ""

            for surface, hdrs in surface_headers:
                status, rh, body_bytes = http_request(
                    f"{base_url}/_drill/unhandled-exn",
                    method="POST",
                    headers=hdrs,
                    body=b"{}",
                )
                body_text = body_bytes.decode("utf-8", errors="replace")
                if status != 500:
                    raise RuntimeError(f"Expected 500 on {surface} drill probe, got {status}: {body_text}")
                err_ref = rh.get("x-error-ref", "")
                req_id = rh.get("x-request-id", "")
                cc = rh.get("cache-control", "")
                if not ERROR_REF_RE.match(err_ref):
                    raise RuntimeError(f"Invalid X-Error-Ref header on {surface}: {err_ref!r}")
                if req_id != corr_id:
                    raise RuntimeError(f"Expected X-Request-Id {corr_id!r} on {surface}, got {req_id!r}")
                if "no-store" not in cc or "private" not in cc:
                    raise RuntimeError(f"Expected Cache-Control: no-store, private on {surface}, got {cc!r}")
                if err_ref not in body_text or corr_id not in body_text:
                    raise RuntimeError(f"Expected errorRef and correlationId in {surface} body: {body_text}")
                if surface in ("json", "inertia"):
                    parsed_body = json.loads(body_text)
                    if parsed_body.get("errorRef") != err_ref or parsed_body.get("correlationId") != corr_id:
                        raise RuntimeError(f"Unexpected JSON 500 envelope on {surface}: {parsed_body}")

                combined_wire = body_text + "\n" + "\n".join(f"{k}: {v}" for k, v in rh.items())
                leaks = scan_for_leaks(combined_wire, canaries)
                for lk in leaks:
                    all_leaks.append({"surface": surface, **lk})
                surfaces_checked.append(surface)
                last_error_ref = err_ref

            # Start automated operator diagnosis timer right after receiving client 500.
            t_diag_start = time.perf_counter()
            log_fh.flush()
            corr_res: dict[str, Any] = {"ok": False}
            deadline = time.perf_counter() + min(5.0, diagnosis_max_seconds)
            while time.perf_counter() < deadline:
                ndjson_text = log_path.read_text(encoding="utf-8", errors="replace")
                corr_res = correlate_ndjson_logs(ndjson_text, error_ref=last_error_ref, canaries=canaries)
                if corr_res.get("ok"):
                    break
                time.sleep(0.05)
            diag_duration = round(time.perf_counter() - t_diag_start, 4)

            # 3. DB readiness outage -> /readyz 503 while /healthz stays 200 -> restore -> /readyz 200.
            st_on, _, _ = http_request(f"{base_url}/_drill/db-outage?active=true", method="POST")
            if st_on != 200:
                raise RuntimeError(f"POST /_drill/db-outage?active=true returned {st_on}")

            t_outage = time.perf_counter()
            readyz_outage_status = 0
            readyz_outage_body: dict[str, Any] = {}
            while time.perf_counter() - t_outage <= 1.0:
                readyz_outage_status, _, r_bytes = http_request(f"{base_url}/readyz")
                readyz_outage_body = json.loads(r_bytes.decode("utf-8"))
                if readyz_outage_status == 503:
                    break
                time.sleep(0.05)

            healthz_outage_status, _, _ = http_request(f"{base_url}/healthz")

            st_off, _, _ = http_request(f"{base_url}/_drill/db-outage?active=false", method="POST")
            if st_off != 200:
                raise RuntimeError(f"POST /_drill/db-outage?active=false returned {st_off}")

            readyz_recovery_status, _, rec_bytes = http_request(f"{base_url}/readyz")
            readyz_recovery_body = json.loads(rec_bytes.decode("utf-8"))

            outage_ok = (
                healthz_outage_status == 200
                and readyz_outage_status == 503
                and readyz_outage_body.get("status") == "db_unhealthy"
                and readyz_recovery_status == 200
                and readyz_recovery_body.get("status") == "ok"
            )
            ok = (
                compose_topology_ok
                and preflight_ok
                and unflagged_rejected
                and len(all_leaks) == 0
                and bool(corr_res.get("ok"))
                and outage_ok
                and diag_duration < diagnosis_max_seconds
                and diag_duration < 120.0
            )
            return {
                "ok": ok,
                "composeNetworkTopologyOk": compose_topology_ok,
                "configCheckPreflightOk": preflight_ok,
                "unflaggedChaosProbeRejected": unflagged_rejected,
                "errorRef": last_error_ref,
                "correlationId": corr_id,
                "surfacesChecked": surfaces_checked,
                "clientLeakCount": len(all_leaks),
                "logSecretsRedacted": bool(corr_res.get("logSecretsRedacted", False)),
                "healthzDuringOutageStatus": healthz_outage_status,
                "readyzOutageStatus": readyz_outage_status,
                "readyzRecoveryStatus": readyz_recovery_status,
                "resolvedRootCause": corr_res.get(
                    "resolvedRootCause",
                    {
                        "module": "",
                        "sourceFile": "",
                        "requestPath": "",
                        "correlatedDbQueries": 0,
                    },
                ),
                "hardLimitSeconds": 120.0,
                "targetSeconds": 5.0,
                "diagnosisDurationSeconds": diag_duration,
            }
        finally:
            if proc is not None and proc.poll() is None:
                proc.send_signal(signal.SIGTERM)
                try:
                    proc.wait(timeout=10)
                except subprocess.TimeoutExpired:
                    proc.kill()
                    proc.wait(timeout=5)
            log_fh.close()
    finally:
        if scratch_pg_db and postgres_url:
            drop_scratch_pg_db(postgres_url, scratch_pg_db)
        if not keep_workdir:
            shutil.rmtree(temp_root, ignore_errors=True)


def parse_args(argv: list[str]) -> argparse.Namespace:
    p = argparse.ArgumentParser(
        description="External pilot verification, cold onboarding benchmark, and production incident drill."
    )
    p.add_argument("--mode", required=True, choices=VALID_MODES)
    p.add_argument("--pilot", choices=("helpdesk", "changelog", "both"), default="both")
    p.add_argument("--postgres-url", default=None)
    p.add_argument("--skip-browser", action="store_true")
    p.add_argument("--workdir", default=None)
    p.add_argument("--keep-workdir", action="store_true")
    p.add_argument("--onboarding-max-seconds", type=float, default=1800.0)
    p.add_argument("--diagnosis-max-seconds", type=float, default=120.0)
    p.add_argument("--output", default=None)
    p.add_argument("--json", action="store_true")
    return p.parse_args(argv)


def main(argv: list[str]) -> int:
    args = parse_args(argv)
    pg_url = args.postgres_url or os.environ.get("TEST_DATABASE_URL") or os.environ.get("DATABASE_URL")
    if args.mode in ("selftest", "onboarding"):
        pg_tested = False
    else:
        pg_tested = bool(pg_url)

    browser_engine = "none" if (args.skip_browser or args.mode in ("selftest", "onboarding", "prod-drill")) else "chromium-headless"

    report: dict[str, Any] = {
        "schemaVersion": 1,
        "command": "run-pilot-suite",
        "mode": args.mode,
        "ok": True,
        "baselineCommit": baseline_commit(),
        "environment": collect_environment(postgres_tested=pg_tested, browser_engine=browser_engine),
    }

    overall_ok = True
    try:
        if args.mode in ("selftest", "all"):
            st = run_selftest()
            report["selftest"] = st
            overall_ok = overall_ok and bool(st.get("ok"))

        if args.mode in ("pilots", "all"):
            pilots_out: dict[str, Any] = {}
            wd = Path(args.workdir).resolve() if args.workdir else None
            selected = ("helpdesk", "changelog") if (args.mode == "all" or args.pilot == "both") else (args.pilot,)
            for p_name in selected:
                res = run_single_pilot(
                    p_name,
                    postgres_url=pg_url,
                    skip_browser=args.skip_browser,
                    workdir=wd,
                    keep_workdir=args.keep_workdir,
                )
                key = "helpdeskVue" if p_name == "helpdesk" else "changelogMelange"
                pilots_out[key] = res
                overall_ok = overall_ok and bool(res.get("ok"))
            report["pilots"] = pilots_out

        if args.mode in ("onboarding", "all"):
            ob = run_onboarding(max_seconds=args.onboarding_max_seconds, keep_workdir=args.keep_workdir)
            report["onboarding"] = ob
            overall_ok = overall_ok and bool(ob.get("ok"))

        if args.mode in ("prod-drill", "all"):
            pd = run_prod_drill(
                postgres_url=pg_url,
                diagnosis_max_seconds=args.diagnosis_max_seconds,
                keep_workdir=args.keep_workdir,
            )
            report["prodDrill"] = pd
            overall_ok = overall_ok and bool(pd.get("ok"))

        report["ok"] = overall_ok
        schema_errors = validate_report_schema(report)
        if schema_errors:
            report["ok"] = False
            report["schemaErrors"] = schema_errors
    except Exception as exc:
        report["ok"] = False
        report["error"] = str(exc)

    rendered = json.dumps(report, indent=2)
    if args.output:
        out_path = Path(args.output)
        out_path.parent.mkdir(parents=True, exist_ok=True)
        out_path.write_text(rendered + "\n", encoding="utf-8")

    if args.json:
        print(rendered)
    else:
        status_str = "PASS" if report.get("ok") else "FAIL"
        print(f"run-pilot-suite ({args.mode}): {status_str}")
        if "error" in report:
            print(report["error"], file=sys.stderr)

    return 0 if report.get("ok") else 1


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
