#!/usr/bin/env python3
"""Automated chaos and zero-downtime cutover drill runner for Camavel.

Uses exclusively the Python 3.11+ standard library so CI runners and operator
machines do not install third-party Python dependencies.

Usage:
  python3 scripts/chaos-drill.py --selftest
  python3 scripts/chaos-drill.py --scenario all --image camavel-app:release --skip-build --json
"""

from __future__ import annotations

import argparse
import base64
import concurrent.futures
import http.client
import json
import math
import os
import random
import shutil
import socket
import ssl
import struct
import subprocess
import sys
import tempfile
import threading
import time
from pathlib import Path
from typing import Any, Callable, Dict, List, Optional, Tuple


REPO_ROOT = Path(__file__).resolve().parent.parent
ADVISORY_LOCK_CLASS_ID = 1819436652
EXPECTED_MIGRATION_COUNT = 8
ALL_SCENARIOS = ("rolling-drain", "worker-sigkill", "migrate-race", "mid-query-cancel")


def percentile(values: List[float], pct: float) -> float:
    """Compute linear-interpolated percentile in milliseconds (0.0 on empty)."""
    if not values:
        return 0.0
    ordered = sorted(values)
    if len(ordered) == 1:
        return round(float(ordered[0]), 2)
    rank = (max(0.0, min(100.0, pct)) / 100.0) * (len(ordered) - 1)
    lo = int(math.floor(rank))
    hi = int(math.ceil(rank))
    if lo == hi:
        return round(float(ordered[lo]), 2)
    frac = rank - lo
    interp = ordered[lo] + (ordered[hi] - ordered[lo]) * frac
    return round(float(interp), 2)


def evaluate_rolling_drain(metrics: Dict[str, Any]) -> bool:
    return (
        int(metrics.get("totalRequests", 0)) >= 1000
        and int(metrics.get("droppedRequests", 1)) == 0
        and int(metrics.get("non2xxResponses", 1)) == 0
        and float(metrics.get("blueReadyz503Ms", 9999.0)) <= 200.0
        and float(metrics.get("greenReadyz503Ms", 9999.0)) <= 200.0
        and int(metrics.get("blueExitCode", 1)) == 0
        and int(metrics.get("greenExitCode", 1)) == 0
    )


def evaluate_worker_sigkill(metrics: Dict[str, Any]) -> bool:
    return (
        bool(metrics.get("LeaseProtectedBeforeExpiry", False))
        and float(metrics.get("recoveryLatencyMs", 99999.0)) <= 7000.0
        and metrics.get("postStatus") == "published"
        and int(metrics.get("postVersion", 0)) == 2
        and int(metrics.get("remainingJobs", 1)) == 0
        and int(metrics.get("failedJobs", 1)) == 0
    )


def evaluate_migrate_race(metrics: Dict[str, Any]) -> bool:
    return (
        int(metrics.get("advisoryLockClassId", 0)) == ADVISORY_LOCK_CLASS_ID
        and bool(metrics.get("observedContentionInPgLocks", False))
        and int(metrics.get("migratorAExitCode", 1)) == 0
        and int(metrics.get("migratorBExitCode", 1)) == 0
        and int(metrics.get("totalAppliedAcrossPair", 0)) == EXPECTED_MIGRATION_COUNT
        and bool(metrics.get("driftCheckOk", False))
    )


def evaluate_mid_query_cancel(metrics: Dict[str, Any]) -> bool:
    return (
        int(metrics.get("abortedClients", 0)) >= 8
        and int(metrics.get("idleInTransactionAfterMs", 1)) == 0
        and int(metrics.get("postCancelRequestsOk", 0)) == 16
        and int(metrics.get("readyzStatus", 0)) == 200
    )


def build_report(image: str, scenarios: Dict[str, Dict[str, Any]]) -> Dict[str, Any]:
    all_ok = bool(scenarios) and all(bool(s.get("ok", False)) for s in scenarios.values())
    return {
        "schemaVersion": 1,
        "ok": all_ok,
        "image": image,
        "scenarios": scenarios,
    }


def run_with_guaranteed_teardown(
    action: Callable[[], Dict[str, Any]],
    teardown: Callable[[], None],
) -> Tuple[Optional[Dict[str, Any]], Optional[Exception], Optional[Exception]]:
    result: Optional[Dict[str, Any]] = None
    action_err: Optional[Exception] = None
    teardown_err: Optional[Exception] = None
    try:
        result = action()
    except Exception as exc:
        action_err = exc
    finally:
        try:
            teardown()
        except Exception as td_exc:
            teardown_err = td_exc
    return result, action_err, teardown_err


def allocate_port() -> int:
    with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as s:
        s.bind(("127.0.0.1", 0))
        return int(s.getsockname()[1])


def generate_app_key() -> str:
    raw = os.urandom(32)
    return "base64:" + base64.b64encode(raw).decode("ascii")


def pick_isolated_subnet() -> str:
    octet = random.randint(40, 220)
    return f"172.29.{octet}.0/24"


def run_cmd(
    cmd: List[str],
    *,
    cwd: Optional[Path] = None,
    env: Optional[Dict[str, str]] = None,
    check: bool = True,
    timeout: float = 120.0,
) -> subprocess.CompletedProcess[str]:
    proc = subprocess.run(
        cmd,
        cwd=str(cwd) if cwd is not None else None,
        env=env,
        capture_output=True,
        text=True,
        timeout=timeout,
        check=False,
    )
    if check and proc.returncode != 0:
        raise RuntimeError(
            f"Command failed ({proc.returncode}): {' '.join(cmd)}\n"
            f"stdout: {proc.stdout.strip()}\nstderr: {proc.stderr.strip()}"
        )
    return proc


def http_get_local(port: int, path: str, timeout: float = 2.0) -> Tuple[int, str]:
    conn = http.client.HTTPConnection("127.0.0.1", port, timeout=timeout)
    try:
        conn.request("GET", path, headers={"Host": "localhost", "Connection": "close"})
        resp = conn.getresponse()
        body = resp.read().decode("utf-8", errors="replace")
        return resp.status, body
    finally:
        conn.close()


class LocalhostHTTPSConnection(http.client.HTTPSConnection):
    """Dial 127.0.0.1 over IPv4 while presenting TLS SNI 'localhost' to Caddy."""

    def __init__(self, port: int, *, timeout: float = 3.0, context: Optional[ssl.SSLContext] = None) -> None:
        super().__init__("127.0.0.1", port, timeout=timeout, context=context or ssl._create_unverified_context())

    def connect(self) -> None:
        sock = socket.create_connection(("127.0.0.1", self.port), self.timeout)
        self.sock = self._context.wrap_socket(sock, server_hostname="localhost")


def https_request_local(
    port: int,
    method: str,
    path: str,
    *,
    body: Optional[bytes] = None,
    headers: Optional[Dict[str, str]] = None,
    timeout: float = 3.0,
) -> Tuple[int, Dict[str, str], str]:
    ctx = ssl._create_unverified_context()
    conn = LocalhostHTTPSConnection(port, timeout=timeout, context=ctx)
    try:
        req_headers = {"Host": "localhost", "Connection": "close"}
        if headers:
            req_headers.update(headers)
        conn.request(method, path, body=body, headers=req_headers)
        resp = conn.getresponse()
        data = resp.read().decode("utf-8", errors="replace")
        hdrs = {k.lower(): v for k, v in resp.getheaders()}
        return resp.status, hdrs, data
    finally:
        conn.close()


def wait_until(predicate: Callable[[], bool], timeout_s: float, interval_s: float = 0.05, label: str = "condition") -> None:
    deadline = time.monotonic() + timeout_s
    last_err: Optional[Exception] = None
    while time.monotonic() < deadline:
        try:
            if predicate():
                return
        except Exception as exc:
            last_err = exc
        time.sleep(interval_s)
    raise TimeoutError(f"Timed out waiting for {label} after {timeout_s:.1f}s (last_err={last_err})")


def psql_scalar(pg_container: str, db: str, sql: str) -> str:
    proc = run_cmd(
        ["docker", "exec", pg_container, "psql", "-U", "camavel", "-d", db, "-tAc", sql],
        check=True,
        timeout=15.0,
    )
    return proc.stdout.strip()


def compose_down(compose_file: Path, project: str) -> None:
    subprocess.run(
        ["docker", "compose", "-p", project, "-f", str(compose_file), "down", "-v", "--remove-orphans"],
        capture_output=True,
        text=True,
        timeout=60,
        check=False,
    )


def inspect_exit_code(container_name: str, timeout_s: float = 20.0) -> int:
    deadline = time.monotonic() + timeout_s
    while time.monotonic() < deadline:
        proc = run_cmd(
            ["docker", "inspect", "--format", "{{.State.Running}} {{.State.ExitCode}}", container_name],
            check=True,
        )
        parts = proc.stdout.strip().split()
        if len(parts) == 2 and parts[0] == "false":
            return int(parts[1])
        time.sleep(0.05)
    raise TimeoutError(f"Container {container_name} did not exit within {timeout_s}s")


def scenario_rolling_drain(image: str, keep_stack: bool) -> Dict[str, Any]:
    project = f"camavel-chaos-drain-{os.getpid()}-{int(time.time())}"
    tmp_dir = Path(tempfile.mkdtemp(prefix=f"{project}_"))
    compose_file = tmp_dir / "compose.yaml"
    caddyfile_dst = tmp_dir / "Caddyfile"
    shutil.copy2(REPO_ROOT / "Caddyfile", caddyfile_dst)

    blue_port = allocate_port()
    green_port = allocate_port()
    http_port = allocate_port()
    https_port = allocate_port()
    subnet = pick_isolated_subnet()
    app_key = generate_app_key()
    pg_pw = "chaos_pg_pw_2026"

    compose_yaml = f"""
x-app-common: &app-common
  image: {image}
  user: "10001:10001"
  read_only: true
  tmpfs:
    - /tmp:rw,noexec,nosuid,size=64m
  cap_drop:
    - ALL
  security_opt:
    - no-new-privileges:true
  environment:
    APP_ENV: production
    APP_NAME: CamavelChaos
    APP_URL: https://localhost
    APP_KEY: "{app_key}"
    HOST: 0.0.0.0
    PORT: "8000"
    APP_HOST: 0.0.0.0
    APP_PORT: "8000"
    DATABASE_URL: postgresql://camavel:{pg_pw}@postgres:5432/camavel
    DB_POOL_MAX_SIZE: "16"
    SESSION_DRIVER: database
    APP_SECURE_COOKIES: "true"
    SECURE_COOKIES: "true"
    TRUSTED_PROXIES: "{subnet}"
    CAMAVEL_ALLOW_LOCAL_HTTPS: "true"
    MAIL_DRIVER: capture
    CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION: "true"
    PUBLIC_DIR: /srv/camavel/public
    STORAGE_LOCAL_ROOT: /srv/camavel/storage/app
    MAIL_CAPTURE_DIR: /srv/camavel/storage/mail-capture
    CAMAVEL_APP_BIN: /usr/local/bin/camavel-web
    SHUTDOWN_READINESS_GRACE_SECONDS: "1.5"
    CAMAVEL_READINESS_DRAIN_SECONDS: "1.5"
    SHUTDOWN_DRAIN_SECONDS: "15"

services:
  postgres:
    image: postgres:16-bookworm
    environment:
      POSTGRES_USER: camavel
      POSTGRES_PASSWORD: {pg_pw}
      POSTGRES_DB: camavel
    networks:
      - chaos_internal
    healthcheck:
      test: ["CMD-SHELL", "pg_isready -U camavel -d camavel"]
      interval: 1s
      timeout: 2s
      retries: 20

  migrate:
    <<: *app-common
    restart: "no"
    depends_on:
      postgres:
        condition: service_healthy
    entrypoint: ["/bin/sh", "-ec"]
    command:
      - |
        cp -a /srv/camavel/public/. /var/www/public/
        /usr/local/bin/camavel config:check --env production
        /usr/local/bin/camavel migrate --lock-timeout-ms 30000
        /usr/local/bin/camavel migrate:check-drift
    volumes:
      - public_assets:/var/www/public
      - app_storage:/srv/camavel/storage
    networks:
      - chaos_internal

  web_blue:
    <<: *app-common
    container_name: {project}-web_blue
    stop_signal: SIGTERM
    stop_grace_period: 20s
    depends_on:
      postgres:
        condition: service_healthy
      migrate:
        condition: service_completed_successfully
    ports:
      - "127.0.0.1:{blue_port}:8000"
    volumes:
      - app_storage:/srv/camavel/storage
    networks:
      - chaos_edge
      - chaos_internal

  web_green:
    <<: *app-common
    container_name: {project}-web_green
    stop_signal: SIGTERM
    stop_grace_period: 20s
    depends_on:
      postgres:
        condition: service_healthy
      migrate:
        condition: service_completed_successfully
    ports:
      - "127.0.0.1:{green_port}:8000"
    volumes:
      - app_storage:/srv/camavel/storage
    networks:
      - chaos_edge
      - chaos_internal

  caddy:
    image: caddy:2.11-alpine
    depends_on:
      web_blue:
        condition: service_started
      web_green:
        condition: service_started
    environment:
      CADDY_SITE_ADDRESS: localhost
      CADDY_TLS_CONFIG: internal
      CAMAVEL_UPSTREAMS: "web_blue:8000 web_green:8000"
    ports:
      - "127.0.0.1:{http_port}:80"
      - "127.0.0.1:{https_port}:443"
    volumes:
      - ./Caddyfile:/etc/caddy/Caddyfile:ro
      - public_assets:/srv/public:ro
    networks:
      - chaos_edge

volumes:
  app_storage:
  public_assets:

networks:
  chaos_edge:
    driver: bridge
    ipam:
      config:
        - subnet: {subnet}
  chaos_internal:
    driver: bridge
    internal: true
"""
    compose_file.write_text(compose_yaml, encoding="utf-8")

    def teardown() -> None:
        if not keep_stack:
            compose_down(compose_file, project)
            shutil.rmtree(tmp_dir, ignore_errors=True)

    def action() -> Dict[str, Any]:
        run_cmd(["docker", "compose", "-p", project, "-f", str(compose_file), "up", "-d"], timeout=180.0)
        wait_until(lambda: http_get_local(blue_port, "/readyz")[0] == 200, 30.0, 0.1, "web_blue /readyz 200")
        wait_until(lambda: http_get_local(green_port, "/readyz")[0] == 200, 30.0, 0.1, "web_green /readyz 200")
        wait_until(lambda: https_request_local(https_port, "GET", "/readyz")[0] == 200, 30.0, 0.1, "caddy /readyz 200")
        # Allow Caddy's 500ms active health check to mark both backends healthy
        time.sleep(1.2)

        stop_event = threading.Event()
        lock = threading.Lock()
        latencies_ms: List[float] = []
        total_requests = 0
        dropped_requests = 0
        non_2xx = 0

        def worker_loop() -> None:
            nonlocal total_requests, dropped_requests, non_2xx
            ctx = ssl._create_unverified_context()
            conn = LocalhostHTTPSConnection(https_port, timeout=5.0, context=ctx)
            try:
                while not stop_event.is_set():
                    t0 = time.monotonic()
                    try:
                        conn.request("GET", "/healthz", headers={"Host": "localhost", "Connection": "keep-alive"})
                        resp = conn.getresponse()
                        resp.read()
                        elapsed = (time.monotonic() - t0) * 1000.0
                        with lock:
                            total_requests += 1
                            latencies_ms.append(elapsed)
                            if not (200 <= resp.status < 300):
                                non_2xx += 1
                        if resp.will_close:
                            conn.close()
                            conn = LocalhostHTTPSConnection(https_port, timeout=5.0, context=ctx)
                    except Exception:
                        with lock:
                            total_requests += 1
                            dropped_requests += 1
                        try:
                            conn.close()
                        except Exception:
                            pass
                        conn = LocalhostHTTPSConnection(https_port, timeout=5.0, context=ctx)
            finally:
                try:
                    conn.close()
                except Exception:
                    pass

        threads = [threading.Thread(target=worker_loop, daemon=True) for _ in range(16)]
        for t in threads:
            t.start()

        def measure_readyz_503(port: int, container: str) -> Tuple[float, int]:
            t_sig = time.monotonic()
            run_cmd(["docker", "kill", "--signal=SIGTERM", container], check=True)
            readyz_ms = 9999.0
            deadline = time.monotonic() + 1.4
            while time.monotonic() < deadline:
                try:
                    st, body = http_get_local(port, "/readyz", timeout=0.5)
                    if st == 503:
                        parsed = json.loads(body)
                        if parsed.get("draining") is True or parsed.get("status") == "draining":
                            readyz_ms = (time.monotonic() - t_sig) * 1000.0
                            break
                except Exception:
                    pass
                time.sleep(0.005)
            rc = inspect_exit_code(container, timeout_s=20.0)
            return round(readyz_ms, 2), rc

        try:
            wait_until(lambda: total_requests >= 250, 15.0, 0.05, "warmup requests")
            blue_503_ms, blue_rc = measure_readyz_503(blue_port, f"{project}-web_blue")
            run_cmd(["docker", "start", f"{project}-web_blue"], check=True)
            wait_until(lambda: http_get_local(blue_port, "/readyz")[0] == 200, 20.0, 0.05, "web_blue restart ready")
            # Let Caddy's 500ms health check and 5s fail_duration clear cleanly
            time.sleep(5.6)
            green_503_ms, green_rc = measure_readyz_503(green_port, f"{project}-web_green")
            wait_until(lambda: total_requests >= 1000, 15.0, 0.05, "1000 total requests")
        finally:
            stop_event.set()
            for t in threads:
                t.join(timeout=5.0)

        metrics: Dict[str, Any] = {
            "totalRequests": total_requests,
            "droppedRequests": dropped_requests,
            "non2xxResponses": non_2xx,
            "p50LatencyMs": percentile(latencies_ms, 50.0),
            "p99LatencyMs": percentile(latencies_ms, 99.0),
            "blueReadyz503Ms": blue_503_ms,
            "greenReadyz503Ms": green_503_ms,
            "blueExitCode": blue_rc,
            "greenExitCode": green_rc,
        }
        metrics["ok"] = evaluate_rolling_drain(metrics)
        return metrics

    res, act_err, td_err = run_with_guaranteed_teardown(action, teardown)
    if act_err is not None:
        raise act_err
    if td_err is not None:
        raise td_err
    assert res is not None
    return res


def scenario_worker_sigkill(image: str, keep_stack: bool) -> Dict[str, Any]:
    project = f"camavel-chaos-worker-{os.getpid()}-{int(time.time())}"
    tmp_dir = Path(tempfile.mkdtemp(prefix=f"{project}_"))
    compose_file = tmp_dir / "compose.yaml"
    web_port = allocate_port()
    app_key = generate_app_key()
    pg_pw = "chaos_pg_pw_2026"
    pg_container = f"{project}-postgres"
    w1_container = f"{project}-worker_1"
    w2_container = f"{project}-worker_2"

    compose_yaml = f"""
x-app-common: &app-common
  image: {image}
  user: "10001:10001"
  read_only: true
  tmpfs:
    - /tmp:rw,noexec,nosuid,size=64m
  cap_drop:
    - ALL
  security_opt:
    - no-new-privileges:true
  environment:
    APP_ENV: production
    APP_NAME: CamavelChaos
    APP_URL: https://localhost
    APP_KEY: "{app_key}"
    HOST: 0.0.0.0
    PORT: "8000"
    APP_HOST: 0.0.0.0
    APP_PORT: "8000"
    DATABASE_URL: postgresql://camavel:{pg_pw}@postgres:5432/camavel
    DB_POOL_MAX_SIZE: "16"
    SESSION_DRIVER: database
    APP_SECURE_COOKIES: "true"
    SECURE_COOKIES: "true"
    TRUSTED_PROXIES: "127.0.0.1/32"
    CAMAVEL_ALLOW_LOCAL_HTTPS: "true"
    CAMAVEL_ENABLE_CHAOS_PROBES: "true"
    MAIL_DRIVER: capture
    CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION: "true"
    PUBLIC_DIR: /srv/camavel/public
    STORAGE_LOCAL_ROOT: /srv/camavel/storage/app
    MAIL_CAPTURE_DIR: /srv/camavel/storage/mail-capture
    CAMAVEL_APP_BIN: /usr/local/bin/camavel-web

services:
  postgres:
    image: postgres:16-bookworm
    container_name: {pg_container}
    environment:
      POSTGRES_USER: camavel
      POSTGRES_PASSWORD: {pg_pw}
      POSTGRES_DB: camavel
    networks:
      - chaos_internal
    healthcheck:
      test: ["CMD-SHELL", "pg_isready -U camavel -d camavel"]
      interval: 1s
      timeout: 2s
      retries: 20

  migrate:
    <<: *app-common
    restart: "no"
    depends_on:
      postgres:
        condition: service_healthy
    entrypoint: ["/bin/sh", "-ec"]
    command:
      - |
        /usr/local/bin/camavel config:check --env production --allow-chaos-probes
        /usr/local/bin/camavel migrate --lock-timeout-ms 30000
    networks:
      - chaos_internal

  web:
    <<: *app-common
    depends_on:
      postgres:
        condition: service_healthy
      migrate:
        condition: service_completed_successfully
    ports:
      - "127.0.0.1:{web_port}:8000"
    networks:
      - chaos_internal

  worker_1:
    <<: *app-common
    container_name: {w1_container}
    restart: "no"
    depends_on:
      postgres:
        condition: service_healthy
      migrate:
        condition: service_completed_successfully
    entrypoint: ["/usr/local/bin/camavel"]
    command: ["queue:work", "--queue", "chaos", "--concurrency", "1", "--lease-seconds", "4", "--poll-interval-ms", "250", "--worker-id", "worker-1"]
    networks:
      - chaos_internal

  worker_2:
    <<: *app-common
    container_name: {w2_container}
    restart: "no"
    depends_on:
      postgres:
        condition: service_healthy
      migrate:
        condition: service_completed_successfully
    entrypoint: ["/usr/local/bin/camavel"]
    command: ["queue:work", "--queue", "chaos", "--concurrency", "1", "--lease-seconds", "4", "--poll-interval-ms", "250", "--worker-id", "worker-2"]
    networks:
      - chaos_internal

networks:
  chaos_internal:
    driver: bridge
"""
    compose_file.write_text(compose_yaml, encoding="utf-8")

    def teardown() -> None:
        if not keep_stack:
            compose_down(compose_file, project)
            shutil.rmtree(tmp_dir, ignore_errors=True)

    def action() -> Dict[str, Any]:
        run_cmd(["docker", "compose", "-p", project, "-f", str(compose_file), "up", "-d"], timeout=180.0)
        wait_until(lambda: http_get_local(web_port, "/readyz")[0] == 200, 30.0, 0.1, "web /readyz 200")
        time.sleep(0.8)

        # Enqueue chaos lease probe job
        conn = http.client.HTTPConnection("127.0.0.1", web_port, timeout=5.0)
        try:
            payload = json.dumps({"firstAttemptHoldMs": 10000}).encode("utf-8")
            conn.request(
                "POST",
                "/_chaos/enqueue-lease-probe",
                body=payload,
                headers={"Host": "localhost", "Content-Type": "application/json", "Connection": "close"},
            )
            resp = conn.getresponse()
            body = resp.read().decode("utf-8")
            if resp.status != 201:
                raise RuntimeError(f"Expected 201 from /_chaos/enqueue-lease-probe, got {resp.status}: {body}")
            enq = json.loads(body)
        finally:
            conn.close()

        job_id = int(enq["jobId"])
        post_id = str(enq["postId"])

        owner_worker = ""

        def job_claimed() -> bool:
            nonlocal owner_worker
            out = psql_scalar(
                pg_container,
                "camavel",
                f"SELECT COALESCE(leased_by, '') || '|' || attempts FROM jobs WHERE id = {job_id};",
            )
            if "|" in out:
                who, att = out.split("|", 1)
                if who in {"worker-1", "worker-2"} and int(att) == 1:
                    owner_worker = who
                    return True
            return False

        wait_until(job_claimed, 10.0, 0.05, "worker to claim chaos lease probe")
        target_container = w1_container if owner_worker == "worker-1" else w2_container

        t_kill = time.monotonic()
        run_cmd(["docker", "kill", "--signal=SIGKILL", target_container], check=True)

        # Verify lease protection at +150ms post-SIGKILL
        time.sleep(0.15)
        lease_row = psql_scalar(
            pg_container,
            "camavel",
            f"SELECT attempts || '|' || CASE WHEN leased_until > now() THEN 't' ELSE 'f' END FROM jobs WHERE id = {job_id};",
        )
        lease_protected = lease_row == "1|t"

        # Wait for surviving worker to claim after lease expiry and publish post
        post_status = ""
        post_version = 0

        def recovered() -> bool:
            nonlocal post_status, post_version
            j_cnt = int(psql_scalar(pg_container, "camavel", f"SELECT count(*) FROM jobs WHERE id = {job_id};"))
            p_row = psql_scalar(
                pg_container,
                "camavel",
                f"SELECT status || '|' || version FROM posts WHERE id = '{post_id}'::uuid;",
            )
            if "|" in p_row:
                st, ver = p_row.split("|", 1)
                post_status = st
                post_version = int(ver)
            return j_cnt == 0 and post_status == "published"

        wait_until(recovered, 10.0, 0.1, "surviving worker recovery")
        recovery_ms = round((time.monotonic() - t_kill) * 1000.0, 2)

        rem_jobs = int(psql_scalar(pg_container, "camavel", "SELECT count(*) FROM jobs;"))
        failed_jobs = int(psql_scalar(pg_container, "camavel", "SELECT count(*) FROM failed_jobs;"))

        metrics: Dict[str, Any] = {
            "killedWorker": owner_worker,
            "LeaseProtectedBeforeExpiry": lease_protected,
            "recoveryLatencyMs": recovery_ms,
            "postStatus": post_status,
            "postVersion": post_version,
            "remainingJobs": rem_jobs,
            "failedJobs": failed_jobs,
        }
        metrics["ok"] = evaluate_worker_sigkill(metrics)
        return metrics

    res, act_err, td_err = run_with_guaranteed_teardown(action, teardown)
    if act_err is not None:
        raise act_err
    if td_err is not None:
        raise td_err
    assert res is not None
    return res


def scenario_migrate_race(image: str, keep_stack: bool) -> Dict[str, Any]:
    project = f"camavel-chaos-migrace-{os.getpid()}-{int(time.time())}"
    tmp_dir = Path(tempfile.mkdtemp(prefix=f"{project}_"))
    compose_file = tmp_dir / "compose.yaml"
    pg_pw = "chaos_pg_pw_2026"
    pg_container = f"{project}-postgres"
    db_name = "camavel_chaos_race"
    net_name = f"{project}_chaos_internal"

    compose_yaml = f"""
services:
  postgres:
    image: postgres:16-bookworm
    container_name: {pg_container}
    environment:
      POSTGRES_USER: camavel
      POSTGRES_PASSWORD: {pg_pw}
      POSTGRES_DB: {db_name}
    networks:
      - chaos_internal
    healthcheck:
      test: ["CMD-SHELL", "pg_isready -U camavel -d {db_name}"]
      interval: 1s
      timeout: 2s
      retries: 20

networks:
  chaos_internal:
    name: {net_name}
    driver: bridge
"""
    compose_file.write_text(compose_yaml, encoding="utf-8")

    def teardown() -> None:
        if not keep_stack:
            compose_down(compose_file, project)
            shutil.rmtree(tmp_dir, ignore_errors=True)

    def action() -> Dict[str, Any]:
        run_cmd(["docker", "compose", "-p", project, "-f", str(compose_file), "up", "-d"], timeout=120.0)
        wait_until(
            lambda: psql_scalar(pg_container, db_name, "SELECT 1;") == "1",
            25.0,
            0.2,
            "postgres database ready",
        )

        db_url = f"postgresql://camavel:{pg_pw}@postgres:5432/{db_name}"

        # Observer holds advisory lock 1819436652 for 1.5s while both migrators race
        observer = subprocess.Popen(
            [
                "docker",
                "exec",
                pg_container,
                "psql",
                "-U",
                "camavel",
                "-d",
                db_name,
                "-c",
                f"SELECT pg_advisory_lock({ADVISORY_LOCK_CLASS_ID}, hashtext('public')); "
                f"SELECT pg_sleep(1.5); "
                f"SELECT pg_advisory_unlock({ADVISORY_LOCK_CLASS_ID}, hashtext('public'));",
            ],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
        )

        wait_until(
            lambda: int(
                psql_scalar(
                    pg_container,
                    db_name,
                    f"SELECT count(*) FROM pg_locks WHERE locktype = 'advisory' AND classid = {ADVISORY_LOCK_CLASS_ID} AND granted;",
                )
            )
            >= 1,
            10.0,
            0.03,
            "observer advisory lock acquired",
        )

        barrier = threading.Barrier(2)

        def run_migrator() -> Tuple[int, Dict[str, Any]]:
            barrier.wait(timeout=10.0)
            proc = run_cmd(
                [
                    "docker",
                    "run",
                    "--rm",
                    "--network",
                    net_name,
                    "--entrypoint",
                    "/usr/local/bin/camavel",
                    image,
                    "migrate",
                    "--database-url",
                    db_url,
                    "--lock-timeout-ms",
                    "30000",
                    "--json",
                ],
                check=False,
                timeout=45.0,
            )
            parsed = json.loads(proc.stdout.strip()) if proc.stdout.strip() else {}
            return proc.returncode, parsed

        observed_contention = False
        stop_watch = threading.Event()

        def watch_locks() -> None:
            nonlocal observed_contention
            while not stop_watch.is_set() and not observed_contention:
                try:
                    # Confirm active advisory lock on classid 1819436652 in pg_locks
                    # while at least one contending migrator session is probing
                    # pg_try_advisory_lock (or blocked in pg_locks with NOT granted).
                    sql = (
                        "SELECT CASE WHEN EXISTS ("
                        f"  SELECT 1 FROM pg_locks WHERE locktype = 'advisory' AND classid = {ADVISORY_LOCK_CLASS_ID} AND granted"
                        ") AND ("
                        f"  EXISTS (SELECT 1 FROM pg_locks WHERE locktype = 'advisory' AND classid = {ADVISORY_LOCK_CLASS_ID} AND NOT granted)"
                        "  OR EXISTS ("
                        f"    SELECT 1 FROM pg_stat_activity WHERE datname = '{db_name}' AND pid <> pg_backend_pid()"
                        "      AND query LIKE '%pg_try_advisory_lock%'"
                        "  )"
                        ") THEN 1 ELSE 0 END;"
                    )
                    cnt = int(psql_scalar(pg_container, db_name, sql))
                    if cnt >= 1:
                        observed_contention = True
                        return
                except Exception:
                    pass
                time.sleep(0.03)

        watcher = threading.Thread(target=watch_locks, daemon=True)
        watcher.start()

        with concurrent.futures.ThreadPoolExecutor(max_workers=2) as pool:
            fut_a = pool.submit(run_migrator)
            fut_b = pool.submit(run_migrator)
            rc_a, json_a = fut_a.result(timeout=60.0)
            rc_b, json_b = fut_b.result(timeout=60.0)

        observer.wait(timeout=10.0)
        stop_watch.set()
        watcher.join(timeout=2.0)

        def extract_applied_count(payload: Dict[str, Any]) -> int:
            if not payload.get("ok"):
                return 0
            data = payload.get("data", {})
            if isinstance(data.get("appliedCount"), int):
                return int(data["appliedCount"])
            if isinstance(data.get("appliedVersions"), list):
                return len(data["appliedVersions"])
            return len(data.get("applied", []))

        applied_a = extract_applied_count(json_a)
        applied_b = extract_applied_count(json_b)
        total_applied = applied_a + applied_b

        ledger_rows = int(psql_scalar(pg_container, db_name, "SELECT count(*) FROM schema_migrations;"))

        drift_proc = run_cmd(
            [
                "docker",
                "run",
                "--rm",
                "--network",
                net_name,
                "--entrypoint",
                "/usr/local/bin/camavel",
                image,
                "migrate:check-drift",
                "--database-url",
                db_url,
                "--json",
            ],
            check=False,
            timeout=45.0,
        )
        drift_json = json.loads(drift_proc.stdout.strip()) if drift_proc.stdout.strip() else {}
        drift_ok = drift_proc.returncode == 0 and drift_json.get("ok") is True and ledger_rows == EXPECTED_MIGRATION_COUNT

        metrics: Dict[str, Any] = {
            "advisoryLockClassId": ADVISORY_LOCK_CLASS_ID,
            "observedContentionInPgLocks": observed_contention,
            "migratorAExitCode": rc_a,
            "migratorBExitCode": rc_b,
            "totalAppliedAcrossPair": total_applied,
            "schemaMigrationsCount": ledger_rows,
            "driftCheckOk": drift_ok,
        }
        metrics["ok"] = evaluate_migrate_race(metrics)
        return metrics

    res, act_err, td_err = run_with_guaranteed_teardown(action, teardown)
    if act_err is not None:
        raise act_err
    if td_err is not None:
        raise td_err
    assert res is not None
    return res


def register_session_cookie(https_port: int) -> str:
    """Register an authenticated starter session via /html/register and return Cookie header."""
    import re
    import urllib.parse

    ctx = ssl._create_unverified_context()
    conn = LocalhostHTTPSConnection(https_port, timeout=5.0, context=ctx)
    try:
        conn.request("GET", "/html/register", headers={"Host": "localhost", "Connection": "close"})
        resp = conn.getresponse()
        body = resp.read().decode("utf-8", errors="replace")
        cookies = [v.split(";", 1)[0] for k, v in resp.getheaders() if k.lower() == "set-cookie"]
    finally:
        conn.close()
    if resp.status != 200 or not cookies:
        raise RuntimeError(f"GET /html/register failed: status={resp.status} cookies={cookies}")
    m = re.search(r'name="_csrf"\s+value="([^"]+)"', body) or re.search(r'value="([^"]+)"\s+name="_csrf"', body)
    if not m:
        raise RuntimeError("Could not locate _csrf token in /html/register form")
    csrf = m.group(1)
    cookie_hdr = "; ".join(cookies)
    form = urllib.parse.urlencode(
        {
            "_csrf": csrf,
            "email": "chaos@example.com",
            "password": "ChaosPassword12345!",
            "password_confirmation": "ChaosPassword12345!",
        }
    ).encode("utf-8")
    conn = LocalhostHTTPSConnection(https_port, timeout=5.0, context=ctx)
    try:
        conn.request(
            "POST",
            "/html/register",
            body=form,
            headers={
                "Host": "localhost",
                "Origin": "https://localhost",
                "Cookie": cookie_hdr,
                "Content-Type": "application/x-www-form-urlencoded",
                "Connection": "close",
            },
        )
        resp = conn.getresponse()
        resp.read()
        new_cookies = [v.split(";", 1)[0] for k, v in resp.getheaders() if k.lower() == "set-cookie"]
    finally:
        conn.close()
    if resp.status not in (200, 302, 303):
        raise RuntimeError(f"POST /html/register failed: status={resp.status}")
    merged: Dict[str, str] = {}
    for c in cookies + new_cookies:
        if "=" in c:
            k, v = c.split("=", 1)
            merged[k.strip()] = v.strip()
    return "; ".join(f"{k}={v}" for k, v in merged.items())


def scenario_mid_query_cancel(image: str, keep_stack: bool) -> Dict[str, Any]:
    project = f"camavel-chaos-cancel-{os.getpid()}-{int(time.time())}"
    tmp_dir = Path(tempfile.mkdtemp(prefix=f"{project}_"))
    compose_file = tmp_dir / "compose.yaml"
    caddyfile_dst = tmp_dir / "Caddyfile"
    shutil.copy2(REPO_ROOT / "Caddyfile", caddyfile_dst)

    http_port = allocate_port()
    https_port = allocate_port()
    subnet = pick_isolated_subnet()
    app_key = generate_app_key()
    pg_pw = "chaos_pg_pw_2026"
    pg_container = f"{project}-postgres"

    compose_yaml = f"""
x-app-common: &app-common
  image: {image}
  user: "10001:10001"
  read_only: true
  tmpfs:
    - /tmp:rw,noexec,nosuid,size=64m
  cap_drop:
    - ALL
  security_opt:
    - no-new-privileges:true
  environment:
    APP_ENV: production
    APP_NAME: CamavelChaos
    APP_URL: https://localhost
    APP_KEY: "{app_key}"
    HOST: 0.0.0.0
    PORT: "8000"
    APP_HOST: 0.0.0.0
    APP_PORT: "8000"
    DATABASE_URL: postgresql://camavel:{pg_pw}@postgres:5432/camavel
    DB_POOL_MAX_SIZE: "8"
    SESSION_DRIVER: database
    APP_SECURE_COOKIES: "true"
    SECURE_COOKIES: "true"
    TRUSTED_PROXIES: "{subnet}"
    CAMAVEL_ALLOW_LOCAL_HTTPS: "true"
    CAMAVEL_ENABLE_CHAOS_PROBES: "true"
    MAIL_DRIVER: capture
    CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION: "true"
    PUBLIC_DIR: /srv/camavel/public
    STORAGE_LOCAL_ROOT: /srv/camavel/storage/app
    MAIL_CAPTURE_DIR: /srv/camavel/storage/mail-capture
    CAMAVEL_APP_BIN: /usr/local/bin/camavel-web

services:
  postgres:
    image: postgres:16-bookworm
    container_name: {pg_container}
    environment:
      POSTGRES_USER: camavel
      POSTGRES_PASSWORD: {pg_pw}
      POSTGRES_DB: camavel
    networks:
      - chaos_internal
    healthcheck:
      test: ["CMD-SHELL", "pg_isready -U camavel -d camavel"]
      interval: 1s
      timeout: 2s
      retries: 20

  migrate:
    <<: *app-common
    restart: "no"
    depends_on:
      postgres:
        condition: service_healthy
    entrypoint: ["/bin/sh", "-ec"]
    command:
      - |
        cp -a /srv/camavel/public/. /var/www/public/
        /usr/local/bin/camavel config:check --env production --allow-chaos-probes
        /usr/local/bin/camavel migrate --lock-timeout-ms 30000
    volumes:
      - public_assets:/var/www/public
      - app_storage:/srv/camavel/storage
    networks:
      - chaos_internal

  web:
    <<: *app-common
    depends_on:
      postgres:
        condition: service_healthy
      migrate:
        condition: service_completed_successfully
    volumes:
      - app_storage:/srv/camavel/storage
    networks:
      - chaos_edge
      - chaos_internal

  caddy:
    image: caddy:2.11-alpine
    depends_on:
      web:
        condition: service_started
    environment:
      CADDY_SITE_ADDRESS: localhost
      CADDY_TLS_CONFIG: internal
      CAMAVEL_UPSTREAMS: "web:8000"
    ports:
      - "127.0.0.1:{http_port}:80"
      - "127.0.0.1:{https_port}:443"
    volumes:
      - ./Caddyfile:/etc/caddy/Caddyfile:ro
      - public_assets:/srv/public:ro
    networks:
      - chaos_edge

volumes:
  app_storage:
  public_assets:

networks:
  chaos_edge:
    driver: bridge
    ipam:
      config:
        - subnet: {subnet}
  chaos_internal:
    driver: bridge
    internal: true
"""
    compose_file.write_text(compose_yaml, encoding="utf-8")

    def teardown() -> None:
        if not keep_stack:
            compose_down(compose_file, project)
            shutil.rmtree(tmp_dir, ignore_errors=True)

    def action() -> Dict[str, Any]:
        run_cmd(["docker", "compose", "-p", project, "-f", str(compose_file), "up", "-d"], timeout=180.0)
        wait_until(lambda: https_request_local(https_port, "GET", "/readyz")[0] == 200, 30.0, 0.1, "caddy /readyz 200")
        time.sleep(0.8)

        aborted = 0
        abort_lock = threading.Lock()
        barrier = threading.Barrier(8)

        def abort_slow_request() -> None:
            nonlocal aborted
            ctx = ssl._create_unverified_context()
            raw_sock = socket.create_connection(("127.0.0.1", https_port), timeout=5.0)
            tls_sock = ctx.wrap_socket(raw_sock, server_hostname="localhost")
            try:
                barrier.wait(timeout=10.0)
                req = b"GET /_chaos/pg-sleep?ms=3000 HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
                tls_sock.sendall(req)
                time.sleep(0.15)
                tls_sock.setsockopt(socket.SOL_SOCKET, socket.SO_LINGER, struct.pack("ii", 1, 0))
            finally:
                try:
                    tls_sock.close()
                except Exception:
                    pass
                with abort_lock:
                    aborted += 1

        threads = [threading.Thread(target=abort_slow_request) for _ in range(8)]
        for t in threads:
            t.start()
        for t in threads:
            t.join(timeout=10.0)

        # Wait up to 1.5s for PostgreSQL idle-in-transaction count to reach 0
        deadline = time.monotonic() + 1.5
        idle_in_tx = -1
        while time.monotonic() < deadline:
            idle_in_tx = int(
                psql_scalar(
                    pg_container,
                    "camavel",
                    "SELECT count(*) FROM pg_stat_activity WHERE datname = 'camavel' AND state = 'idle in transaction';",
                )
            )
            active_sleep = int(
                psql_scalar(
                    pg_container,
                    "camavel",
                    "SELECT count(*) FROM pg_stat_activity WHERE datname = 'camavel' AND query LIKE '%pg_sleep%' AND pid <> pg_backend_pid();",
                )
            )
            if idle_in_tx == 0 and active_sleep == 0:
                break
            time.sleep(0.1)

        readyz_status, _, _ = https_request_local(https_port, "GET", "/readyz", timeout=3.0)
        auth_cookie = register_session_cookie(https_port)

        def check_posts() -> int:
            st, _, _ = https_request_local(
                https_port,
                "GET",
                "/api/posts",
                headers={"Cookie": auth_cookie},
                timeout=5.0,
            )
            return st

        with concurrent.futures.ThreadPoolExecutor(max_workers=8) as pool:
            futs = [pool.submit(check_posts) for _ in range(16)]
            ok_count = sum(1 for f in futs if f.result(timeout=10.0) == 200)

        metrics: Dict[str, Any] = {
            "abortedClients": aborted,
            "idleInTransactionAfterMs": idle_in_tx,
            "postCancelRequestsOk": ok_count,
            "readyzStatus": readyz_status,
        }
        metrics["ok"] = evaluate_mid_query_cancel(metrics)
        return metrics

    res, act_err, td_err = run_with_guaranteed_teardown(action, teardown)
    if act_err is not None:
        raise act_err
    if td_err is not None:
        raise td_err
    assert res is not None
    return res


def run_selftest() -> int:
    # 1. Percentile calculations
    assert percentile([], 50.0) == 0.0
    assert percentile([12.345], 99.0) == 12.35
    assert percentile([10.0, 20.0, 30.0, 40.0, 50.0], 50.0) == 30.0
    assert percentile([50.0, 10.0, 40.0, 20.0, 30.0], 99.0) == 49.6

    # 2. Scenario verdict evaluators (positive and negative)
    good_drain = {
        "totalRequests": 1400,
        "droppedRequests": 0,
        "non2xxResponses": 0,
        "p50LatencyMs": 2.4,
        "p99LatencyMs": 14.8,
        "blueReadyz503Ms": 18.2,
        "greenReadyz503Ms": 15.7,
        "blueExitCode": 0,
        "greenExitCode": 0,
    }
    assert evaluate_rolling_drain(good_drain) is True
    assert evaluate_rolling_drain(dict(good_drain, droppedRequests=1)) is False
    assert evaluate_rolling_drain(dict(good_drain, blueReadyz503Ms=250.0)) is False

    good_worker = {
        "killedWorker": "worker-1",
        "LeaseProtectedBeforeExpiry": True,
        "recoveryLatencyMs": 4120.5,
        "postStatus": "published",
        "postVersion": 2,
        "remainingJobs": 0,
        "failedJobs": 0,
    }
    assert evaluate_worker_sigkill(good_worker) is True
    assert evaluate_worker_sigkill(dict(good_worker, postVersion=3)) is False
    assert evaluate_worker_sigkill(dict(good_worker, LeaseProtectedBeforeExpiry=False)) is False

    good_race = {
        "advisoryLockClassId": ADVISORY_LOCK_CLASS_ID,
        "observedContentionInPgLocks": True,
        "migratorAExitCode": 0,
        "migratorBExitCode": 0,
        "totalAppliedAcrossPair": EXPECTED_MIGRATION_COUNT,
        "driftCheckOk": True,
    }
    assert evaluate_migrate_race(good_race) is True
    assert evaluate_migrate_race(dict(good_race, observedContentionInPgLocks=False)) is False

    good_cancel = {
        "abortedClients": 8,
        "idleInTransactionAfterMs": 0,
        "postCancelRequestsOk": 16,
        "readyzStatus": 200,
    }
    assert evaluate_mid_query_cancel(good_cancel) is True
    assert evaluate_mid_query_cancel(dict(good_cancel, idleInTransactionAfterMs=1)) is False

    # 3. JSON schemaVersion 1 envelope serialization
    report = build_report(
        "camavel-app:release",
        {
            "rolling-drain": dict(good_drain, ok=True),
            "worker-sigkill": dict(good_worker, ok=True),
            "migrate-race": dict(good_race, ok=True),
            "mid-query-cancel": dict(good_cancel, ok=True),
        },
    )
    encoded = json.dumps(report, sort_keys=False)
    decoded = json.loads(encoded)
    assert decoded["schemaVersion"] == 1
    assert decoded["ok"] is True
    assert set(decoded["scenarios"].keys()) == set(ALL_SCENARIOS)

    # 4. Teardown hook execution on both normal and raising scenarios
    teardown_ran = {"count": 0}

    def boom() -> Dict[str, Any]:
        raise RuntimeError("injected drill failure")

    def td_ok() -> None:
        teardown_ran["count"] += 1

    res, act_err, td_err = run_with_guaranteed_teardown(boom, td_ok)
    assert res is None and isinstance(act_err, RuntimeError) and td_err is None
    assert teardown_ran["count"] == 1

    def td_fail() -> None:
        teardown_ran["count"] += 1
        raise OSError("cleanup failure")

    res2, act_err2, td_err2 = run_with_guaranteed_teardown(boom, td_fail)
    assert res2 is None and isinstance(act_err2, RuntimeError) and isinstance(td_err2, OSError)
    assert teardown_ran["count"] == 2

    print("chaos-drill.py selftest: PASS (percentiles, 4 scenario evaluators, schemaVersion=1, teardown hooks)")
    return 0


def main() -> int:
    parser = argparse.ArgumentParser(description="Camavel container chaos and cutover drill suite")
    parser.add_argument("--selftest", action="store_true", help="Run offline selftest without Docker")
    parser.add_argument(
        "--scenario",
        choices=("all",) + ALL_SCENARIOS,
        default="all",
        help="Scenario to run (default: all)",
    )
    parser.add_argument("--image", default="camavel-app:release", help="Container image tag to test")
    parser.add_argument("--skip-build", action="store_true", help="Skip docker build before running drills")
    parser.add_argument("--keep-stack", action="store_true", help="Keep ephemeral Compose stacks after exit")
    parser.add_argument("--out", type=Path, default=None, help="Optional file path to write JSON report")
    parser.add_argument("--json", action="store_true", help="Emit JSON report on stdout")
    args = parser.parse_args()

    if args.selftest:
        return run_selftest()

    if not args.skip_build:
        run_cmd(["docker", "build", "-t", args.image, "."], cwd=REPO_ROOT, timeout=900.0)

    selected = list(ALL_SCENARIOS) if args.scenario == "all" else [args.scenario]
    runners: Dict[str, Callable[[str, bool], Dict[str, Any]]] = {
        "rolling-drain": scenario_rolling_drain,
        "worker-sigkill": scenario_worker_sigkill,
        "migrate-race": scenario_migrate_race,
        "mid-query-cancel": scenario_mid_query_cancel,
    }

    results: Dict[str, Dict[str, Any]] = {}
    for name in selected:
        try:
            results[name] = runners[name](args.image, args.keep_stack)
        except Exception as exc:
            results[name] = {"ok": False, "error": str(exc)}

    report = build_report(args.image, results)
    serialized = json.dumps(report, indent=2)

    if args.out is not None:
        args.out.parent.mkdir(parents=True, exist_ok=True)
        args.out.write_text(serialized + "\n", encoding="utf-8")

    if args.json:
        print(serialized)
    else:
        for name, data in results.items():
            status = "PASS" if data.get("ok") else "FAIL"
            print(f"[{status}] {name}: {json.dumps(data)}")
        print("RESULT: PASS" if report["ok"] else "RESULT: FAIL")

    return 0 if report["ok"] else 1


if __name__ == "__main__":
    sys.exit(main())
