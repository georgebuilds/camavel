#!/usr/bin/env python3
"""Automated two-tier SPDX license and forbidden-package audit for Camavel.

Usage:
  python3 scripts/audit-licenses.py --selftest
  python3 scripts/audit-licenses.py --mode minimum --package camavel_cli --dune-dir . --json
  python3 scripts/audit-licenses.py --mode minimum --lockfile camavel.opam.locked --dune-dir .
  python3 scripts/audit-licenses.py --mode s3-overlay --package camavel_driver_s3 \
      --dune-dir drivers/s3 --workspace dune-workspace.s3 --json
  python3 scripts/audit-licenses.py --mode smtp-overlay --package camavel_driver_smtp \
      --dune-dir drivers/smtp --workspace dune-workspace.drivers --json
  python3 scripts/audit-licenses.py --mode drivers-overlay \
      --dune-dir drivers --workspace dune-workspace.drivers --json
"""

from __future__ import annotations

import argparse
import json
import os
import re
import subprocess
import sys
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Dict, List, Optional, Set, Tuple

ALLOWED_SPDX_ATOMS_LOWER: Set[str] = {
    s.lower()
    for s in {
        "MIT",
        "ISC",
        "BSD-2-Clause",
        "BSD-3-Clause",
        "0BSD",
        "Apache-2.0",
        "CC0-1.0",
        "CC0-1.0+",
        "Unlicense",
        "Zlib",
        "BSL-1.0",
        "LGPL-2.0-only WITH OCaml-LGPL-linking-exception",
        "LGPL-2.0-or-later WITH OCaml-LGPL-linking-exception",
        "LGPL-2.1-only WITH OCaml-LGPL-linking-exception",
        "LGPL-2.1-or-later WITH OCaml-LGPL-linking-exception",
        "LGPL-3.0-only WITH LGPL-3.0-linking-exception",
        "LGPL-3.0-or-later WITH LGPL-3.0-linking-exception",
        "LGPL-3.0-only WITH OCaml-LGPL-linking-exception",
        "LGPL-3.0-or-later WITH OCaml-LGPL-linking-exception",
    }
}

VERIFIED_COMPILER_BASE_MARKERS: Set[str] = {
    "base-bigarray",
    "base-bytes",
    "base-domains",
    "base-effects",
    "base-nnp",
    "base-threads",
    "base-unix",
    "seq",
}

VERIFIED_DB_PROBE_LICENSES: Dict[str, Set[str]] = {
    "conf-sqlite3": {"blessing", "MIT", "ISC"},
    "conf-postgresql": {"PostgreSQL", "blessing", "MIT", "ISC"},
}

WORKSPACE_MINIMUM_PACKAGES: Set[str] = {
    "camavel",
    "camavel_shared",
    "camavel_db",
    "camavel_migrations",
    "camavel_http",
    "camavel_html",
    "camavel_inertia",
    "camavel_test",
    "camavel_cli",
}

WORKSPACE_OVERLAY_PACKAGES: Set[str] = {
    "camavel_driver_s3",
    "camavel_driver_smtp",
    "camavel_driver_redis",
    "camavel_driver_oauth",
    "camavel_driver_tls",
}

OVERLAY_MODES: Set[str] = {
    "s3-overlay",
    "smtp-overlay",
    "redis-overlay",
    "oauth-overlay",
    "tls-overlay",
    "drivers-overlay",
}

# Packages strictly forbidden inside Tier 1 runtime closure.
FORBIDDEN_RUNTIME_MINIMUM: Set[str] = {
    "dream",
    "dream-html",
    "dream-pure",
    "pure-html",
    "lwt",
    "lwt_ppx",
    "lwt_react",
    "caqti-lwt",
    "ppx_rapper",
    "petrol",
    "omigrate",
    "ssl",
    "eio-ssl",
    "piaf",
    "mirage-crypto-rng-eio",
}

# S3 SDKs and isolated S3 driver packages forbidden inside the minimum starter plan.
FORBIDDEN_S3_MINIMUM: Set[str] = {
    "aws",
    "aws-s3",
    "aws-s3-lwt",
    "aws-s3-async",
    "aws-s3-eio",
    "aws-eio",
    "awskit-s3-eio",
    "awsm",
    "awsm-s3",
    "ocaml-s3",
    "camavel_driver_s3",
}

# SMTP libraries and isolated SMTP driver package forbidden inside the minimum starter plan.
FORBIDDEN_SMTP_MINIMUM: Set[str] = {
    "camavel_driver_smtp",
    "colombe",
    "mrmime",
    "sendmail",
    "sendmail-lwt",
    "letters",
}

# Redis/Valkey libraries and isolated Redis driver package forbidden inside the minimum starter plan.
FORBIDDEN_REDIS_MINIMUM: Set[str] = {
    "camavel_driver_redis",
    "redis",
    "redis-lwt",
    "redis-sync",
    "redis-eio",
}

# OAuth2/OIDC/JWT libraries and optional OAuth packages forbidden inside the minimum starter plan.
FORBIDDEN_OAUTH_MINIMUM: Set[str] = {
    "camavel_driver_oauth",
    "camavel_socialite",
    "oidc",
    "oidc-client",
    "jose",
    "jwto",
}

# Optional personal-access-token package forbidden inside the minimum starter plan.
FORBIDDEN_SANCTUM_MINIMUM: Set[str] = {
    "camavel_sanctum",
}

# Optional Stripe billing package forbidden inside the minimum starter plan.
FORBIDDEN_FACTURE_MINIMUM: Set[str] = {
    "camavel_facture",
}

# Pure-OCaml TLS/X.509 packages and isolated TLS driver package forbidden inside the minimum starter plan.
# OpenSSL bindings (ssl, eio-ssl) remain unconditionally forbidden in FORBIDDEN_RUNTIME_MINIMUM.
# Note: x509 is pulled transitively in opam metadata by caqti 3.1.0, so x509 is enforced strictly
# against Dune linked libraries (Tier-1-Dune), while tls, tls-eio, ca-certs, and camavel_driver_tls
# are forbidden in both Tier-1 opam runtime closure and Tier-1-Dune linked libraries.
FORBIDDEN_TLS_MINIMUM: Set[str] = {
    "tls",
    "tls-eio",
    "ca-certs",
    "camavel_driver_tls",
}

FORBIDDEN_TLS_LINKED_MINIMUM: Set[str] = FORBIDDEN_TLS_MINIMUM | {"x509"}

# Optional pure-OCaml TLS depopts permitted strictly in the standalone
# camavel-facture operator CLI executable (packages/camavel_facture/bin) via
# Dune (select ...); forbidden everywhere else in minimum mode (including
# camavel, camavel_cli, starter, and the camavel_facture server library).
OPTIONAL_FACTURE_CLI_TLS_PACKAGES: Set[str] = {
    "tls",
    "tls-eio",
    "ca-certs",
    "domain-name",
    "ipaddr",
}

# Build-watcher RPC libraries permitted strictly in camavel_cli (and CLI tests),
# never in framework runtime libraries or production starter executables.
DEV_RPC_PACKAGES: Set[str] = {
    "dune-rpc",
    "csexp",
}

SERVER_RUNTIME_SOURCE_PREFIXES: Tuple[str, ...] = (
    "packages/camavel_shared",
    "packages/camavel_db",
    "packages/camavel_migrations",
    "packages/camavel_http",
    "packages/camavel_html",
    "packages/camavel_inertia",
    "packages/camavel_socialite",
    "packages/camavel_sanctum",
    "packages/camavel_facture",
    "packages/camavel",
    "starter/",
    "starter-melange/bin",
    "starter-react/",
)

# Melange and React frontend packages permitted strictly in (modes melange) / melange.emit
# browser targets, never in native/bytecode server packages or executables.
MELANGE_FRONTEND_ONLY_PACKAGES: Set[str] = {
    "melange",
    "reason-react",
    "reason-react-ppx",
    "mlx",
}

MELANGE_FRONTEND_SOURCE_PREFIXES: Tuple[str, ...] = (
    "packages/camavel_inertia_melange",
    "starter-melange/frontend",
    "frontend",
)

SERVER_ZERO_PPX_DIRS: Tuple[str, ...] = (
    "packages/camavel_shared",
    "packages/camavel_db",
    "packages/camavel_migrations",
    "packages/camavel_http",
    "packages/camavel_html",
    "packages/camavel_inertia",
    "packages/camavel_socialite",
    "packages/camavel_sanctum",
    "packages/camavel_facture",
    "packages/camavel",
    "packages/camavel_test",
    "packages/camavel_cli",
    "starter-react/bin",
)

# Explicit, audited non-linked build-time and with-dev-setup tools permitted in
# Tier 2 ONLY when proven absent from dune describe external-lib-deps.
NON_LINKED_TOOL_ALLOWLIST: Dict[str, str] = {
    "melange": "Build-time OCaml-to-JS compiler (LGPL-2.1-or-later); not linked into native server.",
    "mlx": "Build-time JSX dialect preprocessor for Melange frontend stanzas; not linked into native server.",
    "ocamlmerlin-mlx": "Editor-only Merlin reader for mlx; not linked into native server.",
    "menhir": "Build-time parser generator for melange (GPL-2.0-only); not linked into binaries.",
    "menhirLib": "Build-time parser library for menhir/melange; not linked into server binaries.",
    "menhirSdk": "Build-time parser SDK for menhir/melange; not linked into server binaries.",
    "menhirCST": "Build-time parser CST library for menhir/melange; not linked into server binaries.",
    "menhirGLR": "Build-time parser library for menhir/melange; not linked into server binaries.",
    "conf-pkg-config": "Build-time OS pkg-config probe (GPL-1.0/2.0-or-later); zero installed files.",
    "conf-gmp": "Build-time OS GMP header probe (GPL-1.0-or-later metadata); zero installed files.",
    "conf-gmp-powm-sec": "Build-time OS GMP sec probe (GPL-1.0-or-later metadata); zero installed files.",
    "conf-autoconf": "Build-time OS autoconf probe (GPL-3.0-or-later WITH Autoconf-exception); not linked into binaries.",
    "conf-g++": "Build-time OS C++ compiler probe; not linked into server binaries.",
    "conf-gcc": "Build-time OS C compiler probe; not linked into server binaries.",
    "conf-libffi": "Build-time OS libffi probe; MIT system library.",
    "dune-compiledb": "Build-time compile_commands.json CLI generator for C-stub builds; installs zero library archives.",
    "utop": "Dev-only interactive REPL (with-dev-setup); not linked into runtime executables.",
    "lwt": "Dev-only transitive dependency of utop; strictly forbidden in Tier 1.",
    "lwt_react": "Dev-only transitive dependency of utop; strictly forbidden in Tier 1.",
    "lambda-term": "Dev-only terminal UI library for utop; not linked into runtime executables.",
    "zed": "Dev-only Unicode text library for utop; not linked into runtime executables.",
    "react": "Dev-only FRP dependency of utop; not linked into runtime executables.",
}


@dataclass(frozen=True)
class PackageRecord:
    name: str
    version: str
    license_raw: str


@dataclass(frozen=True)
class AuditFinding:
    severity: str  # "FAIL" or "INFO"
    tier: str
    package: str
    version: str
    license_raw: str
    reason: str


@dataclass(frozen=True)
class DuneStanzaDeps:
    kind: str
    names: Tuple[str, ...]
    extensions: Tuple[str, ...]
    package: Optional[str]
    source_dir: str
    external_deps: Tuple[str, ...]
    internal_deps: Tuple[str, ...]


def split_spdx_atoms(raw: str) -> List[str]:
    """Split compound opam license strings into normalized SPDX atoms."""
    cleaned = raw.strip()
    if not cleaned:
        return []
    quoted = re.findall(r'"([^"]+)"', cleaned)
    parts = quoted if quoted else [cleaned]
    atoms: List[str] = []
    for part in parts:
        subparts = re.split(r"\s+(?:AND|OR)\s+", part.strip())
        for item in subparts:
            token = item.strip().strip("()")
            if token:
                atoms.append(token)
    return atoms


def is_spdx_allowed(pkg_name: str, pkg_version: str, license_raw: str) -> Tuple[bool, str]:
    if pkg_name in VERIFIED_COMPILER_BASE_MARKERS and pkg_version == "base":
        return True, "OCaml compiler built-in base virtual marker"
    atoms = split_spdx_atoms(license_raw)
    if not atoms:
        return False, "Missing or empty SPDX license metadata"
    if pkg_name in VERIFIED_DB_PROBE_LICENSES:
        if all(
            a in VERIFIED_DB_PROBE_LICENSES[pkg_name] or a.lower() in ALLOWED_SPDX_ATOMS_LOWER
            for a in atoms
        ):
            return True, "Verified database system-probe license"
    disallowed: List[str] = []
    for atom in atoms:
        if atom.lower() in ALLOWED_SPDX_ATOMS_LOWER:
            continue
        upper = atom.upper()
        if "AGPL" in upper:
            return False, f"Forbidden AGPL license: {atom}"
        if re.match(r"^GPL\b", upper) or re.match(r"^GPL-", upper):
            return False, f"Forbidden GPL license: {atom}"
        if "LGPL" in upper and "LINKING-EXCEPTION" not in upper:
            return False, f"Bare LGPL without verified linking exception: {atom}"
        disallowed.append(atom)
    if disallowed:
        return False, f"Unapproved SPDX license atom(s): {', '.join(disallowed)}"
    return True, "Allowed SPDX license"


def _dune_file_is_melange_only(dune_file: Path) -> bool:
    if not dune_file.exists() or not dune_file.is_file():
        return False
    try:
        parsed = _parse_sexp(dune_file.read_text(encoding="utf-8"))
    except Exception:
        return False
    saw_stanza = False
    for node in parsed:
        if not isinstance(node, list) or not node:
            continue
        head = node[0]
        if head == "melange.emit":
            saw_stanza = True
            continue
        if head in {"library", "executable", "executables", "test", "tests"}:
            saw_stanza = True
            modes_found = None
            for field in node[1:]:
                if isinstance(field, list) and field and field[0] == "modes":
                    modes_found = [m for m in field[1:] if isinstance(m, str)]
            if modes_found != ["melange"]:
                return False
    return saw_stanza


def _is_melange_frontend_stanza(stanza: DuneStanzaDeps, dune_dir: Optional[Path] = None) -> bool:
    if stanza.kind == "melange.emit":
        return True
    src = stanza.source_dir.rstrip("/")
    for prefix in MELANGE_FRONTEND_SOURCE_PREFIXES:
        norm_p = prefix.rstrip("/")
        if src == norm_p or src.startswith(norm_p + "/"):
            return True
    if dune_dir is not None and src:
        if _dune_file_is_melange_only(dune_dir / src / "dune"):
            return True
    return False


def _sexp_contains_preprocess(node: Any) -> bool:
    if isinstance(node, list):
        if node and node[0] == "preprocess":
            return True
        return any(_sexp_contains_preprocess(child) for child in node)
    return False


def audit_server_zero_ppx(dune_dir: Path) -> List[AuditFinding]:
    """Ensure zero (preprocess ...) PPX stanzas exist across server packages/camavel*."""
    findings: List[AuditFinding] = []
    for rel_pkg_dir in SERVER_ZERO_PPX_DIRS:
        pkg_dir = dune_dir / rel_pkg_dir
        if not pkg_dir.exists() or not pkg_dir.is_dir():
            continue
        pkg_name = Path(rel_pkg_dir).name
        for dune_file in sorted(pkg_dir.rglob("dune")):
            if "_build" in dune_file.parts:
                continue
            try:
                text = dune_file.read_text(encoding="utf-8")
            except OSError:
                continue
            parsed = _parse_sexp(text)
            if any(_sexp_contains_preprocess(node) for node in parsed):
                rel = str(dune_file.relative_to(dune_dir))
                findings.append(
                    AuditFinding(
                        "FAIL",
                        "Server-PPX-Forbidden",
                        pkg_name,
                        "0.1.0",
                        '"MIT"',
                        f"Forbidden (preprocess ...) PPX stanza found in server dune file '{rel}'.",
                    )
                )
    return findings


def _is_server_runtime_stanza(
    stanza: DuneStanzaDeps, forbid_targets: Set[str], dune_dir: Optional[Path] = None
) -> bool:
    if _is_melange_frontend_stanza(stanza, dune_dir):
        return False
    src = stanza.source_dir.rstrip("/")
    if src == "packages/camavel_cli" or src.startswith("packages/camavel_cli/"):
        return False
    if src == "packages/camavel_test" or src.startswith("packages/camavel_test/"):
        return False
    for target in forbid_targets:
        norm = target.rstrip("/")
        if src == norm:
            return True
        for name in stanza.names:
            if f"{src}/{name}" == norm:
                return True
            for ext in stanza.extensions:
                if f"{src}/{name}{ext}" == norm:
                    return True
    for prefix in SERVER_RUNTIME_SOURCE_PREFIXES:
        norm_p = prefix.rstrip("/")
        if src == norm_p or src.startswith(norm_p + "/"):
            return True
    return False


def _compute_stanza_transitive_external_libs(
    stanzas: List[DuneStanzaDeps],
) -> Dict[int, Set[str]]:
    libs_by_name: Dict[str, int] = {}
    for idx, st in enumerate(stanzas):
        if st.kind == "library":
            for n in st.names:
                libs_by_name[n] = idx

    resolved: Dict[int, Set[str]] = {}
    for idx, st in enumerate(stanzas):
        ext: Set[str] = set(st.external_deps)
        visited: Set[int] = {idx}
        stack: List[str] = list(st.internal_deps)
        while stack:
            dep_name = stack.pop()
            dep_idx = libs_by_name.get(dep_name)
            if dep_idx is None or dep_idx in visited:
                continue
            visited.add(dep_idx)
            dep_st = stanzas[dep_idx]
            ext.update(dep_st.external_deps)
            stack.extend(dep_st.internal_deps)
        resolved[idx] = ext
    return resolved


def _is_optional_facture_cli_stanza(stanza: DuneStanzaDeps) -> bool:
    src = stanza.source_dir.replace("\\", "/").strip("/")
    return stanza.package == "camavel_facture" and src == "packages/camavel_facture/bin"


def audit_packages(
    all_packages: Dict[str, PackageRecord],
    runtime_closure: Set[str],
    linked_libs: Set[str],
    mode: str,
    stanzas: Optional[List[DuneStanzaDeps]] = None,
    forbid_dev_rpc_targets: Optional[List[str]] = None,
    melange_frontend_libs: Optional[Set[str]] = None,
    optional_cli_libs: Optional[Set[str]] = None,
    dune_dir: Optional[Path] = None,
) -> List[AuditFinding]:
    findings: List[AuditFinding] = []
    forbidden_tier1 = set(FORBIDDEN_RUNTIME_MINIMUM)
    forbidden_linked = set(FORBIDDEN_RUNTIME_MINIMUM)
    if mode == "minimum":
        overlay_minimum_forbidden = (
            FORBIDDEN_S3_MINIMUM
            | FORBIDDEN_SMTP_MINIMUM
            | FORBIDDEN_REDIS_MINIMUM
            | FORBIDDEN_OAUTH_MINIMUM
            | FORBIDDEN_SANCTUM_MINIMUM
            | FORBIDDEN_FACTURE_MINIMUM
            | FORBIDDEN_TLS_MINIMUM
        )
        forbidden_tier1 |= overlay_minimum_forbidden
        forbidden_linked |= overlay_minimum_forbidden | FORBIDDEN_TLS_LINKED_MINIMUM

    # 1. Cross-check that no Tier 2 dev-only tool or forbidden library leaked into native Dune linking.
    for lib in sorted(linked_libs):
        root_pkg = lib.split(".")[0]
        if root_pkg in forbidden_linked:
            rec = all_packages.get(root_pkg, PackageRecord(root_pkg, "unknown", ""))
            findings.append(
                AuditFinding(
                    "FAIL",
                    "Tier-1-Dune",
                    root_pkg,
                    rec.version,
                    rec.license_raw,
                    f"Forbidden package '{root_pkg}' (library '{lib}') is linked by Dune targets.",
                )
            )
        if root_pkg in NON_LINKED_TOOL_ALLOWLIST or root_pkg in MELANGE_FRONTEND_ONLY_PACKAGES:
            rec = all_packages.get(root_pkg, PackageRecord(root_pkg, "unknown", ""))
            findings.append(
                AuditFinding(
                    "FAIL",
                    "Tier-2-Leak",
                    root_pkg,
                    rec.version,
                    rec.license_raw,
                    f"Non-linked build/dev or Melange frontend tool '{root_pkg}' leaked into native Dune linked library '{lib}'.",
                )
            )

    # 1b. Audit libraries used exclusively in Melange frontend stanzas against SPDX allowlist.
    for lib in sorted(melange_frontend_libs or set()):
        root_pkg = lib.split(".")[0]
        if root_pkg in forbidden_tier1:
            rec = all_packages.get(root_pkg, PackageRecord(root_pkg, "unknown", ""))
            findings.append(
                AuditFinding(
                    "FAIL",
                    "Melange-Frontend",
                    root_pkg,
                    rec.version,
                    rec.license_raw,
                    f"Forbidden package '{root_pkg}' (library '{lib}') referenced in Melange frontend stanza.",
                )
            )
            continue
        if root_pkg == "melange":
            continue
        rec = all_packages.get(root_pkg)
        if rec is not None:
            ok, reason = is_spdx_allowed(rec.name, rec.version, rec.license_raw)
            if not ok:
                findings.append(
                    AuditFinding(
                        "FAIL",
                        "Melange-Frontend",
                        rec.name,
                        rec.version,
                        rec.license_raw,
                        f"Unapproved license in Melange frontend library '{lib}': {reason}",
                    )
                )

    # 1c. Audit optional camavel_facture CLI depopts against forbidden runtime and SPDX allowlist.
    for lib in sorted(optional_cli_libs or set()):
        root_pkg = lib.split(".")[0]
        if root_pkg in FORBIDDEN_RUNTIME_MINIMUM:
            rec = all_packages.get(root_pkg, PackageRecord(root_pkg, "unknown", ""))
            findings.append(
                AuditFinding(
                    "FAIL",
                    "Optional-CLI-Depopt",
                    root_pkg,
                    rec.version,
                    rec.license_raw,
                    f"Forbidden package '{root_pkg}' (library '{lib}') referenced in optional CLI stanza.",
                )
            )
            continue
        if root_pkg in NON_LINKED_TOOL_ALLOWLIST or root_pkg in MELANGE_FRONTEND_ONLY_PACKAGES:
            rec = all_packages.get(root_pkg, PackageRecord(root_pkg, "unknown", ""))
            findings.append(
                AuditFinding(
                    "FAIL",
                    "Tier-2-Leak",
                    root_pkg,
                    rec.version,
                    rec.license_raw,
                    f"Non-linked build/dev or Melange frontend tool '{root_pkg}' leaked into optional CLI library '{lib}'.",
                )
            )
            continue
        rec = all_packages.get(root_pkg)
        if rec is not None:
            ok, reason = is_spdx_allowed(rec.name, rec.version, rec.license_raw)
            if not ok:
                findings.append(
                    AuditFinding(
                        "FAIL",
                        "Optional-CLI-Depopt",
                        rec.name,
                        rec.version,
                        rec.license_raw,
                        f"Unapproved license in optional CLI library '{lib}': {reason}",
                    )
                )

    # 2. Enforce stanza-level dev-RPC and Melange/PPX isolation in native server stanzas.
    if stanzas:
        forbid_set = set(forbid_dev_rpc_targets or ["starter/bin/main.exe"])
        transitive_ext = _compute_stanza_transitive_external_libs(stanzas)
        reported_rpc: Set[Tuple[str, str]] = set()
        reported_melange_leak: Set[Tuple[str, str]] = set()
        for idx, st in enumerate(stanzas):
            if _is_melange_frontend_stanza(st, dune_dir):
                continue
            is_server = _is_server_runtime_stanza(st, forbid_set, dune_dir)
            for lib in sorted(transitive_ext.get(idx, set())):
                root_pkg = lib.split(".")[0]
                if is_server and root_pkg in DEV_RPC_PACKAGES:
                    key = (st.source_dir, root_pkg)
                    if key not in reported_rpc:
                        reported_rpc.add(key)
                        rec = all_packages.get(root_pkg, PackageRecord(root_pkg, "unknown", ""))
                        findings.append(
                            AuditFinding(
                                "FAIL",
                                "Dev-RPC-Leak",
                                root_pkg,
                                rec.version,
                                rec.license_raw,
                                f"CLI-only library '{lib}' leaked into server runtime stanza '{st.source_dir}' ({','.join(st.names)}).",
                            )
                        )
                if root_pkg in MELANGE_FRONTEND_ONLY_PACKAGES:
                    key = (st.source_dir, root_pkg)
                    if key not in reported_melange_leak:
                        reported_melange_leak.add(key)
                        rec = all_packages.get(root_pkg, PackageRecord(root_pkg, "unknown", ""))
                        findings.append(
                            AuditFinding(
                                "FAIL",
                                "Tier-2-Leak",
                                root_pkg,
                                rec.version,
                                rec.license_raw,
                                f"Melange frontend library '{lib}' leaked into native stanza '{st.source_dir}' ({','.join(st.names)}).",
                            )
                        )

    # 2b. Verify zero (preprocess ...) PPX stanzas across server packages/camavel*.
    if dune_dir is not None and mode == "minimum":
        findings.extend(audit_server_zero_ppx(dune_dir))

    # 3. Audit Tier 1 (strict runtime and test transitive closure).
    for name in sorted(runtime_closure):
        rec = all_packages.get(name)
        if rec is None:
            continue
        if name in forbidden_tier1:
            findings.append(
                AuditFinding(
                    "FAIL",
                    "Tier-1",
                    rec.name,
                    rec.version,
                    rec.license_raw,
                    f"Forbidden package '{name}' present in Tier 1 closure (mode={mode}).",
                )
            )
            continue
        if name in NON_LINKED_TOOL_ALLOWLIST and name not in {"lwt", "lwt_react", "utop", "melange"}:
            findings.append(
                AuditFinding(
                    "INFO",
                    "Tier-2-BuildProbe",
                    rec.name,
                    rec.version,
                    rec.license_raw,
                    NON_LINKED_TOOL_ALLOWLIST[name],
                )
            )
            continue
        ok, reason = is_spdx_allowed(rec.name, rec.version, rec.license_raw)
        if not ok:
            findings.append(
                AuditFinding("FAIL", "Tier-1", rec.name, rec.version, rec.license_raw, reason)
            )

    # 4. Audit Tier 2 (remaining switch packages outside Tier 1).
    for name in sorted(set(all_packages.keys()) - runtime_closure):
        rec = all_packages[name]
        if name in NON_LINKED_TOOL_ALLOWLIST:
            findings.append(
                AuditFinding(
                    "INFO",
                    "Tier-2-Audited",
                    rec.name,
                    rec.version,
                    rec.license_raw,
                    NON_LINKED_TOOL_ALLOWLIST[name],
                )
            )
            continue
        if name in FORBIDDEN_RUNTIME_MINIMUM:
            findings.append(
                AuditFinding(
                    "FAIL",
                    "Tier-2",
                    rec.name,
                    rec.version,
                    rec.license_raw,
                    f"Unapproved forbidden package '{name}' installed in switch.",
                )
            )
            continue
        ok, reason = is_spdx_allowed(rec.name, rec.version, rec.license_raw)
        if not ok:
            findings.append(
                AuditFinding(
                    "FAIL",
                    "Tier-2",
                    rec.name,
                    rec.version,
                    rec.license_raw,
                    f"Unapproved non-permissive switch package: {reason}",
                )
            )

    return findings


def run_cmd(cmd: List[str], cwd: Optional[Path] = None, env: Optional[Dict[str, str]] = None) -> str:
    proc = subprocess.run(cmd, cwd=cwd, env=env, capture_output=True, text=True, check=False)
    if proc.returncode != 0:
        raise RuntimeError(f"Command failed ({proc.returncode}): {' '.join(cmd)}\n{proc.stderr}")
    return proc.stdout


def extract_hard_dep_names(depends_text: str, include_with_test: bool) -> Set[str]:
    """Extract non-dev, non-doc hard dependency package names from an opam depends block."""
    deps: Set[str] = set()
    pos = 0
    n = len(depends_text)
    while pos < n:
        m = re.search(r'"([a-zA-Z0-9_.\-+]+)"', depends_text[pos:])
        if not m:
            break
        pkg = m.group(1)
        pos += m.end()
        rest = depends_text[pos:].lstrip()
        if rest.startswith("{"):
            depth = 0
            end_idx = 0
            for idx, ch in enumerate(rest):
                if ch == "{":
                    depth += 1
                elif ch == "}":
                    depth -= 1
                    if depth == 0:
                        end_idx = idx + 1
                        break
            constraint = rest[:end_idx]
            pos = len(depends_text) - len(rest) + end_idx
            tokens = set(re.findall(r"[a-z\-]+", constraint))
            if "with-dev-setup" in tokens or "with-doc" in tokens:
                continue
            if not include_with_test and "with-test" in tokens and 'with-test = "false"' not in constraint:
                continue
        deps.add(pkg)
    return deps


def _repo_root_from_script() -> Path:
    return Path(__file__).resolve().parent.parent


def _load_opam_file(opam_path: Path) -> Tuple[str, PackageRecord, Set[str]]:
    pkg_name = opam_path.stem
    text = opam_path.read_text(encoding="utf-8")
    ver_m = re.search(r'^version:\s*"([^"]+)"', text, flags=re.M)
    lic_m = re.search(r"^license:\s*(.+)$", text, flags=re.M)
    version = ver_m.group(1).strip() if ver_m else "0.1.0"
    license_raw = lic_m.group(1).strip() if lic_m else ""
    dep_m = re.search(r"depends:\s*\[(.*?)\]", text, flags=re.S)
    deps = extract_hard_dep_names(dep_m.group(1), include_with_test=True) if dep_m else set()
    return pkg_name, PackageRecord(pkg_name, version, license_raw), deps


def load_local_opam_packages(
    dune_dir: Optional[Path], mode: str
) -> Tuple[Dict[str, PackageRecord], Dict[str, Set[str]]]:
    """Load generated workspace .opam files directly for uninstalled local packages."""
    records: Dict[str, PackageRecord] = {}
    deps_map: Dict[str, Set[str]] = {}

    if mode in OVERLAY_MODES:
        search_dirs: List[Path] = []
        if dune_dir is not None and dune_dir.exists():
            search_dirs.append(dune_dir)
            for child in sorted(dune_dir.iterdir()):
                if child.is_dir() and child.name in {"s3", "smtp", "redis", "oauth", "tls"}:
                    search_dirs.append(child)
        for sdir in search_dirs:
            for opam_path in sorted(sdir.glob("*.opam")):
                pkg_name = opam_path.stem
                if pkg_name not in WORKSPACE_OVERLAY_PACKAGES:
                    continue
                name, rec, deps = _load_opam_file(opam_path)
                records[name] = rec
                deps_map[name] = deps
        # Also load workspace-root camavel*.opam manifests so overlay closures
        # resolve uninstalled local core dependencies cleanly.
        repo_root = _repo_root_from_script()
        if repo_root.exists():
            for opam_path in sorted(repo_root.glob("camavel*.opam")):
                pkg_name = opam_path.stem
                if pkg_name not in WORKSPACE_MINIMUM_PACKAGES:
                    continue
                name, rec, deps = _load_opam_file(opam_path)
                records.setdefault(name, rec)
                deps_map.setdefault(name, deps)
        return records, deps_map

    if dune_dir is None or not dune_dir.exists():
        return records, deps_map

    for opam_path in sorted(dune_dir.glob("*.opam")):
        pkg_name = opam_path.stem
        if pkg_name not in WORKSPACE_MINIMUM_PACKAGES:
            continue
        name, rec, deps = _load_opam_file(opam_path)
        records[name] = rec
        deps_map[name] = deps
    return records, deps_map


def query_opam_switch(
    package: str,
    dune_dir: Optional[Path],
    mode: str,
) -> Tuple[Dict[str, PackageRecord], Set[str]]:
    raw = run_cmd(
        ["opam", "list", "--installed", "--safe", "--color=never", "--columns=name,version,license:"]
    )
    all_pkgs: Dict[str, PackageRecord] = {}
    for line in raw.splitlines():
        if not line.strip() or line.startswith("#"):
            continue
        parts = line.strip().split(None, 2)
        if len(parts) < 2:
            continue
        name = parts[0].strip()
        version = parts[1].strip()
        lic = parts[2].strip() if len(parts) == 3 else ""
        all_pkgs[name] = PackageRecord(name, version, lic)

    local_records, local_deps = load_local_opam_packages(dune_dir, mode)
    for pkg_name, rec in local_records.items():
        all_pkgs.setdefault(pkg_name, rec)

    installed_specs = [
        f"{p}.{rec.version}"
        for p, rec in sorted(all_pkgs.items())
        if p not in local_records
    ]
    deps_by_pkg: Dict[str, Set[str]] = dict(local_deps)
    if installed_specs:
        batch_out = run_cmd(
            ["opam", "show", "--safe", "--color=never", "-f", "name,depends:"] + installed_specs
        )
        current_name: Optional[str] = None
        current_dep_lines: List[str] = []
        for bline in batch_out.splitlines():
            if bline.startswith("name "):
                if current_name is not None:
                    deps_by_pkg[current_name] = extract_hard_dep_names(
                        "\n".join(current_dep_lines), include_with_test=False
                    )
                current_name = bline.split(None, 1)[1].strip()
                current_dep_lines = []
            elif bline.startswith("depends:"):
                current_dep_lines.append(bline[len("depends:") :])
            else:
                current_dep_lines.append(bline)
        if current_name is not None:
            deps_by_pkg[current_name] = extract_hard_dep_names(
                "\n".join(current_dep_lines), include_with_test=False
            )

    root_packages = [p.strip() for p in package.split(",") if p.strip()]
    queue: List[str] = []
    for root_pkg in root_packages:
        if root_pkg in local_records:
            queue.append(root_pkg)
        elif root_pkg in all_pkgs:
            dep_raw = run_cmd(["opam", "show", "--safe", "--color=never", "-f", "depends:", root_pkg])
            queue.append(root_pkg)
            deps_by_pkg[root_pkg] = extract_hard_dep_names(dep_raw, include_with_test=True)
        else:
            package_opam = (dune_dir / f"{root_pkg}.opam") if dune_dir else None
            if package_opam is not None and package_opam.exists():
                name, rec, deps = _load_opam_file(package_opam)
                all_pkgs[name] = rec
                deps_by_pkg[name] = deps
                queue.append(name)
            else:
                raise RuntimeError(
                    f"Package '{root_pkg}' is not installed in switch and no .opam file was found in {dune_dir}."
                )

    runtime_closure: Set[str] = set()
    visited: Set[str] = set()
    while queue:
        cur = queue.pop()
        if cur in visited or cur not in all_pkgs:
            continue
        visited.add(cur)
        runtime_closure.add(cur)
        for nxt in deps_by_pkg.get(cur, set()):
            if nxt in all_pkgs and nxt not in visited:
                queue.append(nxt)

    return all_pkgs, runtime_closure


def _tokenize_sexp(text: str) -> List[str]:
    tokens: List[str] = []
    i = 0
    n = len(text)
    while i < n:
        ch = text[i]
        if ch.isspace():
            i += 1
        elif ch in "()":
            tokens.append(ch)
            i += 1
        elif ch == '"':
            j = i + 1
            buf: List[str] = []
            while j < n and text[j] != '"':
                if text[j] == "\\" and j + 1 < n:
                    buf.append(text[j + 1])
                    j += 2
                else:
                    buf.append(text[j])
                    j += 1
            tokens.append("".join(buf))
            i = j + 1
        else:
            j = i
            while j < n and not text[j].isspace() and text[j] not in "()":
                j += 1
            tokens.append(text[i:j])
            i = j
    return tokens


def _parse_sexp(text: str) -> List[Any]:
    tokens = _tokenize_sexp(text)
    pos = 0

    def parse_one() -> Any:
        nonlocal pos
        tok = tokens[pos]
        if tok == "(":
            pos += 1
            items: List[Any] = []
            while pos < len(tokens) and tokens[pos] != ")":
                items.append(parse_one())
            if pos < len(tokens) and tokens[pos] == ")":
                pos += 1
            return items
        pos += 1
        return tok

    out: List[Any] = []
    while pos < len(tokens):
        out.append(parse_one())
    return out


def parse_dune_external_lib_deps(raw: str) -> Tuple[Set[str], List[DuneStanzaDeps]]:
    """Parse `dune describe external-lib-deps` output into global libs and per-stanza records."""
    parsed = _parse_sexp(raw)
    all_libs: Set[str] = set()
    stanzas: List[DuneStanzaDeps] = []

    for ctx_node in parsed:
        if not isinstance(ctx_node, list) or len(ctx_node) < 2:
            continue
        entries = ctx_node[1]
        if not isinstance(entries, list):
            continue
        for entry in entries:
            if not isinstance(entry, list) or len(entry) < 2:
                continue
            kind = entry[0] if isinstance(entry[0], str) else ""
            fields = entry[1]
            if not isinstance(fields, list):
                continue
            field_map: Dict[str, Any] = {}
            for kv in fields:
                if isinstance(kv, list) and len(kv) >= 2 and isinstance(kv[0], str):
                    field_map[kv[0]] = kv[1]
            names = tuple(x for x in field_map.get("names", []) if isinstance(x, str))
            extensions = tuple(x for x in field_map.get("extensions", []) if isinstance(x, str))
            pkg_raw = field_map.get("package", [])
            package = pkg_raw[0] if isinstance(pkg_raw, list) and pkg_raw and isinstance(pkg_raw[0], str) else None
            source_dir = field_map.get("source_dir", "")
            if not isinstance(source_dir, str):
                source_dir = ""
            ext_deps: List[str] = []
            for dep in field_map.get("external_deps", []):
                if isinstance(dep, list) and dep and isinstance(dep[0], str):
                    ext_deps.append(dep[0])
                    all_libs.add(dep[0])
            int_deps: List[str] = []
            for dep in field_map.get("internal_deps", []):
                if isinstance(dep, list) and dep and isinstance(dep[0], str):
                    int_deps.append(dep[0])
            stanzas.append(
                DuneStanzaDeps(
                    kind=kind,
                    names=names,
                    extensions=extensions,
                    package=package,
                    source_dir=source_dir,
                    external_deps=tuple(ext_deps),
                    internal_deps=tuple(int_deps),
                )
            )
    return all_libs, stanzas


def collect_optional_cli_libs(stanzas: List[DuneStanzaDeps]) -> Set[str]:
    optional_libs: Set[str] = set()
    for st in stanzas:
        if _is_optional_facture_cli_stanza(st):
            for dep in st.external_deps:
                if dep.split(".")[0] in OPTIONAL_FACTURE_CLI_TLS_PACKAGES:
                    optional_libs.add(dep)
    return optional_libs


def partition_stanza_libs(
    stanzas: List[DuneStanzaDeps], dune_dir: Optional[Path] = None
) -> Tuple[Set[str], Set[str]]:
    native_libs: Set[str] = set()
    melange_libs: Set[str] = set()
    for st in stanzas:
        if _is_melange_frontend_stanza(st, dune_dir):
            melange_libs.update(st.external_deps)
        elif _is_optional_facture_cli_stanza(st):
            for dep in st.external_deps:
                if dep.split(".")[0] not in OPTIONAL_FACTURE_CLI_TLS_PACKAGES:
                    native_libs.add(dep)
        else:
            native_libs.update(st.external_deps)
    return native_libs, melange_libs


def query_dune_linked_libs(
    dune_dir: Path, workspace_file: Optional[Path] = None, mode: str = "minimum"
) -> Tuple[Set[str], Set[str], List[DuneStanzaDeps]]:
    cmd = ["dune", "describe", "external-lib-deps", "--root", str(dune_dir)]
    if workspace_file is not None:
        ws_resolved = workspace_file.resolve()
        cmd.extend(["--workspace", str(ws_resolved)])
        ws_text = ws_resolved.read_text(encoding="utf-8")
        cm = re.search(r"\(name\s+([a-zA-Z0-9_\-]+)\)", ws_text)
        if cm:
            cmd.extend(["--context", cm.group(1)])
    env = dict(os.environ)
    if mode in OVERLAY_MODES:
        local_install_lib = _repo_root_from_script() / "_build" / "install" / "default" / "lib"
        if local_install_lib.exists():
            existing = env.get("OCAMLPATH", "")
            parts = [p for p in existing.split(":") if p]
            lib_str = str(local_install_lib)
            if lib_str not in parts:
                env["OCAMLPATH"] = ":".join([lib_str] + parts)
    out = run_cmd(cmd, env=env)
    _all_libs, stanzas = parse_dune_external_lib_deps(out)
    native_libs, melange_libs = partition_stanza_libs(stanzas, dune_dir=dune_dir)
    return native_libs, melange_libs, stanzas


def parse_lockfile_packages(
    lockfile_spec: str, dune_dir: Optional[Path], mode: str
) -> Tuple[Dict[str, PackageRecord], Set[str]]:
    """Parse package names and versions from one or more comma-separated .opam.locked files."""
    lockfiles = [Path(p.strip()) for p in lockfile_spec.split(",") if p.strip()]
    entries: List[Tuple[str, str, str]] = []
    for lockfile in lockfiles:
        text = lockfile.read_text(encoding="utf-8")
        m = re.search(r"depends:\s*\[(.*?)\]", text, flags=re.S)
        if not m:
            raise RuntimeError(f"Could not find depends block in {lockfile}")
        for line in m.group(1).splitlines():
            stripped = line.strip()
            if not stripped or stripped.startswith("#"):
                continue
            pm = re.search(r'"([a-zA-Z0-9_.\-+]+)"\s*\{([^}]*)\}', stripped)
            if not pm:
                continue
            name, constraints = pm.group(1), pm.group(2)
            vm = re.search(r'=\s*"([^"]+)"', constraints)
            if not vm:
                continue
            entries.append((name, vm.group(1), constraints))

    local_records, _ = load_local_opam_packages(
        dune_dir or (lockfiles[0].parent if lockfiles else None), mode
    )
    lic_by_name: Dict[str, str] = {k: v.license_raw for k, v in local_records.items()}
    remote_specs = sorted({f"{n}.{v}" for n, v, _ in entries if n not in local_records})
    if remote_specs:
        raw = run_cmd(["opam", "show", "--safe", "--color=never", "-f", "name,license:"] + remote_specs)
        cur_name: Optional[str] = None
        for rline in raw.splitlines():
            if rline.startswith("name "):
                cur_name = rline.split(None, 1)[1].strip()
                lic_by_name.setdefault(cur_name, "")
            elif rline.startswith("license:") and cur_name is not None:
                lic_by_name[cur_name] = rline[len("license:") :].strip()

    pkgs: Dict[str, PackageRecord] = {}
    runtime_closure: Set[str] = set()
    for name, version, constraints in entries:
        pkgs[name] = PackageRecord(name, version, lic_by_name.get(name, ""))
        if "with-dev-setup" not in constraints and "with-doc" not in constraints:
            if name not in NON_LINKED_TOOL_ALLOWLIST or name in {"lwt", "lwt_react", "utop"}:
                runtime_closure.add(name)
    return pkgs, runtime_closure


def run_selftest() -> int:
    baseline_pkgs = {
        "camavel_shared": PackageRecord("camavel_shared", "0.1.0", '"MIT"'),
        "camavel_db": PackageRecord("camavel_db", "0.1.0", '"MIT"'),
        "camavel_http": PackageRecord("camavel_http", "0.1.0", '"MIT"'),
        "camavel": PackageRecord("camavel", "0.1.0", '"MIT"'),
        "camavel_cli": PackageRecord("camavel_cli", "0.1.0", '"MIT"'),
        "ocaml": PackageRecord("ocaml", "5.5.2", '"LGPL-2.1-or-later WITH OCaml-LGPL-linking-exception"'),
        "eio": PackageRecord("eio", "1.6", '"ISC"'),
        "caqti-eio": PackageRecord("caqti-eio", "3.1.0", '"LGPL-3.0-or-later WITH LGPL-3.0-linking-exception"'),
        "postgresql": PackageRecord("postgresql", "5.4.0", '"LGPL-2.1-or-later WITH OCaml-LGPL-linking-exception"'),
        "conf-sqlite3": PackageRecord("conf-sqlite3", "1", '"blessing"'),
        "argon2": PackageRecord("argon2", "1.0.2", '"MIT"'),
        "dune-rpc": PackageRecord("dune-rpc", "3.25.0", '"MIT"'),
        "csexp": PackageRecord("csexp", "1.5.2", '"MIT"'),
        "melange": PackageRecord("melange", "7.0.1-55", '"LGPL-2.1-or-later"'),
        "menhir": PackageRecord("menhir", "20240715", '"GPL-2.0-only"'),
        "conf-pkg-config": PackageRecord("conf-pkg-config", "3", '"GPL-1.0-or-later"'),
        "utop": PackageRecord("utop", "2.18.0", '"BSD-3-Clause"'),
        "lwt": PackageRecord("lwt", "5.9.0", '"MIT"'),
        "lwt_react": PackageRecord("lwt_react", "1.2.0", '"MIT"'),
    }
    baseline_runtime = {
        "camavel_shared",
        "camavel_db",
        "camavel_http",
        "camavel",
        "camavel_cli",
        "ocaml",
        "eio",
        "caqti-eio",
        "postgresql",
        "conf-sqlite3",
        "argon2",
        "dune-rpc",
        "csexp",
    }
    baseline_linked = {
        "eio",
        "caqti-eio",
        "caqti-eio.unix",
        "postgresql",
        "argon2",
        "dune-rpc",
        "csexp",
    }
    baseline_stanzas = [
        DuneStanzaDeps(
            kind="library",
            names=("camavel",),
            extensions=(),
            package="camavel",
            source_dir="packages/camavel",
            external_deps=("eio", "argon2"),
            internal_deps=("camavel_db",),
        ),
        DuneStanzaDeps(
            kind="library",
            names=("camavel_cli",),
            extensions=(),
            package="camavel_cli",
            source_dir="packages/camavel_cli",
            external_deps=("dune-rpc", "csexp"),
            internal_deps=("camavel",),
        ),
        DuneStanzaDeps(
            kind="library",
            names=("starter_app",),
            extensions=(),
            package=None,
            source_dir="starter/app",
            external_deps=("eio",),
            internal_deps=("camavel",),
        ),
        DuneStanzaDeps(
            kind="executables",
            names=("main",),
            extensions=(".bc", ".exe"),
            package=None,
            source_dir="starter/bin",
            external_deps=("eio_main",),
            internal_deps=("starter_app", "camavel"),
        ),
    ]

    # F1 (Positive): Clean minimum closure + Tier 2 unlinked + dune-rpc restricted to camavel_cli.
    res = [
        f
        for f in audit_packages(
            baseline_pkgs, baseline_runtime, baseline_linked, "minimum", stanzas=baseline_stanzas
        )
        if f.severity == "FAIL"
    ]
    assert not res, f"F1 failed: expected clean baseline pass, got: {res}"

    # F2 (Negative): Injected pure-html (GPL-3.0-or-later) in Tier 1 must fail.
    f2_pkgs = dict(baseline_pkgs, **{"pure-html": PackageRecord("pure-html", "4.0.0", '"GPL-3.0-or-later"')})
    res = [
        f
        for f in audit_packages(
            f2_pkgs, baseline_runtime | {"pure-html"}, baseline_linked | {"pure-html"}, "minimum", stanzas=baseline_stanzas
        )
        if f.severity == "FAIL"
    ]
    assert any(f.package == "pure-html" for f in res), "F2 failed: expected pure-html GPL-3.0 rejection"

    # F3 (Negative): Injected lwt or dream inside Tier 1 runtime closure must fail.
    res_lwt = [
        f
        for f in audit_packages(
            baseline_pkgs, baseline_runtime | {"lwt"}, baseline_linked | {"lwt"}, "minimum", stanzas=baseline_stanzas
        )
        if f.severity == "FAIL"
    ]
    assert any(f.package == "lwt" for f in res_lwt), "F3 failed: expected Tier 1 lwt rejection"
    f3_dream_pkgs = dict(baseline_pkgs, **{"dream": PackageRecord("dream", "1.0.0", '"MIT"')})
    res_dream = [
        f
        for f in audit_packages(
            f3_dream_pkgs, baseline_runtime | {"dream"}, baseline_linked | {"dream"}, "minimum", stanzas=baseline_stanzas
        )
        if f.severity == "FAIL"
    ]
    assert any(f.package == "dream" for f in res_dream), "F3 failed: expected Tier 1 dream rejection"

    # F4 (Negative): Injected bare LGPL-2.1-only runtime library must fail.
    f4_pkgs = dict(baseline_pkgs, **{"bare-lgpl-lib": PackageRecord("bare-lgpl-lib", "1.0.0", '"LGPL-2.1-only"')})
    res = [
        f
        for f in audit_packages(
            f4_pkgs, baseline_runtime | {"bare-lgpl-lib"}, baseline_linked, "minimum", stanzas=baseline_stanzas
        )
        if f.severity == "FAIL"
    ]
    assert any(f.package == "bare-lgpl-lib" for f in res), "F4 failed: expected bare LGPL rejection"

    # F5 (Negative): Injected eio-ssl or ssl in minimum mode must fail.
    f5_pkgs = dict(
        baseline_pkgs,
        **{
            "eio-ssl": PackageRecord("eio-ssl", "0.3.0", '"BSD-3-Clause"'),
            "ssl": PackageRecord("ssl", "0.7.0", '"LGPL-2.1-or-later WITH OCaml-LGPL-linking-exception"'),
        },
    )
    res_eio_ssl = [
        f
        for f in audit_packages(
            f5_pkgs, baseline_runtime | {"eio-ssl"}, baseline_linked | {"eio-ssl"}, "minimum", stanzas=baseline_stanzas
        )
        if f.severity == "FAIL"
    ]
    assert any(f.package == "eio-ssl" for f in res_eio_ssl), "F5 failed: expected eio-ssl rejection"
    res_ssl = [
        f
        for f in audit_packages(
            f5_pkgs, baseline_runtime | {"ssl"}, baseline_linked | {"ssl"}, "minimum", stanzas=baseline_stanzas
        )
        if f.severity == "FAIL"
    ]
    assert any(f.package == "ssl" for f in res_ssl), "F5 failed: expected ssl rejection"

    # F6 (Negative): Injected aws-s3-eio or camavel_driver_s3 in minimum mode must fail.
    f6_pkgs = dict(
        baseline_pkgs,
        **{
            "aws-s3-eio": PackageRecord("aws-s3-eio", "1.0.0", '"MIT"'),
            "camavel_driver_s3": PackageRecord("camavel_driver_s3", "0.1.0", '"MIT"'),
        },
    )
    res_aws = [
        f
        for f in audit_packages(
            f6_pkgs, baseline_runtime | {"aws-s3-eio"}, baseline_linked, "minimum", stanzas=baseline_stanzas
        )
        if f.severity == "FAIL"
    ]
    assert any(f.package == "aws-s3-eio" for f in res_aws), "F6 failed: expected aws-s3-eio rejection"
    res_s3 = [
        f
        for f in audit_packages(
            f6_pkgs, baseline_runtime | {"camavel_driver_s3"}, baseline_linked | {"camavel_driver_s3"}, "minimum", stanzas=baseline_stanzas
        )
        if f.severity == "FAIL"
    ]
    assert any(f.package == "camavel_driver_s3" for f in res_s3), "F6 failed: expected camavel_driver_s3 rejection"

    # F7 (Negative): Injected utop or melange into Dune linked libs must fail with Tier-2-Leak.
    res_utop = [
        f
        for f in audit_packages(
            baseline_pkgs, baseline_runtime, baseline_linked | {"utop"}, "minimum", stanzas=baseline_stanzas
        )
        if f.severity == "FAIL"
    ]
    assert any(f.package == "utop" and f.tier == "Tier-2-Leak" for f in res_utop), "F7 failed: expected utop Tier-2-Leak"
    res_melange = [
        f
        for f in audit_packages(
            baseline_pkgs, baseline_runtime, baseline_linked | {"melange"}, "minimum", stanzas=baseline_stanzas
        )
        if f.severity == "FAIL"
    ]
    assert any(f.package == "melange" and f.tier == "Tier-2-Leak" for f in res_melange), "F7 failed: expected melange Tier-2-Leak"

    # F8 (Negative): Injected dune-rpc or csexp into starter/app or packages/camavel must fail with Dev-RPC-Leak.
    leaked_stanzas_app = list(baseline_stanzas)
    leaked_stanzas_app[2] = DuneStanzaDeps(
        kind="library",
        names=("starter_app",),
        extensions=(),
        package=None,
        source_dir="starter/app",
        external_deps=("eio", "dune-rpc"),
        internal_deps=("camavel",),
    )
    res_rpc_app = [
        f
        for f in audit_packages(
            baseline_pkgs, baseline_runtime, baseline_linked, "minimum", stanzas=leaked_stanzas_app
        )
        if f.severity == "FAIL"
    ]
    assert any(f.package == "dune-rpc" and f.tier == "Dev-RPC-Leak" for f in res_rpc_app), (
        "F8 failed: expected dune-rpc Dev-RPC-Leak in starter/app"
    )
    leaked_stanzas_core = list(baseline_stanzas)
    leaked_stanzas_core[0] = DuneStanzaDeps(
        kind="library",
        names=("camavel",),
        extensions=(),
        package="camavel",
        source_dir="packages/camavel",
        external_deps=("eio", "argon2", "csexp"),
        internal_deps=("camavel_db",),
    )
    res_csexp_core = [
        f
        for f in audit_packages(
            baseline_pkgs, baseline_runtime, baseline_linked, "minimum", stanzas=leaked_stanzas_core
        )
        if f.severity == "FAIL"
    ]
    assert any(f.package == "csexp" and f.tier == "Dev-RPC-Leak" for f in res_csexp_core), (
        "F8 failed: expected csexp Dev-RPC-Leak in packages/camavel"
    )

    # F9 (Negative): Injected camavel_driver_smtp or colombe in minimum mode must fail.
    f9_pkgs = dict(
        baseline_pkgs,
        **{
            "camavel_driver_smtp": PackageRecord("camavel_driver_smtp", "0.1.0", '"MIT"'),
            "colombe": PackageRecord("colombe", "0.10.0", '"MIT"'),
        },
    )
    res_smtp = [
        f
        for f in audit_packages(
            f9_pkgs,
            baseline_runtime | {"camavel_driver_smtp"},
            baseline_linked | {"camavel_driver_smtp"},
            "minimum",
            stanzas=baseline_stanzas,
        )
        if f.severity == "FAIL"
    ]
    assert any(f.package == "camavel_driver_smtp" for f in res_smtp), (
        "F9 failed: expected camavel_driver_smtp rejection in minimum mode"
    )
    res_colombe = [
        f
        for f in audit_packages(
            f9_pkgs,
            baseline_runtime | {"colombe"},
            baseline_linked | {"colombe"},
            "minimum",
            stanzas=baseline_stanzas,
        )
        if f.severity == "FAIL"
    ]
    assert any(f.package == "colombe" for f in res_colombe), (
        "F9 failed: expected colombe rejection in minimum mode"
    )

    # F10 (Overlay): Clean drivers-overlay passes; copyleft GPL/LGPL in smtp-overlay or drivers-overlay fails.
    f10_clean_pkgs = dict(
        baseline_pkgs,
        **{
            "camavel_driver_s3": PackageRecord("camavel_driver_s3", "0.1.0", '"MIT"'),
            "camavel_driver_smtp": PackageRecord("camavel_driver_smtp", "0.1.0", '"MIT"'),
            "cohttp-eio": PackageRecord("cohttp-eio", "6.3.0", '"ISC"'),
            "base64": PackageRecord("base64", "3.5.2", '"ISC"'),
            "yojson": PackageRecord("yojson", "3.0.0", '"BSD-3-Clause"'),
        },
    )
    f10_overlay_runtime = baseline_runtime | {
        "camavel_driver_s3",
        "camavel_driver_smtp",
        "cohttp-eio",
        "base64",
        "yojson",
    }
    res_f10_clean = [
        f
        for f in audit_packages(
            f10_clean_pkgs,
            f10_overlay_runtime,
            {"eio", "cohttp-eio", "base64", "yojson"},
            "drivers-overlay",
        )
        if f.severity == "FAIL"
    ]
    assert not res_f10_clean, f"F10 failed: expected clean drivers-overlay pass, got: {res_f10_clean}"
    f10_gpl_pkgs = dict(
        f10_clean_pkgs,
        **{"gpl-smtp-helper": PackageRecord("gpl-smtp-helper", "1.0.0", '"GPL-3.0-only"')},
    )
    res_f10_smtp_gpl = [
        f
        for f in audit_packages(
            f10_gpl_pkgs,
            f10_overlay_runtime | {"gpl-smtp-helper"},
            {"eio", "cohttp-eio", "gpl-smtp-helper"},
            "smtp-overlay",
        )
        if f.severity == "FAIL"
    ]
    assert any(f.package == "gpl-smtp-helper" for f in res_f10_smtp_gpl), (
        "F10 failed: expected GPL-3.0 rejection in smtp-overlay"
    )
    res_f10_drv_gpl = [
        f
        for f in audit_packages(
            f10_gpl_pkgs,
            f10_overlay_runtime | {"gpl-smtp-helper"},
            {"eio", "cohttp-eio", "gpl-smtp-helper"},
            "drivers-overlay",
        )
        if f.severity == "FAIL"
    ]
    assert any(f.package == "gpl-smtp-helper" for f in res_f10_drv_gpl), (
        "F10 failed: expected GPL-3.0 rejection in drivers-overlay"
    )

    # Melange frontend isolation & zero-PPX server stanza checks
    import tempfile

    melange_pkgs = dict(
        baseline_pkgs,
        **{
            "reason-react": PackageRecord("reason-react", "0.17.0", '"MIT"'),
            "reason-react-ppx": PackageRecord("reason-react-ppx", "0.17.0", '"MIT"'),
            "mlx": PackageRecord(
                "mlx", "0.12", '"LGPL-2.1-or-later WITH OCaml-LGPL-linking-exception"'
            ),
        },
    )
    melange_stanzas = list(baseline_stanzas) + [
        DuneStanzaDeps(
            kind="library",
            names=("camavel_inertia_melange",),
            extensions=(),
            package="camavel_inertia_melange",
            source_dir="packages/camavel_inertia_melange",
            external_deps=("melange.js", "melange.dom", "reason-react", "reason-react-ppx", "melange.ppx"),
            internal_deps=("camavel_shared",),
        ),
        DuneStanzaDeps(
            kind="library",
            names=("starter_melange_ui",),
            extensions=(),
            package=None,
            source_dir="starter-melange/frontend",
            external_deps=("melange.js", "reason-react", "reason-react-ppx", "melange.ppx"),
            internal_deps=("camavel_inertia_melange",),
        ),
        DuneStanzaDeps(
            kind="executables",
            names=("main",),
            extensions=(".bc", ".exe"),
            package=None,
            source_dir="starter-melange/bin",
            external_deps=("eio_main",),
            internal_deps=("starter_app", "camavel"),
        ),
    ]
    native_l, melange_l = partition_stanza_libs(melange_stanzas)
    res_mel_clean = [
        f
        for f in audit_packages(
            melange_pkgs,
            baseline_runtime,
            native_l,
            "minimum",
            stanzas=melange_stanzas,
            melange_frontend_libs=melange_l,
        )
        if f.severity == "FAIL"
    ]
    assert not res_mel_clean, f"Melange frontend partition failed: {res_mel_clean}"

    leaked_mel_server = list(melange_stanzas)
    leaked_mel_server[-1] = DuneStanzaDeps(
        kind="executables",
        names=("main",),
        extensions=(".bc", ".exe"),
        package=None,
        source_dir="starter-melange/bin",
        external_deps=("eio_main", "reason-react-ppx"),
        internal_deps=("starter_app", "camavel"),
    )
    res_mel_leak = [
        f
        for f in audit_packages(
            melange_pkgs,
            baseline_runtime,
            native_l,
            "minimum",
            stanzas=leaked_mel_server,
            melange_frontend_libs=melange_l,
        )
        if f.severity == "FAIL"
    ]
    assert any(f.package == "reason-react-ppx" and f.tier == "Tier-2-Leak" for f in res_mel_leak), (
        "Expected Tier-2-Leak when reason-react-ppx leaks into starter-melange/bin"
    )

    with tempfile.TemporaryDirectory() as tmpdir:
        tmp_path = Path(tmpdir)
        bad_pkg = tmp_path / "packages" / "camavel_http"
        bad_pkg.mkdir(parents=True)
        (bad_pkg / "dune").write_text(
            "(library (name camavel_http) (preprocess (pps ppx_deriving.show)))\n",
            encoding="utf-8",
        )
        ppx_findings = audit_server_zero_ppx(tmp_path)
        assert any(f.tier == "Server-PPX-Forbidden" and f.package == "camavel_http" for f in ppx_findings), (
            f"Expected Server-PPX-Forbidden finding, got: {ppx_findings}"
        )

    # F11 (Negative): Minimum-mode rejection of camavel_driver_redis, redis, camavel_driver_oauth, and jose.
    f11_pkgs = dict(
        baseline_pkgs,
        **{
            "camavel_driver_redis": PackageRecord("camavel_driver_redis", "0.1.1", '"MIT"'),
            "redis": PackageRecord("redis", "0.6.0", '"BSD-3-Clause"'),
            "camavel_driver_oauth": PackageRecord("camavel_driver_oauth", "0.1.1", '"MIT"'),
            "jose": PackageRecord("jose", "0.12.0", '"BSD-3-Clause"'),
        },
    )
    for forbidden_pkg in ("camavel_driver_redis", "redis", "camavel_driver_oauth", "jose"):
        res_f11 = [
            f
            for f in audit_packages(
                f11_pkgs,
                baseline_runtime | {forbidden_pkg},
                baseline_linked | {forbidden_pkg},
                "minimum",
                stanzas=baseline_stanzas,
            )
            if f.severity == "FAIL"
        ]
        assert any(f.package == forbidden_pkg for f in res_f11), (
            f"F11 failed: expected {forbidden_pkg} rejection in minimum mode"
        )

    # F12 (Overlay): Clean redis-overlay and oauth-overlay pass; copyleft GPL fails in both overlays.
    f12_clean_pkgs = dict(
        f10_clean_pkgs,
        **{
            "camavel_driver_redis": PackageRecord("camavel_driver_redis", "0.1.1", '"MIT"'),
            "camavel_driver_oauth": PackageRecord("camavel_driver_oauth", "0.1.1", '"MIT"'),
            "mirage-crypto-pk": PackageRecord("mirage-crypto-pk", "2.4.1", '"ISC"'),
            "mirage-crypto-ec": PackageRecord("mirage-crypto-ec", "2.4.1", '"MIT"'),
            "zarith": PackageRecord("zarith", "1.14", '"LGPL-2.0-only WITH OCaml-LGPL-linking-exception"'),
        },
    )
    res_f12_redis_clean = [
        f
        for f in audit_packages(
            f12_clean_pkgs,
            f10_overlay_runtime | {"camavel_driver_redis"},
            {"eio", "yojson"},
            "redis-overlay",
        )
        if f.severity == "FAIL"
    ]
    assert not res_f12_redis_clean, f"F12 failed: expected clean redis-overlay pass, got: {res_f12_redis_clean}"
    res_f12_oauth_clean = [
        f
        for f in audit_packages(
            f12_clean_pkgs,
            f10_overlay_runtime | {"camavel_driver_oauth", "mirage-crypto-pk", "mirage-crypto-ec", "zarith"},
            {"eio", "cohttp-eio", "mirage-crypto-pk", "mirage-crypto-ec", "zarith"},
            "oauth-overlay",
        )
        if f.severity == "FAIL"
    ]
    assert not res_f12_oauth_clean, f"F12 failed: expected clean oauth-overlay pass, got: {res_f12_oauth_clean}"
    f12_gpl_pkgs = dict(
        f12_clean_pkgs,
        **{"gpl-overlay-helper": PackageRecord("gpl-overlay-helper", "1.0.0", '"GPL-3.0-only"')},
    )
    for ov_mode in ("redis-overlay", "oauth-overlay"):
        res_f12_gpl = [
            f
            for f in audit_packages(
                f12_gpl_pkgs,
                f10_overlay_runtime | {"gpl-overlay-helper"},
                {"eio", "gpl-overlay-helper"},
                ov_mode,
            )
            if f.severity == "FAIL"
        ]
        assert any(f.package == "gpl-overlay-helper" for f in res_f12_gpl), (
            f"F12 failed: expected GPL-3.0 rejection in {ov_mode}"
        )

    # F13 (Overlay): Clean tls-overlay pass with BSD-2-Clause/ISC pure-OCaml OCaml-TLS closure.
    f13_tls_pkgs = dict(
        f12_clean_pkgs,
        **{
            "camavel_driver_tls": PackageRecord("camavel_driver_tls", "0.1.1", '"MIT"'),
            "tls": PackageRecord("tls", "2.1.5", '"BSD-2-Clause"'),
            "tls-eio": PackageRecord("tls-eio", "2.1.5", '"BSD-2-Clause"'),
            "x509": PackageRecord("x509", "1.2.0", '"BSD-2-Clause"'),
            "ca-certs": PackageRecord("ca-certs", "1.0.3", '"ISC"'),
            "domain-name": PackageRecord("domain-name", "0.5.0", '"ISC"'),
        },
    )
    res_f13_tls_clean = [
        f
        for f in audit_packages(
            f13_tls_pkgs,
            f10_overlay_runtime | {"camavel_driver_tls", "tls", "tls-eio", "x509", "ca-certs", "domain-name"},
            {"eio", "tls", "tls-eio", "x509", "ca-certs"},
            "tls-overlay",
        )
        if f.severity == "FAIL"
    ]
    assert not res_f13_tls_clean, f"F13 failed: expected clean tls-overlay pass, got: {res_f13_tls_clean}"

    # F14 (Negative): tls/tls-eio/x509/ca-certs/camavel_driver_tls rejected in minimum mode;
    # OpenSSL bindings (ssl, eio-ssl) rejected even in tls-overlay and drivers-overlay modes.
    for forbidden_min in ("tls", "tls-eio", "x509", "ca-certs", "camavel_driver_tls"):
        res_f14_min = [
            f
            for f in audit_packages(
                f13_tls_pkgs,
                baseline_runtime | {forbidden_min},
                baseline_linked | {forbidden_min},
                "minimum",
                stanzas=baseline_stanzas,
            )
            if f.severity == "FAIL"
        ]
        assert any(f.package == forbidden_min for f in res_f14_min), (
            f"F14 failed: expected {forbidden_min} rejection in minimum mode"
        )
    f14_ossl_pkgs = dict(
        f13_tls_pkgs,
        **{
            "ssl": PackageRecord("ssl", "0.7.0", '"LGPL-2.1-only WITH OCaml-LGPL-linking-exception"'),
            "eio-ssl": PackageRecord("eio-ssl", "0.4.0", '"MIT"'),
        },
    )
    for openssl_pkg in ("ssl", "eio-ssl"):
        for ov_mode in ("tls-overlay", "drivers-overlay"):
            res_f14_ossl = [
                f
                for f in audit_packages(
                    f14_ossl_pkgs,
                    f10_overlay_runtime | {"camavel_driver_tls", openssl_pkg},
                    {"eio", openssl_pkg},
                    ov_mode,
                )
                if f.severity == "FAIL"
            ]
            assert any(f.package == openssl_pkg for f in res_f14_ossl), (
                f"F14 failed: expected OpenSSL package {openssl_pkg} rejection in {ov_mode}"
            )

    # F15 (Optional CLI depopts): Pure-OCaml TLS depopts in packages/camavel_facture/bin
    # pass minimum-mode SPDX audit while TLS in packages/camavel_facture library or OpenSSL/GPL
    # in packages/camavel_facture/bin fail.
    f15_pkgs = dict(
        f13_tls_pkgs,
        **{"ipaddr": PackageRecord("ipaddr", "5.6.2", '"ISC"')},
    )
    f15_cli_stanzas = list(baseline_stanzas) + [
        DuneStanzaDeps(
            kind="library",
            names=("camavel_facture",),
            extensions=(),
            package="camavel_facture",
            source_dir="packages/camavel_facture",
            external_deps=("eio", "uri"),
            internal_deps=("camavel",),
        ),
        DuneStanzaDeps(
            kind="executables",
            names=("main",),
            extensions=(".exe",),
            package="camavel_facture",
            source_dir="packages/camavel_facture/bin",
            external_deps=("eio", "uri", "tls", "tls-eio", "ca-certs", "domain-name", "ipaddr"),
            internal_deps=("camavel_facture",),
        ),
    ]
    f15_native, f15_melange = partition_stanza_libs(f15_cli_stanzas)
    f15_opt_cli = collect_optional_cli_libs(f15_cli_stanzas)
    res_f15_clean = [
        f
        for f in audit_packages(
            f15_pkgs,
            baseline_runtime,
            f15_native,
            "minimum",
            stanzas=f15_cli_stanzas,
            melange_frontend_libs=f15_melange,
            optional_cli_libs=f15_opt_cli,
        )
        if f.severity == "FAIL"
    ]
    assert not res_f15_clean, f"F15 failed: expected optional facture CLI TLS depopts pass, got: {res_f15_clean}"

    f15_lib_leak = list(f15_cli_stanzas)
    f15_lib_leak[-2] = DuneStanzaDeps(
        kind="library",
        names=("camavel_facture",),
        extensions=(),
        package="camavel_facture",
        source_dir="packages/camavel_facture",
        external_deps=("eio", "uri", "tls-eio"),
        internal_deps=("camavel",),
    )
    f15_lib_native, f15_lib_melange = partition_stanza_libs(f15_lib_leak)
    res_f15_lib_leak = [
        f
        for f in audit_packages(
            f15_pkgs,
            baseline_runtime,
            f15_lib_native,
            "minimum",
            stanzas=f15_lib_leak,
            melange_frontend_libs=f15_lib_melange,
            optional_cli_libs=collect_optional_cli_libs(f15_lib_leak),
        )
        if f.severity == "FAIL"
    ]
    assert any(f.package == "tls-eio" and f.tier == "Tier-1-Dune" for f in res_f15_lib_leak), (
        "F15 failed: expected tls-eio rejection in camavel_facture library"
    )

    f15_gpl_pkgs = dict(f15_pkgs, **{"tls": PackageRecord("tls", "2.1.5", '"GPL-3.0-only"')})
    res_f15_gpl = [
        f
        for f in audit_packages(
            f15_gpl_pkgs,
            baseline_runtime,
            f15_native,
            "minimum",
            stanzas=f15_cli_stanzas,
            melange_frontend_libs=f15_melange,
            optional_cli_libs=f15_opt_cli,
        )
        if f.severity == "FAIL"
    ]
    assert any(f.package == "tls" and f.tier == "Optional-CLI-Depopt" for f in res_f15_gpl), (
        "F15 failed: expected GPL-3.0 rejection on optional facture CLI depopt"
    )

    f15_ssl_cli = list(f15_cli_stanzas)
    f15_ssl_cli[-1] = DuneStanzaDeps(
        kind="executables",
        names=("main",),
        extensions=(".exe",),
        package="camavel_facture",
        source_dir="packages/camavel_facture/bin",
        external_deps=("eio", "uri", "ssl"),
        internal_deps=("camavel_facture",),
    )
    f15_ssl_native, f15_ssl_melange = partition_stanza_libs(f15_ssl_cli)
    res_f15_ssl = [
        f
        for f in audit_packages(
            f14_ossl_pkgs,
            baseline_runtime,
            f15_ssl_native,
            "minimum",
            stanzas=f15_ssl_cli,
            melange_frontend_libs=f15_ssl_melange,
            optional_cli_libs=collect_optional_cli_libs(f15_ssl_cli),
        )
        if f.severity == "FAIL"
    ]
    assert any(f.package == "ssl" and f.tier == "Tier-1-Dune" for f in res_f15_ssl), (
        "F15 failed: expected OpenSSL rejection in camavel_facture CLI"
    )

    print("audit-licenses.py selftest: PASS (all fixtures F1..F15 + Melange/PPX isolation verified)")
    return 0


def default_package_for_mode(mode: str) -> str:
    if mode == "s3-overlay":
        return "camavel_driver_s3"
    if mode == "smtp-overlay":
        return "camavel_driver_smtp"
    if mode == "redis-overlay":
        return "camavel_driver_redis"
    if mode == "oauth-overlay":
        return "camavel_driver_oauth"
    if mode == "tls-overlay":
        return "camavel_driver_tls"
    if mode == "drivers-overlay":
        return "camavel_driver_s3,camavel_driver_smtp,camavel_driver_redis,camavel_driver_oauth,camavel_driver_tls"
    return "camavel_cli"


def main() -> int:
    parser = argparse.ArgumentParser(description="Camavel automated license and dependency audit")
    parser.add_argument("--selftest", action="store_true", help="Run built-in positive and negative fixtures (F1..F14)")
    parser.add_argument(
        "--mode",
        choices=[
            "minimum",
            "s3-overlay",
            "smtp-overlay",
            "redis-overlay",
            "oauth-overlay",
            "tls-overlay",
            "drivers-overlay",
        ],
        default="minimum",
    )
    parser.add_argument(
        "--package",
        default=None,
        help="Root opam package(s) (comma-separated) for Tier 1 closure",
    )
    parser.add_argument("--dune-dir", type=Path, default=None, help="Dune workspace root for external-lib-deps check")
    parser.add_argument("--workspace", type=Path, default=None, help="Optional Dune workspace file")
    parser.add_argument(
        "--lockfile",
        type=str,
        default=None,
        help="Audit one or more comma-separated .opam.locked files directly",
    )
    parser.add_argument(
        "--forbid-dev-rpc-in-target",
        action="append",
        default=[],
        help="Target path (e.g. starter/bin/main.exe) where dune-rpc and csexp are strictly forbidden",
    )
    parser.add_argument("--json", action="store_true", help="Emit JSON report on stdout")
    args = parser.parse_args()

    if args.selftest:
        return run_selftest()

    package = args.package if args.package is not None else default_package_for_mode(args.mode)
    forbid_targets = args.forbid_dev_rpc_targets if hasattr(args, "forbid_dev_rpc_targets") else args.forbid_dev_rpc_in_target
    if not forbid_targets:
        forbid_targets = ["starter/bin/main.exe"]

    if args.lockfile is not None:
        all_pkgs, runtime_closure = parse_lockfile_packages(args.lockfile, args.dune_dir, args.mode)
    else:
        all_pkgs, runtime_closure = query_opam_switch(package, args.dune_dir, args.mode)

    if args.dune_dir is not None:
        linked_libs, melange_frontend_libs, stanzas = query_dune_linked_libs(
            args.dune_dir, args.workspace, mode=args.mode
        )
        optional_cli_libs = collect_optional_cli_libs(stanzas)
    else:
        linked_libs, melange_frontend_libs, stanzas = set(), set(), []
        optional_cli_libs = set()

    findings = audit_packages(
        all_pkgs,
        runtime_closure,
        linked_libs,
        args.mode,
        stanzas=stanzas,
        forbid_dev_rpc_targets=forbid_targets,
        melange_frontend_libs=melange_frontend_libs,
        optional_cli_libs=optional_cli_libs,
        dune_dir=args.dune_dir,
    )
    failures = [f for f in findings if f.severity == "FAIL"]
    infos = [f for f in findings if f.severity == "INFO"]

    if args.json:
        payload = {
            "schemaVersion": 1,
            "mode": args.mode,
            "package": package,
            "ok": len(failures) == 0,
            "tier1Count": len(runtime_closure),
            "switchPackageCount": len(all_pkgs),
            "linkedLibCount": len(linked_libs),
            "linkedLibs": sorted(linked_libs),
            "melangeFrontendLibCount": len(melange_frontend_libs),
            "melangeFrontendLibs": sorted(melange_frontend_libs),
            "optionalCliLibCount": len(optional_cli_libs),
            "optionalCliLibs": sorted(optional_cli_libs),
            "forbidDevRpcTargets": forbid_targets,
            "failures": [f.__dict__ for f in failures],
            "auditedDevTools": [f.__dict__ for f in infos],
        }
        print(json.dumps(payload, indent=2))
    else:
        print(f"Audit mode={args.mode} package={package} tier1={len(runtime_closure)} switch={len(all_pkgs)}")
        for info in infos:
            print(f"  [INFO][{info.tier}] {info.package}.{info.version} ({info.license_raw}): {info.reason}")
        for fail in failures:
            print(f"  [FAIL][{fail.tier}] {fail.package}.{fail.version} ({fail.license_raw}): {fail.reason}")
        print("RESULT: PASS" if not failures else f"RESULT: FAIL ({len(failures)} violation(s))")

    return 0 if not failures else 1


if __name__ == "__main__":
    sys.exit(main())
