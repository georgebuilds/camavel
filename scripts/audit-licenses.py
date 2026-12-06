#!/usr/bin/env python3
"""Automated two-tier SPDX license and forbidden-package audit.

Usage:
  python3 scripts/audit-licenses.py --selftest
  python3 scripts/audit-licenses.py --mode minimum --package camavel_app --dune-dir .
  python3 scripts/audit-licenses.py --mode s3-overlay --package camavel_driver_s3 --dune-dir packages/camavel-driver-s3
  python3 scripts/audit-licenses.py --lockfile camavel_app.opam.locked --mode minimum
"""

from __future__ import annotations

import argparse
import json
import re
import subprocess
import sys
from dataclasses import dataclass
from pathlib import Path
from typing import Dict, List, Optional, Set, Tuple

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

# Verified virtual system-probe packages whose opam license tags describe the
# probed public-domain or permissive system library or toolchain probe.
VERIFIED_DB_PROBE_LICENSES: Dict[str, Set[str]] = {
    "conf-sqlite3": {"blessing", "MIT", "ISC"},
    "conf-postgresql": {"PostgreSQL", "blessing", "MIT", "ISC"},
}

# Packages strictly forbidden inside Tier 1 (linked runtime/test closure of spike_app).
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
    "tls-eio",
    "piaf",
    "mirage-crypto-rng-eio",
}

# S3 SDKs forbidden inside the minimum starter plan (permitted only in s3-overlay
# if they pass SPDX and zero-Lwt/zero-OpenSSL rules).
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
}

# Explicit, audited non-linked build-time and with-dev-setup tools permitted in
# Tier 2 ONLY when proven absent from dune describe external-lib-deps.
NON_LINKED_TOOL_ALLOWLIST: Dict[str, str] = {
    "melange": "Build-time OCaml-to-JS compiler (LGPL-2.1-or-later); not linked into native server.",
    "menhir": "Build-time parser generator for melange (GPL-2.0-only); not linked into binaries.",
    "menhirLib": "Build-time parser library for menhir/melange; not linked into server binaries.",
    "menhirSdk": "Build-time parser SDK for menhir/melange; not linked into server binaries.",
    "menhirCST": "Build-time parser CST library for menhir/melange; not linked into server binaries.",
    "conf-pkg-config": "Build-time OS pkg-config probe (GPL-1.0/2.0-or-later); zero installed files.",
    "conf-gmp": "Build-time OS GMP header probe (GPL-1.0-or-later metadata); zero installed files.",
    "conf-gmp-powm-sec": "Build-time OS GMP sec probe (GPL-1.0-or-later metadata); zero installed files.",
    "conf-autoconf": "Build-time OS autoconf probe (GPL-3.0-or-later WITH Autoconf-exception); not linked into binaries.",
    "conf-g++": "Build-time OS C++ compiler probe; not linked into server binaries.",
    "conf-gcc": "Build-time OS C compiler probe; not linked into server binaries.",
    "conf-libffi": "Build-time OS libffi probe; MIT system library.",
    "dune-compiledb": "Build-time compile_commands.json CLI generator for C-stub builds; installs zero library archives.",
    "utop": "Dev-only interactive REPL (with-dev-setup); not linked into spike_app.",
    "lwt": "Dev-only transitive dependency of utop; strictly forbidden in Tier 1.",
    "lwt_react": "Dev-only transitive dependency of utop; strictly forbidden in Tier 1.",
    "lambda-term": "Dev-only terminal UI library for utop; not linked into spike_app.",
    "zed": "Dev-only Unicode text library for utop; not linked into spike_app.",
    "react": "Dev-only FRP dependency of utop; not linked into spike_app.",
    "menhirGLR": "Build-time parser library for menhir/melange; not linked into server binaries.",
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


def audit_packages(
    all_packages: Dict[str, PackageRecord],
    runtime_closure: Set[str],
    linked_libs: Set[str],
    mode: str,
) -> List[AuditFinding]:
    findings: List[AuditFinding] = []
    forbidden_tier1 = set(FORBIDDEN_RUNTIME_MINIMUM)
    if mode == "minimum":
        forbidden_tier1 |= FORBIDDEN_S3_MINIMUM

    # 1. Cross-check that no Tier 2 dev-only tool or forbidden library leaked into Dune linking.
    for lib in sorted(linked_libs):
        root_pkg = lib.split(".")[0]
        if root_pkg in forbidden_tier1:
            findings.append(
                AuditFinding(
                    "FAIL",
                    "Tier-1-Dune",
                    root_pkg,
                    all_packages.get(root_pkg, PackageRecord(root_pkg, "unknown", "")).version,
                    all_packages.get(root_pkg, PackageRecord(root_pkg, "unknown", "")).license_raw,
                    f"Forbidden package '{root_pkg}' (library '{lib}') is linked by Dune targets.",
                )
            )
        if root_pkg in NON_LINKED_TOOL_ALLOWLIST:
            findings.append(
                AuditFinding(
                    "FAIL",
                    "Tier-2-Leak",
                    root_pkg,
                    all_packages.get(root_pkg, PackageRecord(root_pkg, "unknown", "")).version,
                    all_packages.get(root_pkg, PackageRecord(root_pkg, "unknown", "")).license_raw,
                    f"Non-linked build/dev tool '{root_pkg}' leaked into Dune linked library '{lib}'.",
                )
            )

    # 2. Audit Tier 1 (strict runtime and test transitive closure).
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

    # 3. Audit Tier 2 (remaining switch packages outside Tier 1).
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
        if name in forbidden_tier1:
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


def run_cmd(cmd: List[str], cwd: Optional[Path] = None) -> str:
    proc = subprocess.run(cmd, cwd=cwd, capture_output=True, text=True, check=False)
    if proc.returncode != 0:
        raise RuntimeError(f"Command failed ({proc.returncode}): {' '.join(cmd)}\n{proc.stderr}")
    return proc.stdout


def extract_hard_dep_names(depends_text: str, include_with_test: bool) -> Set[str]:
    """Extract non-dev, non-doc hard dependency package names from an opam depends block."""
    deps: Set[str] = set()
    # Match "pkg" {constraints} or bare "pkg"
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
            # Skip dependencies gated exclusively on with-dev-setup, with-doc, or with-test (when false).
            tokens = set(re.findall(r"[a-z\-]+", constraint))
            if "with-dev-setup" in tokens or "with-doc" in tokens:
                continue
            if not include_with_test and "with-test" in tokens and 'with-test = "false"' not in constraint:
                continue
        deps.add(pkg)
    return deps


def query_opam_switch(package: str, package_opam: Optional[Path] = None) -> Tuple[Dict[str, PackageRecord], Set[str]]:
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

    # Compute exact hard depends: closure (ignoring optional depopts like logs -> lwt
    # that only activate in dev switches when utop is installed).
    queue: List[str] = []
    if package in all_pkgs:
        dep_raw = run_cmd(["opam", "show", "--safe", "--color=never", "-f", "depends:", package])
        queue.extend(d for d in extract_hard_dep_names(dep_raw, include_with_test=True) if d in all_pkgs)
    elif package_opam is not None and package_opam.exists():
        text = package_opam.read_text(encoding="utf-8")
        m = re.search(r"depends:\s*\[(.*?)\]", text, flags=re.S)
        if m:
            queue.extend(d for d in extract_hard_dep_names(m.group(1), include_with_test=True) if d in all_pkgs)
    else:
        raise RuntimeError(
            f"Package '{package}' is not installed in switch and no .opam file was found to derive Tier 1 roots."
        )

    runtime_closure: Set[str] = set()
    visited: Set[str] = set()
    if queue:
        # Batch query depends: for all installed packages once for speed.
        installed_specs = [f"{p}.{rec.version}" for p, rec in sorted(all_pkgs.items())]
        batch_out = run_cmd(
            ["opam", "show", "--safe", "--color=never", "-f", "name,depends:"] + installed_specs
        )
        deps_by_pkg: Dict[str, Set[str]] = {}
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


def query_dune_linked_libs(dune_dir: Path, workspace_file: Optional[Path] = None) -> Set[str]:
    cmd = ["dune", "describe", "external-lib-deps", "--root", str(dune_dir)]
    if workspace_file is not None:
        cmd.extend(["--workspace", str(workspace_file)])
        ws_text = workspace_file.read_text(encoding="utf-8")
        cm = re.search(r"\(name\s+([a-zA-Z0-9_\-]+)\)", ws_text)
        if cm:
            cmd.extend(["--context", cm.group(1)])
    out = run_cmd(cmd)
    libs: Set[str] = set()
    for match in re.finditer(r"\(([a-zA-Z0-9_.\-]+)\s+(?:required|optional)\)", out):
        libs.add(match.group(1))
    return libs


def parse_lockfile_packages(lockfile: Path) -> Tuple[Dict[str, PackageRecord], Set[str]]:
    """Parse package names and versions from .opam.locked and resolve licenses via batched opam show."""
    text = lockfile.read_text(encoding="utf-8")
    m = re.search(r"depends:\s*\[(.*?)\]", text, flags=re.S)
    if not m:
        raise RuntimeError(f"Could not find depends block in {lockfile}")
    entries: List[Tuple[str, str, str]] = []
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

    lic_by_name: Dict[str, str] = {}
    if entries:
        specs = [f"{n}.{v}" for n, v, _ in entries]
        raw = run_cmd(["opam", "show", "--safe", "--color=never", "-f", "name,license:"] + specs)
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
        "ocaml": PackageRecord("ocaml", "5.5.0", '"LGPL-2.1-or-later WITH OCaml-LGPL-linking-exception"'),
        "eio": PackageRecord("eio", "1.6.1", '"ISC"'),
        "caqti-eio": PackageRecord("caqti-eio", "3.1.0", '"LGPL-3.0-or-later WITH LGPL-3.0-linking-exception"'),
        "postgresql": PackageRecord("postgresql", "5.1.0", '"LGPL-2.1-or-later WITH OCaml-LGPL-linking-exception"'),
        "conf-sqlite3": PackageRecord("conf-sqlite3", "1", '"blessing"'),
        "html_of_jsx": PackageRecord("html_of_jsx", "0.1.2", '"MIT"'),
        "argon2": PackageRecord("argon2", "1.0.2", '"MIT"'),
        "melange": PackageRecord("melange", "7.0.1-55", '"LGPL-2.1-or-later"'),
        "menhir": PackageRecord("menhir", "20240715", '"GPL-2.0-only"'),
        "conf-pkg-config": PackageRecord("conf-pkg-config", "3", '"GPL-1.0-or-later"'),
        "utop": PackageRecord("utop", "2.16.0", '"BSD-3-Clause"'),
        "lwt": PackageRecord("lwt", "5.9.0", '"MIT"'),
        "lwt_react": PackageRecord("lwt_react", "1.2.0", '"MIT"'),
    }
    baseline_runtime = {"ocaml", "eio", "caqti-eio", "postgresql", "conf-sqlite3", "html_of_jsx", "argon2"}
    baseline_linked = {"eio", "caqti-eio", "caqti-eio.unix", "postgresql", "html_of_jsx", "argon2"}

    # Fixture 1: Clean baseline must pass with zero FAIL findings.
    res = [f for f in audit_packages(baseline_pkgs, baseline_runtime, baseline_linked, "minimum") if f.severity == "FAIL"]
    assert not res, f"Expected clean baseline pass, got: {res}"

    # Fixture 2: Injected pure-html (GPL-3.0-or-later) must fail.
    f2_pkgs = dict(baseline_pkgs, **{"pure-html": PackageRecord("pure-html", "4.0.0", '"GPL-3.0-or-later"')})
    res = [f for f in audit_packages(f2_pkgs, baseline_runtime | {"pure-html"}, baseline_linked | {"pure-html"}, "minimum") if f.severity == "FAIL"]
    assert any(f.package == "pure-html" for f in res), "Expected pure-html GPL-3.0 rejection"

    # Fixture 3: Injected lwt inside Tier 1 runtime closure must fail.
    res = [f for f in audit_packages(baseline_pkgs, baseline_runtime | {"lwt"}, baseline_linked | {"lwt"}, "minimum") if f.severity == "FAIL"]
    assert any(f.package == "lwt" for f in res), "Expected Tier 1 lwt rejection"

    # Fixture 4: Injected bare LGPL-2.1-only runtime library must fail.
    f4_pkgs = dict(baseline_pkgs, **{"bare-lgpl-lib": PackageRecord("bare-lgpl-lib", "1.0.0", '"LGPL-2.1-only"')})
    res = [f for f in audit_packages(f4_pkgs, baseline_runtime | {"bare-lgpl-lib"}, baseline_linked, "minimum") if f.severity == "FAIL"]
    assert any(f.package == "bare-lgpl-lib" for f in res), "Expected bare LGPL rejection"

    # Fixture 5: Injected eio-ssl in minimum plan must fail.
    f5_pkgs = dict(baseline_pkgs, **{"eio-ssl": PackageRecord("eio-ssl", "0.3.0", '"BSD-3-Clause"')})
    res = [f for f in audit_packages(f5_pkgs, baseline_runtime | {"eio-ssl"}, baseline_linked | {"eio-ssl"}, "minimum") if f.severity == "FAIL"]
    assert any(f.package == "eio-ssl" for f in res), "Expected eio-ssl rejection in minimum mode"

    # Fixture 6: Injected aws-s3-eio in minimum plan must fail, and utop leak into Dune must fail.
    f6_pkgs = dict(baseline_pkgs, **{"aws-s3-eio": PackageRecord("aws-s3-eio", "1.0.0", '"MIT"')})
    res = [f for f in audit_packages(f6_pkgs, baseline_runtime | {"aws-s3-eio"}, baseline_linked, "minimum") if f.severity == "FAIL"]
    assert any(f.package == "aws-s3-eio" for f in res), "Expected S3 SDK rejection in minimum mode"

    res_leak = [f for f in audit_packages(baseline_pkgs, baseline_runtime, baseline_linked | {"utop"}, "minimum") if f.severity == "FAIL"]
    assert any(f.package == "utop" and f.tier == "Tier-2-Leak" for f in res_leak), "Expected utop link-leak rejection"

    print("audit-licenses.py selftest: PASS (6/6 fixtures verified)")
    return 0


def main() -> int:
    parser = argparse.ArgumentParser(description="Camavel automated license and dependency audit")
    parser.add_argument("--selftest", action="store_true", help="Run built-in positive and negative fixtures")
    parser.add_argument("--mode", choices=["minimum", "s3-overlay"], default="minimum")
    parser.add_argument("--package", default="spike_app", help="Root opam package for Tier 1 closure")
    parser.add_argument("--dune-dir", type=Path, default=None, help="Dune workspace root for external-lib-deps check")
    parser.add_argument("--workspace", type=Path, default=None, help="Optional Dune workspace file")
    parser.add_argument("--lockfile", type=Path, default=None, help="Audit a .opam.locked file directly")
    parser.add_argument("--json", action="store_true", help="Emit JSON report on stdout")
    args = parser.parse_args()

    if args.selftest:
        return run_selftest()

    if args.lockfile is not None:
        all_pkgs, runtime_closure = parse_lockfile_packages(args.lockfile)
        linked_libs: Set[str] = (
            query_dune_linked_libs(args.dune_dir, args.workspace) if args.dune_dir else set()
        )
    else:
        opam_hint = (args.dune_dir / f"{args.package}.opam") if args.dune_dir else None
        all_pkgs, runtime_closure = query_opam_switch(args.package, opam_hint)
        linked_libs = (
            query_dune_linked_libs(args.dune_dir, args.workspace) if args.dune_dir else set()
        )

    findings = audit_packages(all_pkgs, runtime_closure, linked_libs, args.mode)
    failures = [f for f in findings if f.severity == "FAIL"]
    infos = [f for f in findings if f.severity == "INFO"]

    if args.json:
        payload = {
            "schemaVersion": 1,
            "mode": args.mode,
            "package": args.package,
            "ok": len(failures) == 0,
            "tier1Count": len(runtime_closure),
            "switchPackageCount": len(all_pkgs),
            "linkedLibCount": len(linked_libs),
            "linkedLibs": sorted(linked_libs),
            "failures": [f.__dict__ for f in failures],
            "auditedDevTools": [f.__dict__ for f in infos],
        }
        print(json.dumps(payload, indent=2))
    else:
        print(f"Audit mode={args.mode} package={args.package} tier1={len(runtime_closure)} switch={len(all_pkgs)}")
        for info in infos:
            print(f"  [INFO][{info.tier}] {info.package}.{info.version} ({info.license_raw}): {info.reason}")
        for fail in failures:
            print(f"  [FAIL][{fail.tier}] {fail.package}.{fail.version} ({fail.license_raw}): {fail.reason}")
        print("RESULT: PASS" if not failures else f"RESULT: FAIL ({len(failures)} violation(s))")

    return 0 if not failures else 1


if __name__ == "__main__":
    sys.exit(main())
