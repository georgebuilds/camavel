#!/usr/bin/env python3
"""Deterministic opam packaging, SemVer bounds, lockfile parity, API surface,
dune subst watermark, and read-only installability verifier for Camavel.

Usage:
  python3 scripts/check-opam-matrix.py --selftest
  python3 scripts/check-opam-matrix.py [--repo .] [--only sync|lint|bounds|lockfiles|dag|api-surface|subst|installability] [--skip-opam-solve] [--json] [--json-out PATH]
  python3 scripts/check-opam-matrix.py [--repo .] --write-baseline
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time
from collections import defaultdict, deque
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any, Dict, List, Optional, Sequence, Set, Tuple

EXPECTED_OPAM_VERSION = "2.0"
EXPECTED_LICENSE = "MIT"
EXPECTED_HOMEPAGE = "https://georgebuilds.github.io/camavel/"
EXPECTED_DOC = "https://georgebuilds.github.io/camavel/"
EXPECTED_BUG_REPORTS = "https://github.com/georgebuilds/camavel/issues"
EXPECTED_DEV_REPO = "git+https://github.com/georgebuilds/camavel.git"
OPAM_LINT_FLAG = "--strict --warnings=@1..99"
MANIFEST_REL_PATH = "docs/reference/opam-manifest.json"

ALL_CHECKS: Tuple[str, ...] = (
    "sync",
    "lint",
    "bounds",
    "lockfiles",
    "dag",
    "api-surface",
    "subst",
    "installability",
)

STDLIB_LIBS: Set[str] = {
    "stdlib",
    "unix",
    "str",
    "threads",
    "dynlink",
    "bigarray",
    "bytes",
    "seq",
    "ocamldoc",
    "compiler-libs",
    "runtime_events",
}

FORBIDDEN_MELANGE_DEPS: Set[str] = {
    "eio",
    "eio_main",
    "caqti",
    "caqti-eio",
    "caqti-driver-postgresql",
    "caqti-driver-sqlite3",
    "postgresql",
    "sqlite3",
    "cohttp",
    "cohttp-eio",
    "http",
    "yojson",
    "unix",
    "argon2",
    "ctypes",
    "ctypes-foreign",
    "camavel",
    "camavel_db",
    "camavel_migrations",
    "camavel_http",
    "camavel_html",
    "camavel_inertia",
    "camavel_socialite",
    "camavel_sanctum",
    "camavel_facture",
    "camavel_test",
    "camavel_cli",
    "camavel_driver_s3",
    "camavel_driver_smtp",
    "camavel_driver_redis",
    "camavel_driver_oauth",
    "camavel_driver_tls",
}


@dataclass(frozen=True)
class PackageInfo:
    name: str
    workspace: str  # "default", "s3-overlay", "drivers-overlay"
    dune_project: Path
    opam_path: Path
    source_dir: Path
    lockfile_path: Path
    version: str
    license: str


@dataclass(frozen=True)
class OpamDep:
    name: str
    filters: Tuple[str, ...]
    version_var_eq: bool
    constraints: Tuple[Tuple[str, str], ...]
    raw_filter: str


@dataclass
class OpamManifest:
    path: Path
    fields: Dict[str, Any]
    depends: List[OpamDep]
    build_raw: str


@dataclass
class Finding:
    stage: str
    code: str
    package: str
    path: str
    message: str

    def to_dict(self) -> Dict[str, str]:
        return {
            "stage": self.stage,
            "code": self.code,
            "package": self.package,
            "path": self.path,
            "message": self.message,
        }


def _refuse(reason: str) -> None:
    print(f"refused: {reason}", file=sys.stderr)
    sys.exit(2)


def _rel(repo: Path, path: Path) -> str:
    try:
        return path.resolve().relative_to(repo.resolve()).as_posix()
    except ValueError:
        return path.as_posix()


def _parse_sexp(text: str) -> List[Any]:
    """Minimal Dune S-expression parser supporting quoted strings and comments."""
    tokens: List[str] = []
    i = 0
    n = len(text)
    while i < n:
        c = text[i]
        if c in " \t\r\n":
            i += 1
        elif c == ";":
            while i < n and text[i] != "\n":
                i += 1
        elif c in "()":
            tokens.append(c)
            i += 1
        elif c == '"':
            j = i + 1
            buf: List[str] = []
            while j < n:
                ch = text[j]
                if ch == "\\" and j + 1 < n:
                    nxt = text[j + 1]
                    if nxt == "n":
                        buf.append("\n")
                    elif nxt == "t":
                        buf.append("\t")
                    elif nxt == '"':
                        buf.append('"')
                    elif nxt == "\\":
                        buf.append("\\")
                    else:
                        buf.append(nxt)
                    j += 2
                elif ch == '"':
                    j += 1
                    break
                else:
                    buf.append(ch)
                    j += 1
            tokens.append('"' + "".join(buf) + '"')
            i = j
        else:
            j = i
            while j < n and text[j] not in ' \t\r\n();"':
                j += 1
            tokens.append(text[i:j])
            i = j

    idx = 0

    def read_expr() -> Any:
        nonlocal idx
        tok = tokens[idx]
        if tok == "(":
            idx += 1
            lst: List[Any] = []
            while idx < len(tokens) and tokens[idx] != ")":
                lst.append(read_expr())
            if idx < len(tokens) and tokens[idx] == ")":
                idx += 1
            return lst
        idx += 1
        if len(tok) >= 2 and tok[0] == '"' and tok[-1] == '"':
            return tok[1:-1]
        return tok

    out: List[Any] = []
    while idx < len(tokens):
        if tokens[idx] == ")":
            idx += 1
            continue
        out.append(read_expr())
    return out


def _opam_char_order(ch: str) -> int:
    if ch == "~":
        return -1
    if ch == "":
        return 0
    if ch.isalpha():
        return ord(ch)
    return ord(ch) + 256


def _compare_non_digit(a: str, b: str) -> int:
    la, lb = len(a), len(b)
    i = 0
    while i < la or i < lb:
        ca = a[i] if i < la else ""
        cb = b[i] if i < lb else ""
        if ca != cb:
            oa = _opam_char_order(ca)
            ob = _opam_char_order(cb)
            return -1 if oa < ob else 1
        i += 1
    return 0


def compare_opam_versions(v1: str, v2: str) -> int:
    """Exact Debian/opam version comparison (matching OpamVersionCompare.compare)."""
    s1 = v1.strip()
    s2 = v2.strip()

    def split_epoch(s: str) -> Tuple[int, str]:
        if ":" in s:
            ep, rest = s.split(":", 1)
            if ep.isdigit():
                return int(ep), rest
        return 0, s

    e1, r1 = split_epoch(s1)
    e2, r2 = split_epoch(s2)
    if e1 != e2:
        return -1 if e1 < e2 else 1

    i1 = 0
    i2 = 0
    n1 = len(r1)
    n2 = len(r2)
    while i1 < n1 or i2 < n2:
        j1 = i1
        while j1 < n1 and not r1[j1].isdigit():
            j1 += 1
        j2 = i2
        while j2 < n2 and not r2[j2].isdigit():
            j2 += 1
        cmp_nd = _compare_non_digit(r1[i1:j1], r2[i2:j2])
        if cmp_nd != 0:
            return cmp_nd
        i1, i2 = j1, j2

        k1 = i1
        while k1 < n1 and r1[k1].isdigit():
            k1 += 1
        k2 = i2
        while k2 < n2 and r2[k2].isdigit():
            k2 += 1
        d1 = int(r1[i1:k1]) if k1 > i1 else 0
        d2 = int(r2[i2:k2]) if k2 > i2 else 0
        if d1 != d2:
            return -1 if d1 < d2 else 1
        i1, i2 = k1, k2
    return 0


def version_satisfies(ver: str, op: str, bound: str) -> bool:
    c = compare_opam_versions(ver, bound)
    if op == "=":
        return c == 0
    if op == ">=":
        return c >= 0
    if op == ">":
        return c > 0
    if op == "<=":
        return c <= 0
    if op == "<":
        return c < 0
    raise ValueError(f"Unsupported operator: {op}")


def _extract_quoted_strings(raw: str) -> List[str]:
    out: List[str] = []
    i = 0
    n = len(raw)
    while i < n:
        if raw[i] == '"':
            j = i + 1
            buf: List[str] = []
            while j < n:
                if raw[j] == "\\" and j + 1 < n:
                    buf.append(raw[j + 1])
                    j += 2
                elif raw[j] == '"':
                    j += 1
                    break
                else:
                    buf.append(raw[j])
                    j += 1
            out.append("".join(buf))
            i = j
        else:
            i += 1
    return out


def parse_opam_file(path: Path) -> OpamManifest:
    text = path.read_text(encoding="utf-8").replace("\r\n", "\n")
    lines = text.splitlines()
    fields: Dict[str, Any] = {}
    depends_block_lines: List[str] = []
    build_block_lines: List[str] = []

    i = 0
    n = len(lines)
    while i < n:
        line = lines[i]
        stripped = line.strip()
        if not stripped or stripped.startswith("#"):
            i += 1
            continue
        m = re.match(r"^([a-zA-Z0-9_-]+):\s*(.*)$", line)
        if not m:
            i += 1
            continue
        key = m.group(1)
        val = m.group(2).strip()
        if val.startswith("["):
            block = [val]
            depth = val.count("[") - val.count("]")
            i += 1
            while i < n and depth > 0:
                block.append(lines[i])
                depth += lines[i].count("[") - lines[i].count("]")
                i += 1
            joined = "\n".join(block)
            if key == "depends":
                depends_block_lines = block
            elif key == "build":
                build_block_lines = block
            fields[key] = _extract_quoted_strings(joined)
        elif val == "":
            # Multi-line string value on next indented line(s)
            i += 1
            collected: List[str] = []
            while i < n and (lines[i].startswith(" ") or lines[i].startswith("\t")):
                collected.append(lines[i].strip())
                i += 1
            quoted = _extract_quoted_strings(" ".join(collected))
            fields[key] = quoted[0] if quoted else " ".join(collected)
        else:
            quoted = _extract_quoted_strings(val)
            fields[key] = quoted[0] if quoted else val
            i += 1

    depends: List[OpamDep] = []
    dep_text = "\n".join(depends_block_lines)
    dep_pattern = re.compile(r'"([^"]+)"(?:\s*\{([^}]*)\})?')
    for dm in dep_pattern.finditer(dep_text):
        dep_name = dm.group(1)
        raw_filter = (dm.group(2) or "").strip()
        filters: List[str] = []
        for ftok in ("with-test", "with-doc", "with-dev-setup", "build", "post", "dev"):
            if re.search(rf"(?<![a-zA-Z0-9_-]){re.escape(ftok)}(?![a-zA-Z0-9_-])", raw_filter):
                filters.append(ftok)
        version_var_eq = bool(re.search(r"=\s*version\b", raw_filter))
        constraints: List[Tuple[str, str]] = []
        for cm in re.finditer(r'(>=|<=|>|<|=)\s*"([^"]+)"', raw_filter):
            constraints.append((cm.group(1), cm.group(2)))
        depends.append(
            OpamDep(
                name=dep_name,
                filters=tuple(filters),
                version_var_eq=version_var_eq,
                constraints=tuple(constraints),
                raw_filter=raw_filter,
            )
        )

    return OpamManifest(
        path=path,
        fields=fields,
        depends=depends,
        build_raw="\n".join(build_block_lines),
    )


def parse_lockfile(path: Path) -> Dict[str, Tuple[str, Tuple[str, ...]]]:
    manifest = parse_opam_file(path)
    out: Dict[str, Tuple[str, Tuple[str, ...]]] = {}
    for dep in manifest.depends:
        eq_versions = [v for op, v in dep.constraints if op == "="]
        if eq_versions:
            out[dep.name] = (eq_versions[0], dep.filters)
    return out


def parse_dune_project_meta(path: Path) -> Dict[str, Any]:
    sexps = _parse_sexp(path.read_text(encoding="utf-8"))
    version = ""
    license_name = ""
    generate_opam_files = False
    packages: List[str] = []
    for node in sexps:
        if not isinstance(node, list) or not node:
            continue
        head = node[0]
        if head == "version" and len(node) >= 2 and isinstance(node[1], str):
            version = node[1]
        elif head == "license" and len(node) >= 2 and isinstance(node[1], str):
            license_name = node[1]
        elif head == "generate_opam_files":
            if len(node) == 1 or (len(node) >= 2 and node[1] == "true"):
                generate_opam_files = True
        elif head == "package":
            for child in node[1:]:
                if (
                    isinstance(child, list)
                    and len(child) >= 2
                    and child[0] == "name"
                    and isinstance(child[1], str)
                ):
                    packages.append(child[1])
    return {
        "version": version,
        "license": license_name,
        "generate_opam_files": generate_opam_files,
        "packages": packages,
    }


def discover_packages(repo: Path) -> Tuple[List[PackageInfo], Dict[str, Dict[str, Any]]]:
    projects: List[Tuple[str, Path, Path]] = []
    root_dp = repo / "dune-project"
    if not root_dp.is_file():
        _refuse(f"Missing root dune-project at {root_dp}")
    projects.append(("default", root_dp, repo / "camavel.opam.locked"))

    s3_dp = repo / "drivers" / "s3" / "dune-project"
    if s3_dp.is_file():
        projects.append(("s3-overlay", s3_dp, repo / "drivers" / "s3" / "camavel_driver_s3.opam.locked"))

    smtp_dp = repo / "drivers" / "smtp" / "dune-project"
    if smtp_dp.is_file():
        projects.append(
            ("drivers-overlay", smtp_dp, repo / "drivers" / "smtp" / "camavel_driver_smtp.opam.locked")
        )

    redis_dp = repo / "drivers" / "redis" / "dune-project"
    if redis_dp.is_file():
        projects.append(
            ("redis-overlay", redis_dp, repo / "drivers" / "redis" / "camavel_driver_redis.opam.locked")
        )

    oauth_dp = repo / "drivers" / "oauth" / "dune-project"
    if oauth_dp.is_file():
        projects.append(
            ("oauth-overlay", oauth_dp, repo / "drivers" / "oauth" / "camavel_driver_oauth.opam.locked")
        )

    tls_dp = repo / "drivers" / "tls" / "dune-project"
    if tls_dp.is_file():
        projects.append(
            ("tls-overlay", tls_dp, repo / "drivers" / "tls" / "camavel_driver_tls.opam.locked")
        )

    pkgs: List[PackageInfo] = []
    project_metas: Dict[str, Dict[str, Any]] = {}
    for ws, dp, lock_path in projects:
        meta = parse_dune_project_meta(dp)
        project_metas[_rel(repo, dp)] = meta
        for name in meta["packages"]:
            if ws == "default":
                opam_path = repo / f"{name}.opam"
                src_dir = repo / "packages" / name
            elif ws == "s3-overlay":
                opam_path = repo / "drivers" / "s3" / f"{name}.opam"
                src_dir = repo / "drivers" / "s3"
            elif ws == "redis-overlay":
                opam_path = repo / "drivers" / "redis" / f"{name}.opam"
                src_dir = repo / "drivers" / "redis"
            elif ws == "oauth-overlay":
                opam_path = repo / "drivers" / "oauth" / f"{name}.opam"
                src_dir = repo / "drivers" / "oauth"
            elif ws == "tls-overlay":
                opam_path = repo / "drivers" / "tls" / f"{name}.opam"
                src_dir = repo / "drivers" / "tls"
            else:
                opam_path = repo / "drivers" / "smtp" / f"{name}.opam"
                src_dir = repo / "drivers" / "smtp"
            pkgs.append(
                PackageInfo(
                    name=name,
                    workspace=ws,
                    dune_project=dp,
                    opam_path=opam_path,
                    source_dir=src_dir,
                    lockfile_path=lock_path,
                    version=meta["version"],
                    license=meta["license"],
                )
            )
    return pkgs, project_metas


def _run_cmd(
    cmd: Sequence[str],
    cwd: Path,
    env: Optional[Dict[str, str]] = None,
    timeout: int = 60,
) -> subprocess.CompletedProcess[str]:
    merged_env = os.environ.copy()
    merged_env["OCAML_COLOR"] = "never"
    merged_env.pop("CLICOLOR_FORCE", None)
    if env:
        merged_env.update(env)
    return subprocess.run(
        list(cmd),
        cwd=str(cwd),
        env=merged_env,
        capture_output=True,
        text=True,
        timeout=timeout,
        check=False,
    )


def _dune_available() -> bool:
    return shutil.which("dune") is not None


def _opam_available() -> bool:
    return shutil.which("opam") is not None


def _git_available() -> bool:
    return shutil.which("git") is not None


def check_sync(
    repo: Path,
    pkgs: List[PackageInfo],
    project_metas: Dict[str, Dict[str, Any]],
) -> Dict[str, Any]:
    findings: List[Finding] = []
    if not _dune_available():
        _refuse("dune executable not found on PATH")

    versions: Dict[str, str] = {}
    for rel_dp, meta in project_metas.items():
        if not meta["generate_opam_files"]:
            findings.append(
                Finding(
                    "sync",
                    "generate_opam_files_disabled",
                    "",
                    rel_dp,
                    f"{rel_dp}: missing (generate_opam_files true)",
                )
            )
        if not meta["version"]:
            findings.append(
                Finding(
                    "sync",
                    "missing_version",
                    "",
                    rel_dp,
                    f"{rel_dp}: missing (version X.Y.Z)",
                )
            )
        else:
            versions[rel_dp] = meta["version"]

    unique_versions = sorted(set(versions.values()))
    if len(unique_versions) > 1:
        findings.append(
            Finding(
                "sync",
                "version_mismatch",
                "",
                "dune-project",
                f"Mismatched dune-project versions across workspaces: {versions}",
            )
        )

    release_version = unique_versions[0] if unique_versions else ""
    version_ml = repo / "packages" / "camavel" / "version.ml"
    if version_ml.is_file() and release_version:
        vtext = version_ml.read_text(encoding="utf-8")
        m_fb = re.search(r'let\s+fallback_version\s*=\s*"([^"]+)"', vtext)
        m_cur = re.search(r'let\s+current\s*=\s*"([^"]+)"', vtext)
        found_ver = m_fb.group(1) if m_fb else (m_cur.group(1) if m_cur else None)
        if found_ver != release_version:
            findings.append(
                Finding(
                    "sync",
                    "version_ml_mismatch",
                    "camavel",
                    _rel(repo, version_ml),
                    f"packages/camavel/version.ml fallback version {found_ver!r} does not match dune-project version {release_version!r}",
                )
            )

    # camavel_socialite does not depend on camavel, so its User-Agent repeats
    # the version.
    socialite_ml = repo / "packages" / "camavel_socialite" / "camavel_socialite.ml"
    if socialite_ml.is_file() and release_version:
        m_ua = re.search(
            r'let\s+default_user_agent\s*=\s*"Camavel-Socialite/([^"]+)"',
            socialite_ml.read_text(encoding="utf-8"),
        )
        found_ua = m_ua.group(1) if m_ua else None
        if found_ua != release_version:
            findings.append(
                Finding(
                    "sync",
                    "user_agent_version_mismatch",
                    "camavel_socialite",
                    _rel(repo, socialite_ml),
                    f"packages/camavel_socialite/camavel_socialite.ml User-Agent version {found_ua!r} does not match dune-project version {release_version!r}",
                )
            )

    # Generate .opam.generated in an isolated build directory per dune-project without mutating the repo
    by_dp: Dict[Path, List[PackageInfo]] = defaultdict(list)
    for pkg in pkgs:
        by_dp[pkg.dune_project].append(pkg)

    with tempfile.TemporaryDirectory(prefix="camavel-opam-sync-") as tmp:
        tmp_root = Path(tmp)
        for idx, (dp, dp_pkgs) in enumerate(sorted(by_dp.items(), key=lambda kv: str(kv[0]))):
            proj_dir = dp.parent
            bdir = tmp_root / f"build_{idx}"
            targets = [f"{p.name}.opam.generated" for p in dp_pkgs]
            cmd = ["dune", "build", "--root", str(proj_dir), "--build-dir", str(bdir), *targets]
            res = _run_cmd(cmd, cwd=proj_dir, timeout=60)
            if res.returncode != 0:
                findings.append(
                    Finding(
                        "sync",
                        "dune_generate_failed",
                        dp_pkgs[0].name,
                        _rel(repo, dp),
                        f"Failed to generate .opam files from {_rel(repo, dp)}: {(res.stderr or res.stdout).strip()}",
                    )
                )
                continue
            for p in dp_pkgs:
                gen_path = bdir / "default" / f"{p.name}.opam.generated"
                if not gen_path.is_file():
                    findings.append(
                        Finding(
                            "sync",
                            "generated_opam_missing",
                            p.name,
                            _rel(repo, p.opam_path),
                            f"Dune did not generate {p.name}.opam.generated",
                        )
                    )
                    continue
                if not p.opam_path.is_file():
                    findings.append(
                        Finding(
                            "sync",
                            "checked_in_opam_missing",
                            p.name,
                            _rel(repo, p.opam_path),
                            f"Missing checked-in {_rel(repo, p.opam_path)}. Run: opam exec -- dune build @install --auto-promote",
                        )
                    )
                    continue
                actual = p.opam_path.read_text(encoding="utf-8")
                expected = gen_path.read_text(encoding="utf-8")
                if actual != expected:
                    findings.append(
                        Finding(
                            "sync",
                            "opam_out_of_sync",
                            p.name,
                            _rel(repo, p.opam_path),
                            f"{_rel(repo, p.opam_path)} is out of sync with {_rel(repo, dp)}. Run: opam exec -- dune build @install --auto-promote",
                        )
                    )

    # Check git working-tree cleanliness for generated .opam files when inside a git checkout
    if _git_available() and (repo / ".git").exists():
        # Verify whether tracked opam files have unpromoted drift relative to dune-project (covered above);
        # also run git diff --exit-code only if none are intentionally modified on a feature branch?
        # Wait: on an uncommitted feature branch (like during development before commit), git diff against HEAD
        # will show our new edits! We must NOT fail just because the branch has uncommitted changes to *.opam;
        # instead byte-for-byte comparison against fresh dune-generated .opam.generated proves zero drift from dune-project.
        pass

    return {
        "ok": len(findings) == 0,
        "checkedFiles": len(pkgs),
        "findings": [f.to_dict() for f in findings],
    }


def check_lint(repo: Path, pkgs: List[PackageInfo]) -> Dict[str, Any]:
    findings: List[Finding] = []
    if not _opam_available():
        _refuse("opam executable not found on PATH")

    for pkg in pkgs:
        rel_opam = _rel(repo, pkg.opam_path)
        if not pkg.opam_path.is_file():
            findings.append(
                Finding("lint", "missing_opam", pkg.name, rel_opam, f"Missing {rel_opam}")
            )
            continue

        res = _run_cmd(
            ["opam", "lint", "--strict", "--warnings=@1..99", str(pkg.opam_path)],
            cwd=repo,
            timeout=30,
        )
        if res.returncode != 0:
            detail = (res.stdout + "\n" + res.stderr).strip()
            findings.append(
                Finding(
                    "lint",
                    "opam_lint_failed",
                    pkg.name,
                    rel_opam,
                    f"opam lint {OPAM_LINT_FLAG} failed on {rel_opam}: {detail}",
                )
            )

        manifest = parse_opam_file(pkg.opam_path)
        f = manifest.fields
        checks = [
            ("opam-version", EXPECTED_OPAM_VERSION),
            ("license", EXPECTED_LICENSE),
            ("homepage", EXPECTED_HOMEPAGE),
            ("doc", EXPECTED_DOC),
            ("bug-reports", EXPECTED_BUG_REPORTS),
            ("dev-repo", EXPECTED_DEV_REPO),
        ]
        for key, expected_val in checks:
            actual_val = f.get(key)
            if actual_val != expected_val:
                findings.append(
                    Finding(
                        "lint",
                        "metadata_mismatch",
                        pkg.name,
                        rel_opam,
                        f"{rel_opam}: expected {key}: {expected_val!r}, got {actual_val!r}",
                    )
                )

        maint = f.get("maintainer")
        if not maint or (isinstance(maint, list) and not any(m.strip() for m in maint)):
            findings.append(
                Finding("lint", "missing_maintainer", pkg.name, rel_opam, f"{rel_opam}: empty maintainer")
            )
        authors = f.get("authors")
        if not authors or (isinstance(authors, list) and not any(a.strip() for a in authors)):
            findings.append(
                Finding("lint", "missing_authors", pkg.name, rel_opam, f"{rel_opam}: empty authors")
            )

        synopsis = f.get("synopsis", "")
        if not isinstance(synopsis, str) or not synopsis.strip():
            findings.append(
                Finding("lint", "missing_synopsis", pkg.name, rel_opam, f"{rel_opam}: empty synopsis")
            )
        else:
            syn = synopsis.strip()
            if not syn[0].isupper():
                findings.append(
                    Finding("lint", "synopsis_capitalization", pkg.name, rel_opam, f"{rel_opam}: synopsis must start with an uppercase letter")
                )
            if syn.endswith("."):
                findings.append(
                    Finding("lint", "synopsis_trailing_period", pkg.name, rel_opam, f"{rel_opam}: synopsis must not end with a period (W47)")
                )
            if len(syn) > 100:
                findings.append(
                    Finding("lint", "synopsis_too_long", pkg.name, rel_opam, f"{rel_opam}: synopsis exceeds 100 characters ({len(syn)})")
                )

        desc = f.get("description", "")
        if not isinstance(desc, str) or not desc.strip():
            findings.append(
                Finding("lint", "missing_description", pkg.name, rel_opam, f"{rel_opam}: empty description")
            )

        if '["dune" "subst"] {dev}' not in manifest.build_raw:
            findings.append(
                Finding(
                    "lint",
                    "missing_dune_subst",
                    pkg.name,
                    rel_opam,
                    f'{rel_opam}: build stanza is missing ["dune" "subst"] {{dev}}',
                )
            )

    return {
        "ok": len(findings) == 0,
        "checkedFiles": len(pkgs),
        "opamLintFlag": OPAM_LINT_FLAG,
        "findings": [f.to_dict() for f in findings],
    }


def _collect_package_dune_files(pkg: PackageInfo) -> List[Path]:
    out: List[Path] = []
    if not pkg.source_dir.is_dir():
        return out
    for root, dirs, files in os.walk(pkg.source_dir):
        dirs[:] = [
            d
            for d in sorted(dirs)
            if d not in {"test", "tests", "gen", "_build", "node_modules"}
        ]
        if "dune" in files:
            out.append(Path(root) / "dune")
    return sorted(out)


def _extract_dune_libraries_and_ppx(dune_path: Path) -> Tuple[Set[str], List[str]]:
    sexps = _parse_sexp(dune_path.read_text(encoding="utf-8"))
    libs: Set[str] = set()
    ppxs: List[str] = []

    def walk_libraries(items: Sequence[Any]) -> None:
        for item in items:
            if isinstance(item, str):
                libs.add(item)
            elif isinstance(item, list) and len(item) >= 2 and item[0] == "re_export":
                if isinstance(item[1], str):
                    libs.add(item[1])

    for node in sexps:
        if not isinstance(node, list) or not node:
            continue
        if node[0] not in {"library", "executable", "executables"}:
            continue
        for child in node[1:]:
            if not isinstance(child, list) or not child:
                continue
            if child[0] == "libraries":
                walk_libraries(child[1:])
            elif child[0] == "preprocess":
                for sub in child[1:]:
                    if isinstance(sub, list) and sub and sub[0] == "pps":
                        for tok in sub[1:]:
                            if isinstance(tok, str) and not tok.startswith("-"):
                                ppxs.append(tok)
    return libs, ppxs


def check_bounds(repo: Path, pkgs: List[PackageInfo]) -> Dict[str, Any]:
    findings: List[Finding] = []
    workspace_pkg_names = {p.name for p in pkgs}
    external_count = 0
    internal_count = 0

    for pkg in pkgs:
        rel_opam = _rel(repo, pkg.opam_path)
        if not pkg.opam_path.is_file():
            findings.append(
                Finding("bounds", "missing_opam", pkg.name, rel_opam, f"Missing {rel_opam}")
            )
            continue
        manifest = parse_opam_file(pkg.opam_path)
        deps_by_name: Dict[str, OpamDep] = {}
        # Policy 5 allowed upstream-justified upper bounds (only where upstream
        # itself requires a hard upper bound, e.g. melange.7.0.1-55 -> ocaml < 5.6).
        allowed_upper_bounds: Set[Tuple[str, str]] = {
            ("camavel_inertia_melange", "ocaml"),
        }

        for dep in manifest.depends:
            deps_by_name[dep.name] = dep
            if dep.name in workspace_pkg_names:
                internal_count += 1
                if not dep.version_var_eq:
                    findings.append(
                        Finding(
                            "bounds",
                            "internal_dep_not_lockstep",
                            pkg.name,
                            rel_opam,
                            f'{rel_opam}: internal dependency "{dep.name}" must use {{= version}}',
                        )
                    )
            else:
                external_count += 1
                ops = {op for op, _ in dep.constraints}
                has_exact = "=" in ops
                has_lower = (">=" in ops) or (">" in ops)
                has_upper = ("<" in ops) or ("<=" in ops)
                if has_exact:
                    findings.append(
                        Finding(
                            "bounds",
                            "strict_eq_pin_forbidden",
                            pkg.name,
                            rel_opam,
                            f'{rel_opam}: external dependency "{dep.name}" must not use strict "=" pin (Policy 5)',
                        )
                    )
                if not has_lower:
                    findings.append(
                        Finding(
                            "bounds",
                            "missing_lower_bound",
                            pkg.name,
                            rel_opam,
                            f'{rel_opam}: dependency "{dep.name}" is missing a lower version bound',
                        )
                    )
                if has_upper and (pkg.name, dep.name) not in allowed_upper_bounds:
                    findings.append(
                        Finding(
                            "bounds",
                            "speculative_upper_bound",
                            pkg.name,
                            rel_opam,
                            f'{rel_opam}: external dependency "{dep.name}" must not carry speculative upper bound (Policy 5)',
                        )
                    )

        # Verify every library linked in non-test dune files is declared in .opam
        for dune_file in _collect_package_dune_files(pkg):
            libs, ppxs = _extract_dune_libraries_and_ppx(dune_file)
            for lib_token in sorted(libs | set(ppxs)):
                root_lib = lib_token.split(".", 1)[0]
                if root_lib in STDLIB_LIBS or root_lib == pkg.name:
                    continue
                if root_lib not in deps_by_name:
                    findings.append(
                        Finding(
                            "bounds",
                            "undeclared_dune_dep",
                            pkg.name,
                            _rel(repo, dune_file),
                            f'{_rel(repo, dune_file)}: links library "{lib_token}" (package "{root_lib}") not declared in {rel_opam}',
                        )
                    )

    return {
        "ok": len(findings) == 0,
        "externalConstraintCount": external_count,
        "internalConstraintCount": internal_count,
        "findings": [f.to_dict() for f in findings],
    }


def check_lockfiles(repo: Path, pkgs: List[PackageInfo]) -> Tuple[Dict[str, Any], Dict[str, int]]:
    findings: List[Finding] = []
    workspace_pkg_names = {p.name for p in pkgs}

    lock_paths: Dict[str, Path] = {}
    for p in pkgs:
        lock_paths[p.workspace] = p.lockfile_path

    parsed_locks: Dict[str, Dict[str, Tuple[str, Tuple[str, ...]]]] = {}
    lock_counts: Dict[str, int] = {
        "default": 0,
        "s3-overlay": 0,
        "drivers-overlay": 0,
        "redis-overlay": 0,
        "oauth-overlay": 0,
        "tls-overlay": 0,
    }
    for ws, lp in lock_paths.items():
        if not lp.is_file():
            findings.append(
                Finding(
                    "lockfiles",
                    "missing_lockfile",
                    "",
                    _rel(repo, lp),
                    f"Missing lockfile {_rel(repo, lp)}",
                )
            )
            parsed_locks[ws] = {}
            continue
        parsed = parse_lockfile(lp)
        parsed_locks[ws] = parsed
        lock_counts[ws] = len(parsed)

    # 1. Verify every bounded external dependency resolves inside its [lower, upper) interval
    for pkg in pkgs:
        if not pkg.opam_path.is_file():
            continue
        rel_opam = _rel(repo, pkg.opam_path)
        lock_map = parsed_locks.get(pkg.workspace, {})
        rel_lock = _rel(repo, pkg.lockfile_path)
        manifest = parse_opam_file(pkg.opam_path)
        for dep in manifest.depends:
            if dep.name in workspace_pkg_names:
                continue
            if dep.name not in lock_map:
                # odoc with-doc is optional in minimal switch lockfiles when not installed
                if dep.name == "odoc" and "with-doc" in dep.filters:
                    continue
                findings.append(
                    Finding(
                        "lockfiles",
                        "missing_locked_package",
                        pkg.name,
                        rel_lock,
                        f'{dep.name} declared in {rel_opam} is missing from {rel_lock}',
                    )
                )
                continue
            locked_ver, _ = lock_map[dep.name]
            for op, bound in dep.constraints:
                if not version_satisfies(locked_ver, op, bound):
                    findings.append(
                        Finding(
                            "lockfiles",
                            "locked_version_out_of_bounds",
                            pkg.name,
                            rel_lock,
                            f"{dep.name} locked at {locked_ver} violates {rel_opam} bound ({op} {bound})",
                        )
                    )

    # 2. Cross-lockfile shared-package parity check across all pairs
    mismatches: List[Dict[str, str]] = []
    shared_checked: Set[str] = set()
    ws_keys = sorted(parsed_locks.keys())
    for idx_a in range(len(ws_keys)):
        for idx_b in range(idx_a + 1, len(ws_keys)):
            ws_a = ws_keys[idx_a]
            ws_b = ws_keys[idx_b]
            map_a = parsed_locks[ws_a]
            map_b = parsed_locks[ws_b]
            rel_a = _rel(repo, lock_paths[ws_a])
            rel_b = _rel(repo, lock_paths[ws_b])
            for dep_name in sorted(set(map_a.keys()) & set(map_b.keys())):
                shared_checked.add(dep_name)
                ver_a = map_a[dep_name][0]
                ver_b = map_b[dep_name][0]
                if ver_a != ver_b:
                    msg = f"lockfile parity mismatch on {dep_name}: {rel_a}={ver_a} vs {rel_b}={ver_b}"
                    mismatches.append(
                        {
                            "package": dep_name,
                            "leftLockfile": rel_a,
                            "leftVersion": ver_a,
                            "rightLockfile": rel_b,
                            "rightVersion": ver_b,
                        }
                    )
                    findings.append(
                        Finding("lockfiles", "lockfile_parity_mismatch", dep_name, rel_b, msg)
                    )

    stage_out = {
        "ok": len(findings) == 0,
        "sharedPackagesChecked": len(shared_checked),
        "mismatches": mismatches,
        "findings": [f.to_dict() for f in findings],
    }
    return stage_out, lock_counts


def _find_cycle(graph: Dict[str, Set[str]]) -> List[str]:
    color: Dict[str, int] = {node: 0 for node in graph}
    parent: Dict[str, Optional[str]] = {}

    def dfs(u: str) -> Optional[List[str]]:
        color[u] = 1
        for v in sorted(graph.get(u, ())):
            if color.get(v, 0) == 1:
                cycle = [v, u]
                cur = u
                while cur != v and parent.get(cur) is not None:
                    cur = parent[cur]  # type: ignore[assignment]
                    cycle.append(cur)
                cycle.reverse()
                return cycle
            if color.get(v, 0) == 0:
                parent[v] = u
                res = dfs(v)
                if res is not None:
                    return res
        color[u] = 2
        return None

    for node in sorted(graph.keys()):
        if color[node] == 0:
            res = dfs(node)
            if res is not None:
                return res
    return []


def check_dag(repo: Path, pkgs: List[PackageInfo]) -> Dict[str, Any]:
    findings: List[Finding] = []
    pkg_names = {p.name for p in pkgs}
    # Edge dep -> pkg means dep must be built before pkg
    adj: Dict[str, Set[str]] = {p.name: set() for p in pkgs}
    indeg: Dict[str, int] = {p.name: 0 for p in pkgs}
    ppx_packages: Set[str] = set()

    for pkg in pkgs:
        if not pkg.opam_path.is_file():
            continue
        rel_opam = _rel(repo, pkg.opam_path)
        manifest = parse_opam_file(pkg.opam_path)
        for dep in manifest.depends:
            if dep.name in pkg_names:
                if pkg.name not in adj[dep.name]:
                    adj[dep.name].add(pkg.name)
                    indeg[pkg.name] += 1

            # Boundary 1: camavel_shared stays Stdlib-only at runtime
            if pkg.name == "camavel_shared":
                is_non_runtime = ("with-doc" in dep.filters) or ("with-test" in dep.filters)
                if not is_non_runtime and dep.name not in {"ocaml", "dune"}:
                    findings.append(
                        Finding(
                            "dag",
                            "shared_external_runtime_dep",
                            pkg.name,
                            rel_opam,
                            f'camavel_shared must not declare runtime dependency "{dep.name}" beyond ocaml/dune',
                        )
                    )

            # Boundary 2: camavel must not depend on camavel_inertia_melange
            if pkg.name == "camavel" and dep.name == "camavel_inertia_melange":
                findings.append(
                    Finding(
                        "dag",
                        "server_depends_on_melange",
                        pkg.name,
                        rel_opam,
                        "camavel must not depend on camavel_inertia_melange",
                    )
                )

            # Boundary 2b: core packages must not pull optional camavel_socialite into default apps
            if pkg.name in {"camavel", "camavel_test", "camavel_cli"} and dep.name == "camavel_socialite":
                findings.append(
                    Finding(
                        "dag",
                        "core_depends_on_optional_socialite",
                        pkg.name,
                        rel_opam,
                        f"{pkg.name} must not depend on optional package camavel_socialite",
                    )
                )

            # Boundary 2c: core packages must not pull optional camavel_sanctum into default apps
            if pkg.name in {"camavel", "camavel_test", "camavel_cli"} and dep.name == "camavel_sanctum":
                findings.append(
                    Finding(
                        "dag",
                        "core_depends_on_optional_sanctum",
                        pkg.name,
                        rel_opam,
                        f"{pkg.name} must not depend on optional package camavel_sanctum",
                    )
                )

            # Boundary 2d: core packages must not pull optional camavel_facture into default apps
            if pkg.name in {"camavel", "camavel_test", "camavel_cli"} and dep.name == "camavel_facture":
                findings.append(
                    Finding(
                        "dag",
                        "core_depends_on_optional_facture",
                        pkg.name,
                        rel_opam,
                        f"{pkg.name} must not depend on optional package camavel_facture",
                    )
                )

            # Boundary 3: camavel_inertia_melange must not depend on server libraries
            if pkg.name == "camavel_inertia_melange" and dep.name in FORBIDDEN_MELANGE_DEPS:
                findings.append(
                    Finding(
                        "dag",
                        "melange_depends_on_server",
                        pkg.name,
                        rel_opam,
                        f'camavel_inertia_melange must not depend on server package "{dep.name}"',
                    )
                )

        # Boundary 4: server zero-PPX check across library dune files
        for dune_file in _collect_package_dune_files(pkg):
            _, ppxs = _extract_dune_libraries_and_ppx(dune_file)
            if ppxs:
                ppx_packages.add(pkg.name)
                if pkg.name != "camavel_inertia_melange":
                    findings.append(
                        Finding(
                            "dag",
                            "server_ppx_forbidden",
                            pkg.name,
                            _rel(repo, dune_file),
                            f'{_rel(repo, dune_file)}: server package "{pkg.name}" must not use (preprocess (pps ...)): {", ".join(ppxs)}',
                        )
                    )

    # Kahn's topological sort with deterministic lexicographical tie-breaking
    ready = sorted([k for k, d in indeg.items() if d == 0])
    topo: List[str] = []
    while ready:
        cur = ready.pop(0)
        topo.append(cur)
        for nxt in sorted(adj[cur]):
            indeg[nxt] -= 1
            if indeg[nxt] == 0:
                ready.append(nxt)
                ready.sort()

    if len(topo) != len(pkg_names):
        cycle = _find_cycle(adj)
        cycle_desc = " -> ".join(cycle) if cycle else "cycle detected"
        findings.append(
            Finding(
                "dag",
                "dependency_cycle",
                cycle[0] if cycle else "",
                "dune-project",
                f"Internal package dependency graph is cyclic: {cycle_desc}",
            )
        )

    return {
        "ok": len(findings) == 0,
        "topologicalOrder": topo,
        "ppxPackages": sorted(ppx_packages),
        "findings": [f.to_dict() for f in findings],
    }


def _strip_ocaml_comments(source: str) -> str:
    """Strip nested OCaml (* ... *) comments while preserving string literals."""
    out: List[str] = []
    i = 0
    n = len(source)
    comment_depth = 0
    in_string = False
    while i < n:
        if comment_depth == 0:
            if in_string:
                ch = source[i]
                out.append(ch)
                if ch == "\\" and i + 1 < n:
                    out.append(source[i + 1])
                    i += 2
                    continue
                if ch == '"':
                    in_string = False
                i += 1
            else:
                if source[i] == '"':
                    in_string = True
                    out.append('"')
                    i += 1
                elif i + 1 < n and source[i] == "(" and source[i + 1] == "*":
                    comment_depth = 1
                    out.append(" ")
                    i += 2
                else:
                    out.append(source[i])
                    i += 1
        else:
            if i + 1 < n and source[i] == "(" and source[i + 1] == "*":
                comment_depth += 1
                i += 2
            elif i + 1 < n and source[i] == "*" and source[i + 1] == ")":
                comment_depth -= 1
                i += 2
            else:
                if source[i] == "\n":
                    out.append("\n")
                i += 1
    return "".join(out)


def _normalize_mli(text: str) -> Tuple[str, List[str]]:
    stripped = _strip_ocaml_comments(text.replace("\r\n", "\n"))
    norm_lines = [line.rstrip() for line in stripped.splitlines()]
    canonical = "\n".join(l for l in norm_lines if l.strip()) + "\n"
    sha256 = hashlib.sha256(canonical.encode("utf-8")).hexdigest()

    # Extract top-level declarations (column 0 keywords)
    decls: List[str] = []
    decl_start_re = re.compile(r"^(val|type|exception|module\s+type|module|external|include|open)\b")
    current: List[str] = []

    def flush() -> None:
        if not current:
            return
        joined = re.sub(r"\s+", " ", " ".join(s.strip() for s in current)).strip()
        if joined and not joined.startswith("open "):
            # For inline module/module type sig ... end blocks, keep concise signature header
            # while full inner signature changes are still captured by normalizedSha256.
            if (joined.startswith("module ") or joined.startswith("module type ")) and " sig " in joined:
                header = joined.split(" sig ", 1)[0].strip() + " sig ... end"
                decls.append(header)
            else:
                decls.append(joined)
        current.clear()

    sig_depth = 0
    for raw_line in stripped.splitlines():
        if not raw_line.strip():
            continue
        is_col0 = not raw_line[0].isspace()
        if sig_depth == 0 and is_col0 and decl_start_re.match(raw_line):
            flush()
            current.append(raw_line)
        elif current:
            current.append(raw_line)
        # Track sig/struct/object .. end nesting so inner val lines stay inside their module
        sig_depth += len(re.findall(r"\b(?:sig|struct|object)\b", raw_line))
        sig_depth -= len(re.findall(r"\bend\b", raw_line))
        if sig_depth < 0:
            sig_depth = 0
    flush()
    return sha256, decls


def _cap_module_name(stem: str) -> str:
    return stem[0].upper() + stem[1:] if stem else stem


def _discover_package_mlis(repo: Path, pkg: PackageInfo) -> List[Dict[str, Any]]:
    if not pkg.source_dir.is_dir():
        return []
    pkg_mod_root = _cap_module_name(pkg.name)
    entries: List[Dict[str, Any]] = []
    for root, dirs, files in os.walk(pkg.source_dir):
        dirs[:] = [
            d
            for d in sorted(dirs)
            if d not in {"test", "tests", "bin", "gen", "_build", "node_modules"}
        ]
        for fname in sorted(files):
            if not fname.endswith(".mli"):
                continue
            full = Path(root) / fname
            rel_inside = full.relative_to(pkg.source_dir).parts
            mod_parts = [pkg_mod_root]
            for part in rel_inside[:-1]:
                if part == "lib":
                    continue
                mod_parts.append(_cap_module_name(part))
            stem = fname[:-4]
            if stem != pkg.name:
                mod_parts.append(_cap_module_name(stem))
            mod_name = ".".join(mod_parts)
            sha, decls = _normalize_mli(full.read_text(encoding="utf-8"))
            entries.append(
                {
                    "module": mod_name,
                    "mliPath": _rel(repo, full),
                    "normalizedSha256": sha,
                    "declarations": decls,
                }
            )
    entries.sort(key=lambda e: e["mliPath"])
    return entries


def build_api_manifest(repo: Path, pkgs: List[PackageInfo]) -> Tuple[Dict[str, Any], int]:
    release_version = pkgs[0].version if pkgs else "0.1.0"
    ocaml_bound = ">= 5.5.0 & < 5.6.0"
    dune_bound = ">= 3.25 & < 4.0"
    if pkgs and pkgs[0].opam_path.is_file():
        m = parse_opam_file(pkgs[0].opam_path)
        for d in m.depends:
            if d.name == "ocaml" and d.raw_filter:
                ocaml_bound = d.raw_filter.replace('"', "")
            elif d.name == "dune" and d.raw_filter:
                dune_bound = d.raw_filter.replace('"', "")

    manifest_pkgs: List[Dict[str, Any]] = []
    total_mlis = 0
    for pkg in pkgs:
        mods = _discover_package_mlis(repo, pkg)
        total_mlis += len(mods)
        manifest_pkgs.append(
            {
                "name": pkg.name,
                "version": pkg.version,
                "license": pkg.license,
                "workspace": pkg.workspace,
                "opamPath": _rel(repo, pkg.opam_path),
                "modules": mods,
            }
        )
    manifest = {
        "schemaVersion": 1,
        "releaseVersion": release_version,
        "ocamlBound": ocaml_bound,
        "duneBound": dune_bound,
        "packages": manifest_pkgs,
    }
    return manifest, total_mlis


def check_api_surface(repo: Path, pkgs: List[PackageInfo]) -> Tuple[Dict[str, Any], int]:
    findings: List[Finding] = []
    live, total_mlis = build_api_manifest(repo, pkgs)
    manifest_path = repo / MANIFEST_REL_PATH
    if not manifest_path.is_file():
        findings.append(
            Finding(
                "api-surface",
                "missing_manifest",
                "",
                MANIFEST_REL_PATH,
                f"Missing {MANIFEST_REL_PATH}. Run: python3 scripts/check-opam-matrix.py --write-baseline",
            )
        )
        return (
            {
                "ok": False,
                "manifestPath": MANIFEST_REL_PATH,
                "findings": [f.to_dict() for f in findings],
            },
            total_mlis,
        )

    baseline = json.loads(manifest_path.read_text(encoding="utf-8"))
    if baseline.get("schemaVersion") != 1:
        findings.append(
            Finding(
                "api-surface",
                "invalid_schema_version",
                "",
                MANIFEST_REL_PATH,
                f"{MANIFEST_REL_PATH}: expected schemaVersion 1",
            )
        )

    base_pkgs = {p["name"]: p for p in baseline.get("packages", [])}
    live_pkgs = {p["name"]: p for p in live.get("packages", [])}

    for name in sorted(set(base_pkgs.keys()) - set(live_pkgs.keys())):
        findings.append(
            Finding(
                "api-surface",
                "removed_package",
                name,
                MANIFEST_REL_PATH,
                f"Package '{name}' present in {MANIFEST_REL_PATH} was removed from workspace",
            )
        )
    for name in sorted(set(live_pkgs.keys()) - set(base_pkgs.keys())):
        findings.append(
            Finding(
                "api-surface",
                "undocumented_package",
                name,
                MANIFEST_REL_PATH,
                f"New package '{name}' is not recorded in {MANIFEST_REL_PATH}; run --write-baseline",
            )
        )

    for name in sorted(set(base_pkgs.keys()) & set(live_pkgs.keys())):
        b_mods = {m["mliPath"]: m for m in base_pkgs[name].get("modules", [])}
        l_mods = {m["mliPath"]: m for m in live_pkgs[name].get("modules", [])}
        for mpath in sorted(set(b_mods.keys()) - set(l_mods.keys())):
            findings.append(
                Finding(
                    "api-surface",
                    "removed_mli",
                    name,
                    mpath,
                    f"{mpath}: removed public .mli module without version bump / --write-baseline",
                )
            )
        for mpath in sorted(set(l_mods.keys()) - set(b_mods.keys())):
            findings.append(
                Finding(
                    "api-surface",
                    "added_mli",
                    name,
                    mpath,
                    f"{mpath}: added public .mli module not recorded in {MANIFEST_REL_PATH}; run --write-baseline",
                )
            )
        for mpath in sorted(set(b_mods.keys()) & set(l_mods.keys())):
            bm = b_mods[mpath]
            lm = l_mods[mpath]
            b_decls = list(bm.get("declarations", []))
            l_decls = list(lm.get("declarations", []))
            b_set = set(b_decls)
            l_set = set(l_decls)
            for rem in sorted(b_set - l_set):
                findings.append(
                    Finding(
                        "api-surface",
                        "removed_declaration",
                        name,
                        mpath,
                        f"{mpath}: removed declaration '{rem}'; bump SemVer or run --write-baseline",
                    )
                )
            for add in sorted(l_set - b_set):
                findings.append(
                    Finding(
                        "api-surface",
                        "added_declaration",
                        name,
                        mpath,
                        f"{mpath}: added declaration '{add}' not recorded in {MANIFEST_REL_PATH}; run --write-baseline",
                    )
                )
            if not (b_set ^ l_set) and bm.get("normalizedSha256") != lm.get("normalizedSha256"):
                findings.append(
                    Finding(
                        "api-surface",
                        "mli_digest_changed",
                        name,
                        mpath,
                        f"{mpath}: normalized .mli digest changed without updating {MANIFEST_REL_PATH}; run --write-baseline",
                    )
                )

    return (
        {
            "ok": len(findings) == 0,
            "manifestPath": MANIFEST_REL_PATH,
            "findings": [f.to_dict() for f in findings],
        },
        total_mlis,
    )


def check_subst(
    repo: Path,
    release_version: str,
    *,
    annotated_tag: bool = True,
) -> Dict[str, Any]:
    findings: List[Finding] = []
    if not _dune_available():
        _refuse("dune executable not found on PATH")
    if not _git_available():
        _refuse("git executable not found on PATH")

    version_ml = repo / "packages" / "camavel" / "version.ml"
    root_dp = repo / "dune-project"
    if not version_ml.is_file():
        findings.append(
            Finding(
                "subst",
                "missing_version_ml",
                "camavel",
                "packages/camavel/version.ml",
                "Missing packages/camavel/version.ml",
            )
        )
        return {
            "ok": False,
            "substitutedVersion": "",
            "commitHexLength": 0,
            "findings": [f.to_dict() for f in findings],
        }

    substituted_ver = ""
    commit_hex_len = 0
    with tempfile.TemporaryDirectory(prefix="camavel-dune-subst-") as tmp:
        stage_dir = Path(tmp)
        shutil.copy2(root_dp, stage_dir / "dune-project")
        dst_vml = stage_dir / "packages" / "camavel" / "version.ml"
        dst_vml.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(version_ml, dst_vml)

        for drv in ("s3", "smtp", "redis", "oauth"):
            drv_dp = repo / "drivers" / drv / "dune-project"
            if drv_dp.is_file():
                dst = stage_dir / "drivers" / drv / "dune-project"
                dst.parent.mkdir(parents=True, exist_ok=True)
                shutil.copy2(drv_dp, dst)

        git_env = {
            "GIT_AUTHOR_NAME": "Camavel Matrix Check",
            "GIT_AUTHOR_EMAIL": "opensource@georgebuilds.com",
            "GIT_COMMITTER_NAME": "Camavel Matrix Check",
            "GIT_COMMITTER_EMAIL": "opensource@georgebuilds.com",
        }
        for gcmd in (
            ["git", "init", "-q"],
            ["git", "add", "."],
            ["git", "commit", "-q", "-m", "ephemeral subst check"],
        ):
            r = _run_cmd(gcmd, cwd=stage_dir, env=git_env, timeout=30)
            if r.returncode != 0:
                findings.append(
                    Finding(
                        "subst",
                        "git_setup_failed",
                        "camavel",
                        "packages/camavel/version.ml",
                        f"Failed git command {gcmd}: {(r.stderr or r.stdout).strip()}",
                    )
                )
                return {
                    "ok": False,
                    "substitutedVersion": "",
                    "commitHexLength": 0,
                    "findings": [f.to_dict() for f in findings],
                }

        tag_name = f"v{release_version}"
        if annotated_tag:
            tag_cmd = ["git", "tag", "-a", tag_name, "-m", f"Release {tag_name}"]
        else:
            tag_cmd = ["git", "tag", tag_name]
        rt = _run_cmd(tag_cmd, cwd=stage_dir, env=git_env, timeout=30)
        if rt.returncode != 0:
            findings.append(
                Finding(
                    "subst",
                    "git_tag_failed",
                    "camavel",
                    "packages/camavel/version.ml",
                    f"Failed to create git tag {tag_name}: {(rt.stderr or rt.stdout).strip()}",
                )
            )
            return {
                "ok": False,
                "substitutedVersion": "",
                "commitHexLength": 0,
                "findings": [f.to_dict() for f in findings],
            }

        head_sha = _run_cmd(["git", "rev-parse", "HEAD"], cwd=stage_dir, timeout=15).stdout.strip()

        rs = _run_cmd(["dune", "subst"], cwd=stage_dir, timeout=30)
        if rs.returncode != 0:
            findings.append(
                Finding(
                    "subst",
                    "dune_subst_failed",
                    "camavel",
                    "packages/camavel/version.ml",
                    f"dune subst failed: {(rs.stderr or rs.stdout).strip()}",
                )
            )
        else:
            after = dst_vml.read_text(encoding="utf-8")
            mv = re.search(r'let\s+raw_version_num\s*=\s*"([^"]*)"', after)
            mc = re.search(r'let\s+raw_commit_id\s*=\s*"([^"]*)"', after)
            substituted_ver = mv.group(1) if mv else ""
            substituted_sha = mc.group(1) if mc else ""
            commit_hex_len = len(substituted_sha) if re.fullmatch(r"[0-9a-f]{40}", substituted_sha) else 0
            if substituted_ver != release_version:
                findings.append(
                    Finding(
                        "subst",
                        "version_watermark_mismatch",
                        "camavel",
                        "packages/camavel/version.ml",
                        f"Expected dune subst raw_version_num={release_version!r}, got {substituted_ver!r} (release tags must be annotated)",
                    )
                )
            if substituted_sha != head_sha or commit_hex_len != 40:
                findings.append(
                    Finding(
                        "subst",
                        "commit_watermark_mismatch",
                        "camavel",
                        "packages/camavel/version.ml",
                        f"Expected 40-hex VCS_COMMIT_ID={head_sha!r}, got {substituted_sha!r}",
                    )
                )

    return {
        "ok": len(findings) == 0,
        "substitutedVersion": substituted_ver,
        "commitHexLength": commit_hex_len,
        "findings": [f.to_dict() for f in findings],
    }


def check_installability(
    repo: Path,
    pkgs: List[PackageInfo],
    *,
    skip: bool = False,
) -> Dict[str, Any]:
    if skip:
        return {
            "ok": True,
            "skipped": True,
            "plans": [],
            "findings": [],
        }

    if not _opam_available():
        _refuse("opam executable not found on PATH")

    findings: List[Finding] = []
    plans_executed: List[str] = []

    with tempfile.TemporaryDirectory(prefix="camavel-opam-solve-") as tmp:
        tmp_path = Path(tmp)
        root_stage = tmp_path / "root"
        s3_stage = tmp_path / "s3"
        smtp_stage = tmp_path / "smtp"
        redis_stage = tmp_path / "redis"
        oauth_stage = tmp_path / "oauth"
        tls_stage = tmp_path / "tls"
        root_stage.mkdir()

        has_s3 = False
        has_smtp = False
        has_redis = False
        has_oauth = False
        has_tls = False
        for pkg in pkgs:
            if not pkg.opam_path.is_file():
                continue
            if pkg.workspace == "default":
                shutil.copy2(pkg.opam_path, root_stage / pkg.opam_path.name)
            elif pkg.workspace == "s3-overlay":
                s3_stage.mkdir(exist_ok=True)
                shutil.copy2(pkg.opam_path, s3_stage / pkg.opam_path.name)
                has_s3 = True
            elif pkg.workspace == "drivers-overlay":
                smtp_stage.mkdir(exist_ok=True)
                shutil.copy2(pkg.opam_path, smtp_stage / pkg.opam_path.name)
                has_smtp = True
            elif pkg.workspace == "redis-overlay":
                redis_stage.mkdir(exist_ok=True)
                shutil.copy2(pkg.opam_path, redis_stage / pkg.opam_path.name)
                has_redis = True
            elif pkg.workspace == "oauth-overlay":
                oauth_stage.mkdir(exist_ok=True)
                shutil.copy2(pkg.opam_path, oauth_stage / pkg.opam_path.name)
                has_oauth = True
            elif pkg.workspace == "tls-overlay":
                tls_stage.mkdir(exist_ok=True)
                shutil.copy2(pkg.opam_path, tls_stage / pkg.opam_path.name)
                has_tls = True

        plan_specs: List[Tuple[str, List[str]]] = [
            (
                "core",
                [
                    "opam",
                    "install",
                    str(root_stage),
                    "--deps-only",
                    "--with-test",
                    "--with-doc",
                    "--dry-run",
                    "--yes",
                ],
            )
        ]
        if has_s3:
            plan_specs.append(
                (
                    "s3-overlay",
                    [
                        "opam",
                        "install",
                        str(root_stage),
                        str(s3_stage),
                        "--deps-only",
                        "--with-test",
                        "--dry-run",
                        "--yes",
                    ],
                )
            )
        if has_smtp:
            plan_specs.append(
                (
                    "smtp-overlay",
                    [
                        "opam",
                        "install",
                        str(root_stage),
                        str(smtp_stage),
                        "--deps-only",
                        "--with-test",
                        "--dry-run",
                        "--yes",
                    ],
                )
            )
        if has_redis:
            plan_specs.append(
                (
                    "redis-overlay",
                    [
                        "opam",
                        "install",
                        str(root_stage),
                        str(redis_stage),
                        "--deps-only",
                        "--with-test",
                        "--dry-run",
                        "--yes",
                    ],
                )
            )
        if has_oauth:
            plan_specs.append(
                (
                    "oauth-overlay",
                    [
                        "opam",
                        "install",
                        str(root_stage),
                        str(oauth_stage),
                        "--deps-only",
                        "--with-test",
                        "--dry-run",
                        "--yes",
                    ],
                )
            )
        if has_tls:
            plan_specs.append(
                (
                    "tls-overlay",
                    [
                        "opam",
                        "install",
                        str(root_stage),
                        str(tls_stage),
                        "--deps-only",
                        "--with-test",
                        "--dry-run",
                        "--yes",
                    ],
                )
            )

        ro_env = {"OPAMREADONLY": "1"}
        if not os.environ.get("OPAMSWITCH"):
            if (repo / "_opam").is_dir():
                ro_env["OPAMSWITCH"] = str(repo)
            else:
                sw_res = _run_cmd(["opam", "switch", "show"], cwd=repo, timeout=15)
                if sw_res.returncode == 0 and sw_res.stdout.strip():
                    ro_env["OPAMSWITCH"] = sw_res.stdout.strip()
        for plan_name, cmd in plan_specs:
            plans_executed.append(plan_name)
            try:
                res = _run_cmd(cmd, cwd=tmp_path, env=ro_env, timeout=60)
            except subprocess.TimeoutExpired:
                findings.append(
                    Finding(
                        "installability",
                        "opam_solver_timeout",
                        plan_name,
                        "dune-project",
                        f"OPAMREADONLY=1 solver dry-run timed out for plan '{plan_name}'",
                    )
                )
                continue
            if res.returncode != 0:
                detail = (res.stderr or res.stdout).strip()
                findings.append(
                    Finding(
                        "installability",
                        "opam_solver_conflict",
                        plan_name,
                        "dune-project",
                        f"OPAMREADONLY=1 solver dry-run failed for plan '{plan_name}': {detail}",
                    )
                )

    return {
        "ok": len(findings) == 0,
        "skipped": False,
        "plans": plans_executed,
        "findings": [f.to_dict() for f in findings],
    }


def run_matrix(
    repo: Path,
    selected: Sequence[str],
    *,
    skip_opam_solve: bool = False,
) -> Dict[str, Any]:
    pkgs, project_metas = discover_packages(repo)
    core_count = sum(1 for p in pkgs if p.workspace == "default")
    driver_count = len(pkgs) - core_count
    release_version = pkgs[0].version if pkgs else "0.1.0"
    release_tag = f"v{release_version}"

    stages_out: Dict[str, Any] = {}
    all_findings: List[Dict[str, str]] = []

    lock_counts: Dict[str, int] = {
        "default": 0,
        "s3-overlay": 0,
        "drivers-overlay": 0,
        "redis-overlay": 0,
        "oauth-overlay": 0,
        "tls-overlay": 0,
    }
    shared_mismatches = 0
    mli_file_count = 0

    # Always compute lightweight counts so summary stays populated under --only
    for ws, lp in {
        "default": repo / "camavel.opam.locked",
        "s3-overlay": repo / "drivers" / "s3" / "camavel_driver_s3.opam.locked",
        "drivers-overlay": repo / "drivers" / "smtp" / "camavel_driver_smtp.opam.locked",
        "redis-overlay": repo / "drivers" / "redis" / "camavel_driver_redis.opam.locked",
        "oauth-overlay": repo / "drivers" / "oauth" / "camavel_driver_oauth.opam.locked",
        "tls-overlay": repo / "drivers" / "tls" / "camavel_driver_tls.opam.locked",
    }.items():
        if lp.is_file():
            lock_counts[ws] = len(parse_lockfile(lp))

    selected_set = set(selected)
    if "sync" in selected_set:
        res = check_sync(repo, pkgs, project_metas)
        stages_out["sync"] = res
        all_findings.extend(res["findings"])

    if "lint" in selected_set:
        res = check_lint(repo, pkgs)
        stages_out["lint"] = res
        all_findings.extend(res["findings"])

    if "bounds" in selected_set:
        res = check_bounds(repo, pkgs)
        stages_out["bounds"] = res
        all_findings.extend(res["findings"])

    if "lockfiles" in selected_set:
        res, lock_counts = check_lockfiles(repo, pkgs)
        stages_out["lockfiles"] = res
        shared_mismatches = len(res["mismatches"])
        all_findings.extend(res["findings"])

    if "dag" in selected_set:
        res = check_dag(repo, pkgs)
        stages_out["dag"] = res
        all_findings.extend(res["findings"])

    if "api-surface" in selected_set:
        res, mli_file_count = check_api_surface(repo, pkgs)
        stages_out["apiSurface"] = res
        all_findings.extend(res["findings"])
    else:
        for p in pkgs:
            mli_file_count += len(_discover_package_mlis(repo, p))

    if "subst" in selected_set:
        res = check_subst(repo, release_version, annotated_tag=True)
        stages_out["subst"] = res
        all_findings.extend(res["findings"])

    if "installability" in selected_set:
        res = check_installability(repo, pkgs, skip=skip_opam_solve)
        stages_out["installability"] = res
        all_findings.extend(res["findings"])

    return {
        "schemaVersion": 1,
        "command": "check-opam-matrix",
        "ok": len(all_findings) == 0,
        "repo": str(repo.resolve()),
        "releaseVersion": release_version,
        "releaseTag": release_tag,
        "summary": {
            "packageCount": len(pkgs),
            "corePackageCount": core_count,
            "driverPackageCount": driver_count,
            "lockedDefaultCount": lock_counts.get("default", 0),
            "lockedS3Count": lock_counts.get("s3-overlay", 0),
            "lockedSmtpCount": lock_counts.get("drivers-overlay", 0),
            "lockedRedisCount": lock_counts.get("redis-overlay", 0),
            "lockedOauthCount": lock_counts.get("oauth-overlay", 0),
            "lockedTlsCount": lock_counts.get("tls-overlay", 0),
            "sharedLockParityMismatches": shared_mismatches,
            "mliFileCount": mli_file_count,
            "findingCount": len(all_findings),
        },
        "stages": stages_out,
        "findings": all_findings,
    }


def _build_synthetic_repo(base: Path) -> Path:
    """Create a small, complete synthetic workspace with 3 core packages + 1 driver overlay."""
    repo = base / "repo"
    repo.mkdir(parents=True, exist_ok=True)

    root_dp = """(lang dune 3.25)
(using melange 1.0)

(name camavel)
(version 0.1.0)
(generate_opam_files true)
(license MIT)
(authors "George Fernandez and contributors")
(maintainers "opensource@georgebuilds.com")
(homepage "https://georgebuilds.github.io/camavel/")
(documentation "https://georgebuilds.github.io/camavel/")
(bug_reports "https://github.com/georgebuilds/camavel/issues")
(source (github georgebuilds/camavel))

(package
 (name camavel_shared)
 (synopsis "Shared Stdlib contracts for synthetic test")
 (description "Synthetic shared package.")
 (tags ("web" "http"))
 (depends
  (ocaml (>= 5.5.0))
  dune
  (odoc (and :with-doc (>= 3.0.0))))
 (depopts melange)
 (conflicts
  (melange (< 7.0.0))))

(package
 (name camavel_inertia_melange)
 (synopsis "Melange browser bindings for synthetic test")
 (description "Synthetic Melange package.")
 (tags ("web" "melange"))
 (depends
  (ocaml (and (>= 5.5.0) (< 5.6.0)))
  dune
  (camavel_shared (= :version))
  (melange (>= 7.0.1-55))
  (reason-react (>= 0.17.0))
  (reason-react-ppx (>= 0.17.0))
  (odoc (and :with-doc (>= 3.0.0)))))

(package
 (name camavel)
 (synopsis "Core runtime for synthetic test")
 (description "Synthetic core package.")
 (tags ("web" "http"))
 (depends
  (ocaml (>= 5.5.0))
  dune
  (camavel_shared (= :version))
  (eio (>= 1.6))
  (odoc (and :with-doc (>= 3.0.0))))
 (depopts melange)
 (conflicts
  (melange (< 7.0.0))))
"""
    (repo / "dune-project").write_text(root_dp, encoding="utf-8")

    s3_dp = """(lang dune 3.25)

(name camavel_driver_s3)
(version 0.1.0)
(generate_opam_files true)
(license MIT)
(authors "George Fernandez and contributors")
(maintainers "opensource@georgebuilds.com")
(homepage "https://georgebuilds.github.io/camavel/")
(documentation "https://georgebuilds.github.io/camavel/")
(bug_reports "https://github.com/georgebuilds/camavel/issues")
(source (github georgebuilds/camavel))

(package
 (name camavel_driver_s3)
 (synopsis "S3 driver overlay for synthetic test")
 (description "Synthetic S3 driver package.")
 (tags ("web" "s3"))
 (depends
  (ocaml (>= 5.5.0))
  dune
  (camavel (= :version))
  (eio (>= 1.6))
  (odoc (and :with-doc (>= 3.0.0)))))
"""
    (repo / "drivers" / "s3").mkdir(parents=True, exist_ok=True)
    (repo / "drivers" / "s3" / "dune-project").write_text(s3_dp, encoding="utf-8")

    # Package dune + .mli + version.ml
    (repo / "packages" / "camavel_shared").mkdir(parents=True, exist_ok=True)
    (repo / "packages" / "camavel_shared" / "dune").write_text(
        "(library (name camavel_shared) (public_name camavel_shared) (modes :standard melange))\n",
        encoding="utf-8",
    )
    (repo / "packages" / "camavel_shared" / "contract.mli").write_text(
        "type 'a t\nval string : string t\n",
        encoding="utf-8",
    )

    (repo / "packages" / "camavel_inertia_melange").mkdir(parents=True, exist_ok=True)
    (repo / "packages" / "camavel_inertia_melange" / "dune").write_text(
        "(library (name camavel_inertia_melange) (public_name camavel_inertia_melange) (modes melange) (libraries camavel_shared melange.js reason-react) (preprocess (pps melange.ppx reason-react-ppx)))\n",
        encoding="utf-8",
    )
    (repo / "packages" / "camavel_inertia_melange" / "inertia.mli").write_text(
        "val version : string\n",
        encoding="utf-8",
    )

    (repo / "packages" / "camavel").mkdir(parents=True, exist_ok=True)
    (repo / "packages" / "camavel" / "dune").write_text(
        "(library (name camavel) (public_name camavel) (libraries camavel_shared eio))\n",
        encoding="utf-8",
    )
    (repo / "packages" / "camavel" / "version.mli").write_text(
        "val current : string\nval release_tag : string\n",
        encoding="utf-8",
    )
    (repo / "packages" / "camavel" / "version.ml").write_text(
        'let fallback_version = "0.1.0"\n'
        'let raw_version_num = "%%VERSION_NUM%%"\n'
        'let raw_commit_id = "%%VCS_COMMIT_ID%%"\n',
        encoding="utf-8",
    )

    (repo / "drivers" / "s3" / "lib").mkdir(parents=True, exist_ok=True)
    (repo / "drivers" / "s3" / "lib" / "dune").write_text(
        "(library (name camavel_driver_s3) (public_name camavel_driver_s3) (libraries camavel eio))\n",
        encoding="utf-8",
    )
    (repo / "drivers" / "s3" / "lib" / "s3.mli").write_text(
        "val sign : string -> string\n",
        encoding="utf-8",
    )

    # Lockfiles
    root_lock = """opam-version: "2.0"
depends: [
  "dune" {= "3.25.0"}
  "eio" {= "1.6"}
  "melange" {= "7.0.1-55" & with-dev-setup}
  "ocaml" {= "5.5.2"}
  "reason-react" {= "0.17.0" & with-dev-setup}
  "reason-react-ppx" {= "0.17.0" & with-dev-setup}
]
"""
    (repo / "camavel.opam.locked").write_text(root_lock, encoding="utf-8")

    s3_lock = """opam-version: "2.0"
depends: [
  "camavel" {= "0.1.0"}
  "dune" {= "3.25.0"}
  "eio" {= "1.6"}
  "ocaml" {= "5.5.2"}
]
"""
    (repo / "drivers" / "s3" / "camavel_driver_s3.opam.locked").write_text(s3_lock, encoding="utf-8")

    # Generate clean .opam files using dune build --build-dir
    b_root = base / "b_root"
    r1 = _run_cmd(
        [
            "dune",
            "build",
            "--root",
            str(repo),
            "--build-dir",
            str(b_root),
            "camavel_shared.opam.generated",
            "camavel_inertia_melange.opam.generated",
            "camavel.opam.generated",
        ],
        cwd=repo,
    )
    assert r1.returncode == 0, f"Synthetic root opam generation failed: {r1.stderr}"
    for name in ("camavel_shared", "camavel_inertia_melange", "camavel"):
        shutil.copyfile(b_root / "default" / f"{name}.opam.generated", repo / f"{name}.opam")

    b_s3 = base / "b_s3"
    r2 = _run_cmd(
        [
            "dune",
            "build",
            "--root",
            str(repo / "drivers" / "s3"),
            "--build-dir",
            str(b_s3),
            "camavel_driver_s3.opam.generated",
        ],
        cwd=repo / "drivers" / "s3",
    )
    assert r2.returncode == 0, f"Synthetic s3 opam generation failed: {r2.stderr}"
    shutil.copyfile(
        b_s3 / "default" / "camavel_driver_s3.opam.generated",
        repo / "drivers" / "s3" / "camavel_driver_s3.opam",
    )

    # Write baseline API surface manifest
    pkgs, _ = discover_packages(repo)
    manifest, _ = build_api_manifest(repo, pkgs)
    mpath = repo / MANIFEST_REL_PATH
    mpath.parent.mkdir(parents=True, exist_ok=True)
    mpath.write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")
    return repo


def run_selftest() -> int:
    start = time.monotonic()
    # Verify version comparator semantics directly
    assert compare_opam_versions("7.0.1-55", "7.1.0") < 0
    assert compare_opam_versions("1.9.9~preview", "1.9.9") < 0
    assert compare_opam_versions("3.25.0", "3.25") > 0
    assert compare_opam_versions("0.10", "0.9") > 0
    assert compare_opam_versions("0.91", "1.0") < 0
    assert compare_opam_versions("1.6", "1.6") == 0

    results: List[Tuple[str, bool, str]] = []

    with tempfile.TemporaryDirectory(prefix="camavel-matrix-selftest-") as tmp:
        base = Path(tmp)
        clean_repo = _build_synthetic_repo(base)

        def clone_repo(label: str) -> Path:
            dst = base / f"case_{label}"
            shutil.copytree(clean_repo, dst)
            return dst

        # Fixture 1: Clean baseline passes all offline checks
        r1 = run_matrix(clean_repo, ALL_CHECKS, skip_opam_solve=True)
        assert r1["ok"] is True, f"Clean baseline failed: {r1['findings']}"
        assert r1["stages"]["dag"]["ppxPackages"] == ["camavel_inertia_melange"]
        results.append(("M1_clean_baseline", True, "all offline checks passed"))

        # Fixture 2: Policy 5 violations (speculative upper bound & missing lower bound)
        repo2 = clone_repo("m2")
        p2 = repo2 / "camavel.opam"
        p2.write_text(
            p2.read_text(encoding="utf-8").replace(
                '"eio" {>= "1.6"}', '"eio" {>= "1.6" & < "1.7"}'
            ),
            encoding="utf-8",
        )
        r2 = run_matrix(repo2, ["bounds"], skip_opam_solve=True)
        assert r2["ok"] is False and any(
            f["code"] == "speculative_upper_bound" for f in r2["findings"]
        ), r2
        p2.write_text(
            p2.read_text(encoding="utf-8").replace(
                '"eio" {>= "1.6" & < "1.7"}', '"eio"'
            ),
            encoding="utf-8",
        )
        r2b = run_matrix(repo2, ["bounds"], skip_opam_solve=True)
        assert r2b["ok"] is False and any(
            f["code"] == "missing_lower_bound" for f in r2b["findings"]
        ), r2b
        results.append(("M2_policy5_bounds", True, "caught speculative_upper_bound and missing_lower_bound"))

        # Fixture 3: Out-of-range lock pin detected by lockfiles
        repo3 = clone_repo("m3")
        l3 = repo3 / "camavel.opam.locked"
        l3.write_text(
            l3.read_text(encoding="utf-8").replace('"eio" {= "1.6"}', '"eio" {= "1.5"}'),
            encoding="utf-8",
        )
        r3 = run_matrix(repo3, ["lockfiles"], skip_opam_solve=True)
        assert r3["ok"] is False and any(
            f["code"] == "locked_version_out_of_bounds" for f in r3["findings"]
        ), r3
        results.append(("M3_out_of_range_lock_pin", True, "caught locked_version_out_of_bounds"))

        # Fixture 4: Cross-lockfile version skew detected by lockfiles
        repo4 = clone_repo("m4")
        l4 = repo4 / "drivers" / "s3" / "camavel_driver_s3.opam.locked"
        l4.write_text(
            l4.read_text(encoding="utf-8").replace('"eio" {= "1.6"}', '"eio" {= "1.6.1"}'),
            encoding="utf-8",
        )
        r4 = run_matrix(repo4, ["lockfiles"], skip_opam_solve=True)
        assert r4["ok"] is False and r4["summary"]["sharedLockParityMismatches"] == 1, r4
        results.append(("M4_cross_lockfile_skew", True, "caught lockfile_parity_mismatch"))

        # Fixture 5: Internal DAG cycle detected by dag
        repo5 = clone_repo("m5")
        p5 = repo5 / "camavel_shared.opam"
        p5.write_text(
            p5.read_text(encoding="utf-8").replace(
                '"dune" {>= "3.25"}\n',
                '"dune" {>= "3.25"}\n  "camavel" {= version}\n',
            ),
            encoding="utf-8",
        )
        r5 = run_matrix(repo5, ["dag"], skip_opam_solve=True)
        assert r5["ok"] is False and any(
            f["code"] == "dependency_cycle" for f in r5["findings"]
        ), r5
        results.append(("M5_dag_cycle", True, "caught dependency_cycle"))

        # Fixture 6: Server PPX leak detected by dag
        repo6 = clone_repo("m6")
        d6 = repo6 / "packages" / "camavel" / "dune"
        d6.write_text(
            "(library (name camavel) (public_name camavel) (libraries camavel_shared eio) (preprocess (pps reason-react-ppx)))\n",
            encoding="utf-8",
        )
        r6 = run_matrix(repo6, ["dag"], skip_opam_solve=True)
        assert r6["ok"] is False and any(
            f["code"] == "server_ppx_forbidden" for f in r6["findings"]
        ), r6
        results.append(("M6_server_ppx_leak", True, "caught server_ppx_forbidden"))

        # Fixture 7: .opam drift from dune-project detected by sync
        repo7 = clone_repo("m7")
        p7 = repo7 / "camavel_shared.opam"
        p7.write_text(p7.read_text(encoding="utf-8") + "\n# drifted\n", encoding="utf-8")
        r7 = run_matrix(repo7, ["sync"], skip_opam_solve=True)
        assert r7["ok"] is False and any(
            f["code"] == "opam_out_of_sync" for f in r7["findings"]
        ), r7
        results.append(("M7_opam_drift", True, "caught opam_out_of_sync"))

        # Fixture 8: W47 trailing-period synopsis lint error detected by lint
        repo8 = clone_repo("m8")
        p8 = repo8 / "camavel_shared.opam"
        p8.write_text(
            p8.read_text(encoding="utf-8").replace(
                'synopsis: "Shared Stdlib contracts for synthetic test"',
                'synopsis: "Shared Stdlib contracts for synthetic test."',
            ),
            encoding="utf-8",
        )
        r8 = run_matrix(repo8, ["lint"], skip_opam_solve=True)
        assert r8["ok"] is False and any(
            f["code"] in {"opam_lint_failed", "synopsis_trailing_period"} for f in r8["findings"]
        ), r8
        results.append(("M8_w47_lint_failure", True, "caught W47 trailing-period synopsis"))

        # Fixture 9: Public .mli declaration removal detected by api-surface
        repo9 = clone_repo("m9")
        m9 = repo9 / "packages" / "camavel_shared" / "contract.mli"
        m9.write_text("type 'a t\n", encoding="utf-8")
        r9 = run_matrix(repo9, ["api-surface"], skip_opam_solve=True)
        assert r9["ok"] is False and any(
            f["code"] == "removed_declaration" for f in r9["findings"]
        ), r9
        results.append(("M9_mli_removal", True, "caught removed_declaration"))

        # Fixture 10: Unannotated tag fails dune subst while annotated tag passes
        res_unannot = check_subst(clean_repo, "0.1.0", annotated_tag=False)
        res_annot = check_subst(clean_repo, "0.1.0", annotated_tag=True)
        assert res_unannot["ok"] is False, f"Unannotated tag unexpectedly passed: {res_unannot}"
        assert res_annot["ok"] is True and res_annot["substitutedVersion"] == "0.1.0" and res_annot["commitHexLength"] == 40, res_annot
        results.append(("M10_annotated_vs_unannotated_subst", True, "unannotated rejected, annotated passed"))

    elapsed = time.monotonic() - start
    for name, ok, note in results:
        status = "PASS" if ok else "FAIL"
        print(f"[{status}] {name}: {note}")
    print(f"check-opam-matrix selftest passed: {len(results)}/10 fixtures in {elapsed:.2f}s")
    return 0


def main(argv: Sequence[str]) -> int:
    parser = argparse.ArgumentParser(
        description="Verify Camavel opam packaging, SemVer bounds, lockfile parity, API surface, and installability."
    )
    parser.add_argument("--selftest", action="store_true", help="Run 10 offline synthetic fixtures.")
    parser.add_argument("--repo", default=".", help="Repository root path (default: .).")
    parser.add_argument(
        "--only",
        default="",
        help=f"Run only one or comma-separated checks from: {', '.join(ALL_CHECKS)}",
    )
    parser.add_argument(
        "--skip-opam-solve",
        action="store_true",
        help="Skip OPAMREADONLY=1 opam install dry-run checks.",
    )
    parser.add_argument("--json", action="store_true", help="Emit schemaVersion 1 JSON on stdout.")
    parser.add_argument("--json-out", default="", help="Optional path to write JSON report.")
    parser.add_argument(
        "--write-baseline",
        action="store_true",
        help=f"Write {MANIFEST_REL_PATH} from the live workspace .mli files and exit.",
    )
    args = parser.parse_args(argv)

    if args.selftest:
        return run_selftest()

    repo = Path(args.repo).resolve()
    if not repo.is_dir():
        _refuse(f"Repository path does not exist: {repo}")

    if args.write_baseline:
        pkgs, _ = discover_packages(repo)
        manifest, total_mlis = build_api_manifest(repo, pkgs)
        out_path = repo / MANIFEST_REL_PATH
        out_path.parent.mkdir(parents=True, exist_ok=True)
        out_path.write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")
        print(
            f"Wrote {MANIFEST_REL_PATH}: {len(pkgs)} packages, {total_mlis} public .mli files (v{manifest['releaseVersion']})"
        )
        return 0

    if args.only:
        selected = [tok.strip() for tok in args.only.split(",") if tok.strip()]
        invalid = [tok for tok in selected if tok not in ALL_CHECKS]
        if invalid:
            _refuse(f"Unknown --only value(s): {', '.join(invalid)}. Expected one of: {', '.join(ALL_CHECKS)}")
    else:
        selected = list(ALL_CHECKS)

    report = run_matrix(repo, selected, skip_opam_solve=args.skip_opam_solve)

    if args.json_out:
        out_file = Path(args.json_out)
        out_file.parent.mkdir(parents=True, exist_ok=True)
        out_file.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")

    if args.json:
        print(json.dumps(report, indent=2))
    else:
        s = report["summary"]
        print(
            f"check-opam-matrix: ok={report['ok']} packages={s['packageCount']} "
            f"(core={s['corePackageCount']}, drivers={s['driverPackageCount']}) "
            f"locks=({s['lockedDefaultCount']},{s['lockedS3Count']},{s['lockedSmtpCount']}) "
            f"mlis={s['mliFileCount']} findings={s['findingCount']}"
        )
        for finding in report["findings"]:
            print(f"  [{finding['stage']}:{finding['code']}] {finding['message']}")

    return 0 if report["ok"] else 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
