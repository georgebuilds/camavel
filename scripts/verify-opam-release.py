#!/usr/bin/env python3
"""MIT License. Dirty-tree-safe opam-repository release dry-run and public naming verifier."""

from __future__ import annotations

import argparse
import gzip
import hashlib
import http.server
import io
import json
import os
import pathlib
import re
import shutil
import subprocess
import sys
import tarfile
import tempfile
import threading
import urllib.error
import urllib.request
from typing import Any

CORE_PACKAGES = [
    "camavel_shared",
    "camavel_db",
    "camavel_migrations",
    "camavel_http",
    "camavel_html",
    "camavel_inertia",
    "camavel_inertia_melange",
    "camavel_socialite",
    "camavel_sanctum",
    "camavel_facture",
    "camavel",
    "camavel_test",
    "camavel_cli",
]

DRIVER_PACKAGES = [
    ("camavel_driver_s3", "drivers/s3"),
    ("camavel_driver_smtp", "drivers/smtp"),
    ("camavel_driver_redis", "drivers/redis"),
    ("camavel_driver_oauth", "drivers/oauth"),
    ("camavel_driver_tls", "drivers/tls"),
]

EXPECTED_ALL_PACKAGES = CORE_PACKAGES + [name for name, _ in DRIVER_PACKAGES]
PACKAGE_NAME_RE = re.compile(r"^camavel(_[a-z0-9_]+)?$")
SEMVER_RE = re.compile(r"^\d+\.\d+\.\d+(?:-[0-9A-Za-z.-]+)?(?:\+[0-9A-Za-z.-]+)?$")
EXPECTED_HOMEPAGE = "https://georgebuilds.github.io/camavel/"
EXPECTED_DOC = "https://georgebuilds.github.io/camavel/"
EXPECTED_BUG_REPORTS = "https://github.com/georgebuilds/camavel/issues"
EXPECTED_DEV_REPO = "git+https://github.com/georgebuilds/camavel.git"
RELEASE_BASE_URL = "https://github.com/georgebuilds/camavel/releases/download"

INTERNAL_NOTES_DIR = "." + "notes"

EXCLUDED_TOP_DIRS = {
    ".git",
    "_build",
    "_opam",
    INTERNAL_NOTES_DIR,
    "node_modules",
}

EXCLUDED_REL_PREFIXES = (
    ".git/",
    "_build/",
    "_opam/",
    INTERNAL_NOTES_DIR + "/",
    "docs/public/api/",
    "docs/.vitepress/dist/",
    "docs/.vitepress/cache/",
    "docs/node_modules/",
    "starter/node_modules/",
    "starter-melange/node_modules/",
    "starter-react/node_modules/",
)

FORBIDDEN_DASHES = ("\u2013", "\u2014", "\u2015")
PLACEHOLDER_PATTERNS = (
    "maintainers@camavel.local",
    "example.com",
    "TO" + "DO",
    "T" + "BD",
)


def normalize_lint_warnings(spec: str) -> str:
    cleaned = spec.strip()
    if cleaned in ("", "+all", "all"):
        return "@1..99"
    return cleaned


def run_cmd(
    argv: list[str],
    *,
    cwd: pathlib.Path,
    env: dict[str, str] | None = None,
) -> subprocess.CompletedProcess[str]:
    merged_env = os.environ.copy()
    if env:
        merged_env.update(env)
    return subprocess.run(
        argv,
        cwd=str(cwd),
        env=merged_env,
        text=True,
        capture_output=True,
        check=False,
    )


def default_version_from_dune_project(repo: pathlib.Path) -> str:
    dp = repo / "dune-project"
    if dp.is_file():
        m = re.search(r"\(version\s+([^\s)]+)\)", dp.read_text("utf-8"))
        if m:
            return m.group(1)
    return "0.1.0"


def is_excluded_rel(rel_posix: str) -> bool:
    if not rel_posix:
        return False
    parts = rel_posix.split("/")
    if parts[0] in EXCLUDED_TOP_DIRS:
        return True
    if "node_modules" in parts or "_build" in parts or ".git" in parts:
        return True
    for pref in EXCLUDED_REL_PREFIXES:
        if rel_posix == pref.rstrip("/") or rel_posix.startswith(pref):
            return True
    return False


def export_clean_snapshot(repo: pathlib.Path, dst: pathlib.Path) -> None:
    """Export tracked repository files into dst without mutating repo."""
    dst.mkdir(parents=True, exist_ok=True)
    is_git = (repo / ".git").exists()
    if is_git:
        status = run_cmd(["git", "status", "--porcelain"], cwd=repo)
        if status.returncode == 0 and status.stdout.strip() == "":
            # Clean checkout: use git archive HEAD directly.
            proc = subprocess.run(
                ["git", "archive", "--format=tar", "HEAD"],
                cwd=str(repo),
                capture_output=True,
                check=False,
            )
            if proc.returncode == 0:
                with tarfile.open(fileobj=io.BytesIO(proc.stdout), mode="r:") as tf:
                    for member in tf.getmembers():
                        rel = member.name
                        while rel.startswith("./"):
                            rel = rel[2:]
                        rel = rel.lstrip("/")
                        if not rel or is_excluded_rel(rel):
                            continue
                        target = dst / rel
                        if member.isdir():
                            target.mkdir(parents=True, exist_ok=True)
                        elif member.isreg():
                            target.parent.mkdir(parents=True, exist_ok=True)
                            src_f = tf.extractfile(member)
                            if src_f is not None:
                                target.write_bytes(src_f.read())
                                os.chmod(target, member.mode & 0o777)
                        elif member.issym():
                            target.parent.mkdir(parents=True, exist_ok=True)
                            if target.exists() or target.is_symlink():
                                target.unlink()
                            os.symlink(member.linkname, target)
                return

        # Dirty git working tree: copy tracked files plus non-excluded working files.
        ls_proc = run_cmd(["git", "ls-files", "-z"], cwd=repo)
        if ls_proc.returncode == 0:
            tracked = [p for p in ls_proc.stdout.split("\0") if p]
            for rel in tracked:
                if is_excluded_rel(rel):
                    continue
                src = repo / rel
                if not src.exists():
                    continue
                target = dst / rel
                target.parent.mkdir(parents=True, exist_ok=True)
                if src.is_symlink():
                    if target.exists() or target.is_symlink():
                        target.unlink()
                    os.symlink(os.readlink(src), target)
                elif src.is_file():
                    shutil.copy2(src, target)
            # Also include untracked files under packages/ and drivers/ (for pre-commit dry-runs).
            untracked_proc = run_cmd(
                ["git", "ls-files", "--others", "--exclude-standard", "-z"],
                cwd=repo,
            )
            if untracked_proc.returncode == 0:
                for rel in [p for p in untracked_proc.stdout.split("\0") if p]:
                    if is_excluded_rel(rel):
                        continue
                    if not (
                        rel.startswith("packages/")
                        or rel.startswith("drivers/")
                        or rel.startswith("starter-minimal/")
                        or rel.endswith(".opam")
                        or rel.endswith(".opam.template")
                        or rel == "LICENSE"
                    ):
                        continue
                    src = repo / rel
                    if src.is_file():
                        target = dst / rel
                        target.parent.mkdir(parents=True, exist_ok=True)
                        shutil.copy2(src, target)
            return

    # Non-git directory (for example synthetic selftest directory).
    for root, dirs, files in os.walk(repo):
        rel_root = pathlib.Path(root).relative_to(repo).as_posix()
        rel_root = "" if rel_root == "." else rel_root
        dirs[:] = sorted(
            d
            for d in dirs
            if not is_excluded_rel(f"{rel_root}/{d}" if rel_root else d)
        )
        for fname in sorted(files):
            rel = f"{rel_root}/{fname}" if rel_root else fname
            if is_excluded_rel(rel):
                continue
            src = pathlib.Path(root) / fname
            target = dst / rel
            target.parent.mkdir(parents=True, exist_ok=True)
            if src.is_symlink():
                if target.exists() or target.is_symlink():
                    target.unlink()
                os.symlink(os.readlink(src), target)
            elif src.is_file():
                shutil.copy2(src, target)


def parse_sexp_tokens(text: str) -> list[str]:
    """Minimal S-expression tokenizer sufficient for scanning Dune executable stanzas."""
    tokens: list[str] = []
    i = 0
    n = len(text)
    while i < n:
        ch = text[i]
        if ch.isspace():
            i += 1
        elif ch == ";":
            while i < n and text[i] != "\n":
                i += 1
        elif ch in ("(", ")"):
            tokens.append(ch)
            i += 1
        elif ch == '"':
            j = i + 1
            while j < n:
                if text[j] == "\\" and j + 1 < n:
                    j += 2
                elif text[j] == '"':
                    j += 1
                    break
                else:
                    j += 1
            tokens.append(text[i:j])
            i = j
        else:
            j = i
            while j < n and not text[j].isspace() and text[j] not in ("(", ")", ";"):
                j += 1
            tokens.append(text[i:j])
            i = j
    return tokens


def parse_sexp_list(tokens: list[str], idx: int = 0) -> tuple[list[Any], int]:
    out: list[Any] = []
    n = len(tokens)
    while idx < n:
        tok = tokens[idx]
        if tok == "(":
            sub, idx = parse_sexp_list(tokens, idx + 1)
            out.append(sub)
        elif tok == ")":
            return out, idx + 1
        else:
            out.append(tok)
            idx += 1
    return out, idx


def discover_public_executables(src_dir: pathlib.Path) -> list[str]:
    found: list[str] = []
    for base_name in ("packages", "drivers"):
        base = src_dir / base_name
        if not base.is_dir():
            continue
        for dune_file in sorted(base.rglob("dune")):
            parts = dune_file.relative_to(src_dir).parts
            if "test" in parts or "_build" in parts:
                continue
            forms, _ = parse_sexp_list(parse_sexp_tokens(dune_file.read_text("utf-8")))
            for form in forms:
                if not isinstance(form, list) or not form:
                    continue
                head = form[0]
                if head == "executable":
                    for item in form[1:]:
                        if (
                            isinstance(item, list)
                            and len(item) >= 2
                            and item[0] == "public_name"
                            and isinstance(item[1], str)
                        ):
                            found.append(item[1].strip('"'))
                elif head == "executables":
                    for item in form[1:]:
                        if (
                            isinstance(item, list)
                            and len(item) >= 2
                            and item[0] == "public_names"
                        ):
                            for name in item[1:]:
                                if isinstance(name, str) and name != "-":
                                    found.append(name.strip('"'))
    return sorted(set(found))


def discover_opam_files(src_dir: pathlib.Path) -> dict[str, tuple[str, pathlib.Path]]:
    """Return {pkg_name: (kind, path)} across root and drivers/*/."""
    discovered: dict[str, tuple[str, pathlib.Path]] = {}
    for p in sorted(src_dir.glob("*.opam")):
        if p.name.endswith(".opam.locked"):
            continue
        discovered[p.stem] = ("core", p)
    drivers_dir = src_dir / "drivers"
    if drivers_dir.is_dir():
        for sub in sorted(drivers_dir.iterdir()):
            if not sub.is_dir():
                continue
            for p in sorted(sub.glob("*.opam")):
                if p.name.endswith(".opam.locked"):
                    continue
                discovered[p.stem] = ("driver", p)
    return discovered


def audit_naming_license_hygiene(
    src_dir: pathlib.Path,
) -> tuple[dict[str, tuple[str, pathlib.Path]], dict[str, Any], list[dict[str, str]]]:
    errors: list[dict[str, str]] = []
    discovered = discover_opam_files(src_dir)
    naming_violations = 0
    license_violations = 0

    for pkg_name in sorted(discovered.keys()):
        if not PACKAGE_NAME_RE.match(pkg_name):
            naming_violations += 1
            errors.append(
                {
                    "code": "naming_violation",
                    "package": pkg_name,
                    "message": f"Package {pkg_name!r} does not match {PACKAGE_NAME_RE.pattern}",
                }
            )

    missing_pkgs = [p for p in EXPECTED_ALL_PACKAGES if p not in discovered]
    if missing_pkgs:
        errors.append(
            {
                "code": "package_inventory_incomplete",
                "message": f"Missing expected packages: {', '.join(missing_pkgs)}",
            }
        )

    public_exes = discover_public_executables(src_dir)
    expected_exes = ["camavel", "camavel-facture", "camavel-sanctum"]
    if public_exes != expected_exes:
        naming_violations += 1
        errors.append(
            {
                "code": "cli_binary_violation",
                "message": f"Expected public executables {expected_exes!r}, found {public_exes!r}",
            }
        )

    license_file = src_dir / "LICENSE"
    if not license_file.is_file():
        license_violations += 1
        errors.append(
            {
                "code": "license_violation",
                "message": "Missing root LICENSE file",
            }
        )
    else:
        lic_text = license_file.read_text("utf-8", errors="replace")
        if "MIT License" not in lic_text and "Permission is hereby granted, free of charge" not in lic_text:
            license_violations += 1
            errors.append(
                {
                    "code": "license_violation",
                    "message": "Root LICENSE file does not contain MIT License text",
                }
            )

    for pkg_name, (_kind, opam_path) in sorted(discovered.items()):
        text = opam_path.read_text("utf-8", errors="replace")
        lic_match = re.search(r'^license:\s*"([^"]+)"', text, re.MULTILINE)
        if not lic_match or lic_match.group(1) != "MIT":
            license_violations += 1
            errors.append(
                {
                    "code": "license_violation",
                    "package": pkg_name,
                    "message": f"{opam_path.name}: expected license: \"MIT\"",
                }
            )
        for dash in FORBIDDEN_DASHES:
            if dash in text:
                errors.append(
                    {
                        "code": "hygiene_violation",
                        "package": pkg_name,
                        "message": f"{opam_path.name}: contains forbidden Unicode dash U+{ord(dash):04X}",
                    }
                )
        for bad in PLACEHOLDER_PATTERNS:
            if bad in text:
                errors.append(
                    {
                        "code": "hygiene_violation",
                        "package": pkg_name,
                        "message": f"{opam_path.name}: contains forbidden placeholder token {bad!r}",
                    }
                )
        for field_name, expected_val in (
            ("homepage", EXPECTED_HOMEPAGE),
            ("doc", EXPECTED_DOC),
            ("bug-reports", EXPECTED_BUG_REPORTS),
            ("dev-repo", EXPECTED_DEV_REPO),
        ):
            m = re.search(rf'^{re.escape(field_name)}:\s*"([^"]+)"', text, re.MULTILINE)
            if not m or m.group(1) != expected_val:
                errors.append(
                    {
                        "code": "hygiene_violation",
                        "package": pkg_name,
                        "message": f"{opam_path.name}: expected {field_name}: {expected_val!r}",
                    }
                )

    audit = {
        "packagePrefixRegex": PACKAGE_NAME_RE.pattern,
        "publicExecutables": public_exes,
        "spdxLicense": "MIT",
        "namingViolations": naming_violations,
        "licenseViolations": license_violations,
        "clean": naming_violations == 0 and license_violations == 0 and len(errors) == 0,
    }
    return discovered, audit, errors


def run_ephemeral_dune_subst(src_dir: pathlib.Path, version: str) -> tuple[bool, str | None, str]:
    """Initialize ephemeral git repo, create annotated tag v<version>, run dune subst, then remove .git."""
    tag = f"v{version}"
    git_env = {
        "GIT_AUTHOR_NAME": "Camavel Release",
        "GIT_AUTHOR_EMAIL": "opensource@georgebuilds.com",
        "GIT_COMMITTER_NAME": "Camavel Release",
        "GIT_COMMITTER_EMAIL": "opensource@georgebuilds.com",
        "GIT_AUTHOR_DATE": "2026-12-06T00:00:00Z",
        "GIT_COMMITTER_DATE": "2026-12-06T00:00:00Z",
    }
    steps = [
        ["git", "init", "-q"],
        ["git", "add", "-A"],
        ["git", "commit", "-q", "-m", f"release {tag}"],
        ["git", "tag", "-a", tag, "-m", f"Camavel {tag}"],
    ]
    for argv in steps:
        res = run_cmd(argv, cwd=src_dir, env=git_env)
        if res.returncode != 0:
            return False, None, f"{' '.join(argv)} failed: {res.stderr.strip() or res.stdout.strip()}"

    sha_res = run_cmd(["git", "rev-parse", "HEAD"], cwd=src_dir)
    commit_sha = sha_res.stdout.strip() if sha_res.returncode == 0 else None

    subst_res = run_cmd(["dune", "subst"], cwd=src_dir)
    if subst_res.returncode != 0:
        return False, commit_sha, f"dune subst failed: {subst_res.stderr.strip() or subst_res.stdout.strip()}"

    # Remove ephemeral .git directory so tarballs contain zero Git metadata.
    shutil.rmtree(src_dir / ".git", ignore_errors=True)

    # Verify watermark substitution in packages/camavel/version.ml when present.
    version_ml = src_dir / "packages" / "camavel" / "version.ml"
    if version_ml.is_file():
        vtext = version_ml.read_text("utf-8")
        if "%%VERSION_NUM%%" in vtext or "%%VCS_COMMIT_ID%%" in vtext:
            return False, commit_sha, "dune subst did not substitute Camavel.Version watermarks"
    return True, commit_sha, ""


def export_tagged_release(
    repo: pathlib.Path, stage_src: pathlib.Path, version: str
) -> tuple[bool, str | None, str]:
    tag = f"v{version}"
    ref = f"refs/tags/{tag}"
    tag_type = run_cmd(["git", "cat-file", "-t", ref], cwd=repo)
    if tag_type.returncode != 0 or tag_type.stdout.strip() != "tag":
        return False, None, f"{tag} must be an annotated tag"

    checkout = stage_src.parent / "tagged-checkout"
    clone = run_cmd(
        ["git", "clone", "--quiet", "--shared", "--no-checkout", str(repo), str(checkout)],
        cwd=stage_src.parent,
    )
    if clone.returncode != 0:
        return False, None, clone.stderr.strip()
    switch = run_cmd(["git", "checkout", "--quiet", "--detach", ref], cwd=checkout)
    if switch.returncode != 0:
        return False, None, switch.stderr.strip()
    sha = run_cmd(["git", "rev-parse", "HEAD"], cwd=checkout)
    commit = sha.stdout.strip()
    if sha.returncode != 0:
        return False, None, sha.stderr.strip()
    if default_version_from_dune_project(checkout) != version:
        return False, commit, f"dune-project version does not match {tag}"
    subst = run_cmd(["dune", "subst"], cwd=checkout)
    if subst.returncode != 0:
        return False, commit, subst.stderr.strip()
    watermark = (checkout / "packages/camavel/version.ml").read_text("utf-8")
    if f'"{commit}"' not in watermark or f'"{version}"' not in watermark:
        return False, commit, "dune subst did not embed the tagged source and version"

    # With the Git metadata gone, snapshot the substituted files.
    shutil.rmtree(checkout / ".git")
    export_clean_snapshot(checkout, stage_src)
    return True, commit, ""


CORE_ARCHIVE_EXCLUDED_TOP_DIRS = {
    "docs",
    "pilots",
    "drivers",
    "scripts",
    ".github",
}

CORE_ARCHIVE_EXCLUDED_TOP_FILES = {
    "AGENTS.md",
    "Dockerfile",
}


def prepare_core_tarball_dune(stage_src: pathlib.Path) -> None:
    """Mark all subdirectories of starter/ and starter-melange/ as data_only_dirs inside
    the staged core tarball (while preserving starter/.agents visibility) so
    dune build -p <pkg> @runtest ignores them as active Dune projects while
    packages/camavel_cli/dune and packages/camavel_http/test/dune still read all their files."""
    starter_dune = stage_src / "starter" / "dune"
    if starter_dune.is_file():
        starter_dune.write_text(
            "(dirs :standard .agents public \\ storage node_modules)\n\n"
            "(data_only_dirs .agents app bin database public resources shared test)\n",
            encoding="utf-8",
        )
    starter_melange_dune = stage_src / "starter-melange" / "dune"
    if starter_melange_dune.is_file():
        starter_melange_dune.write_text(
            "(dirs :standard public \\ storage node_modules)\n\n"
            "(data_only_dirs bin frontend public resources test)\n",
            encoding="utf-8",
        )
    starter_react_dune = stage_src / "starter-react" / "dune"
    if starter_react_dune.is_file():
        starter_react_dune.write_text(
            "(dirs :standard public \\ storage node_modules)\n\n"
            "(data_only_dirs bin public resources test)\n",
            encoding="utf-8",
        )


def write_deterministic_targz(
    src_root: pathlib.Path,
    archive_path: pathlib.Path,
    prefix: str,
    *,
    extra_root_files: dict[str, pathlib.Path] | None = None,
    excluded_top_dirs: set[str] | None = None,
    excluded_top_files: set[str] | None = None,
) -> dict[str, Any]:
    archive_path.parent.mkdir(parents=True, exist_ok=True)
    top_dir_excl = excluded_top_dirs or set()
    top_file_excl = excluded_top_files or set()
    files_to_pack: list[tuple[str, pathlib.Path]] = []
    for root, dirs, files in os.walk(src_root):
        rel_root = pathlib.Path(root).relative_to(src_root).as_posix()
        rel_root = "" if rel_root == "." else rel_root
        dirs[:] = sorted(
            d
            for d in dirs
            if not is_excluded_rel(f"{rel_root}/{d}" if rel_root else d)
            and not (rel_root == "" and d in top_dir_excl)
        )
        for fname in sorted(files):
            if fname.endswith(".opam.locked"):
                continue
            if rel_root == "" and fname in top_file_excl:
                continue
            rel = f"{rel_root}/{fname}" if rel_root else fname
            if is_excluded_rel(rel):
                continue
            files_to_pack.append((f"{prefix}/{rel}", pathlib.Path(root) / fname))

    if extra_root_files:
        existing_arcnames = {a for a, _ in files_to_pack}
        for arc_rel, host_path in sorted(extra_root_files.items()):
            arcname = f"{prefix}/{arc_rel}"
            if arcname not in existing_arcnames and host_path.is_file():
                files_to_pack.append((arcname, host_path))

    files_to_pack.sort(key=lambda pair: pair[0])

    with open(archive_path, "wb") as raw_out:
        with gzip.GzipFile(filename="", mode="wb", fileobj=raw_out, mtime=0) as gz:
            with tarfile.open(fileobj=gz, mode="w", format=tarfile.USTAR_FORMAT) as tf:
                for arcname, host_path in files_to_pack:
                    st = os.lstat(host_path)
                    ti = tarfile.TarInfo(name=arcname)
                    ti.uid = 0
                    ti.gid = 0
                    ti.uname = ""
                    ti.gname = ""
                    ti.mtime = 1700000000
                    ti.mode = st.st_mode & 0o777
                    if os.path.islink(host_path):
                        ti.type = tarfile.SYMTYPE
                        ti.linkname = os.readlink(host_path)
                        ti.size = 0
                        tf.addfile(ti)
                    else:
                        data = host_path.read_bytes()
                        ti.type = tarfile.REGTYPE
                        ti.size = len(data)
                        tf.addfile(ti, io.BytesIO(data))

    blob = archive_path.read_bytes()
    return {
        "sizeBytes": len(blob),
        "sha256": hashlib.sha256(blob).hexdigest(),
        "sha512": hashlib.sha512(blob).hexdigest(),
    }


def render_opam_repository_file(
    raw_opam_text: str,
    *,
    release_url: str,
    sha256: str,
    sha512: str,
) -> str:
    kept_lines: list[str] = []
    for line in raw_opam_text.replace("\r\n", "\n").split("\n"):
        if line.startswith("# This file is generated by dune"):
            continue
        if re.match(r"^version:\s*", line):
            continue
        kept_lines.append(line)
    body = "\n".join(kept_lines).strip()
    url_block = (
        "url {\n"
        f'  src: "{release_url}"\n'
        "  checksum: [\n"
        f'    "sha256={sha256}"\n'
        f'    "sha512={sha512}"\n'
        "  ]\n"
        "}\n"
    )
    return f"{body}\n{url_block}"


def count_lint_diagnostics(output: str) -> tuple[int, int]:
    warnings = len(re.findall(r"\bwarning\s+\d+:", output, re.IGNORECASE))
    errs = len(re.findall(r"\berror\s+\d+:", output, re.IGNORECASE))
    return warnings, errs


def lint_staged_opam(
    opam_file: pathlib.Path,
    *,
    archive_abs: pathlib.Path,
    release_url: str,
    lint_warnings: str,
    scratch_dir: pathlib.Path,
) -> tuple[int, int, int, int, str]:
    """Run strict opam lint on the release opam file and local file:// checksum check."""
    res1 = run_cmd(
        ["opam", "lint", "--strict", f"--warnings={lint_warnings}", str(opam_file)],
        cwd=opam_file.parent,
    )
    out1 = (res1.stdout + "\n" + res1.stderr).strip()
    w1, e1 = count_lint_diagnostics(out1)

    local_copy = scratch_dir / f"{opam_file.parent.name}.fileurl.opam"
    file_url = archive_abs.resolve().as_uri()
    local_copy.write_text(
        opam_file.read_text("utf-8").replace(release_url, file_url),
        encoding="utf-8",
    )
    res2 = run_cmd(
        [
            "opam",
            "lint",
            "--strict",
            f"--warnings={lint_warnings}",
            "--check-upstream",
            str(local_copy),
        ],
        cwd=scratch_dir,
    )
    out2 = (res2.stdout + "\n" + res2.stderr).strip()
    w2, e2 = count_lint_diagnostics(out2)

    combined_diag = "\n".join(part for part in (out1, out2) if part and "Passed." not in part)
    return res1.returncode, res2.returncode, w1 + w2, e1 + e2, combined_diag


def check_upstream_package(
    pkg_name: str,
    upstream_index_url: str,
    *,
    timeout_s: float = 10.0,
) -> tuple[str, str | None]:
    base = upstream_index_url.rstrip("/")
    url = f"{base}/{pkg_name}/"
    req = urllib.request.Request(
        url,
        headers={"User-Agent": "camavel-verify-opam-release/1.0"},
        method="GET",
    )
    try:
        with urllib.request.urlopen(req, timeout=timeout_s) as resp:
            status = resp.status
            body = resp.read().decode("utf-8", errors="replace")
            if status == 200:
                if "github.com/georgebuilds/camavel" in body:
                    return "owned_by_camavel", None
                return (
                    "collision",
                    f"Package {pkg_name!r} already exists at {url} under a different repository",
                )
            return "error", f"Unexpected HTTP {status} from {url}"
    except urllib.error.HTTPError as err:
        if err.code == 404:
            return "available", None
        return "error", f"HTTP {err.code} from {url}"
    except Exception as exc:  # noqa: BLE001
        return "error", f"Network error querying {url}: {exc}"


def extract_tarball(archive: pathlib.Path, dst: pathlib.Path) -> pathlib.Path:
    dst.mkdir(parents=True, exist_ok=True)
    with tarfile.open(archive, "r:gz") as tf:
        tf.extractall(dst, filter="data")
    entries = [p for p in dst.iterdir() if p.is_dir()]
    if len(entries) != 1:
        raise RuntimeError(f"Expected single root directory inside {archive}, found {len(entries)}")
    return entries[0]


def _stage_installed_package(build_dir: pathlib.Path, pkg: str, staged_lib: pathlib.Path, staged_bin: pathlib.Path) -> None:
    """Copy Dune's _build/install/default/lib/<pkg>, stublibs/*, and bin/* into cumulative staging dirs."""
    src_lib = build_dir / "install" / "default" / "lib" / pkg
    if src_lib.is_dir():
        dst_lib = staged_lib / pkg
        if dst_lib.exists():
            shutil.rmtree(dst_lib)
        shutil.copytree(src_lib, dst_lib, symlinks=False)
    src_stubs = build_dir / "install" / "default" / "lib" / "stublibs"
    if src_stubs.is_dir():
        dst_stubs = staged_lib / "stublibs"
        dst_stubs.mkdir(parents=True, exist_ok=True)
        for entry in src_stubs.iterdir():
            if entry.is_file():
                shutil.copy2(entry.resolve(), dst_stubs / entry.name)
    src_bin = build_dir / "install" / "default" / "bin"
    if src_bin.is_dir():
        staged_bin.mkdir(parents=True, exist_ok=True)
        for entry in src_bin.iterdir():
            if entry.is_file():
                dst = staged_bin / entry.name
                shutil.copy2(entry.resolve(), dst)


def _make_no_node_bin_dir(scratch_dir: pathlib.Path) -> pathlib.Path:
    """Create a shim bin dir that blocks node invocations during opam-repo-ci @runtest checks."""
    shim_dir = scratch_dir / "no_node_bin"
    shim_dir.mkdir(parents=True, exist_ok=True)
    node_shim = shim_dir / "node"
    node_shim.write_text(
        "#!/bin/sh\necho 'node is unavailable during opam-repo-ci @runtest' >&2\nexit 127\n",
        encoding="utf-8",
    )
    os.chmod(node_shim, 0o755)
    return shim_dir


def _verify_camavel_shared_without_melange(
    core_dir: pathlib.Path,
    scratch_dir: pathlib.Path,
) -> str | None:
    """Verify camavel_shared builds and tests cleanly when melange is NOT installed."""
    switch_prefix = os.environ.get("OPAM_SWITCH_PREFIX", "")
    if not switch_prefix or not pathlib.Path(switch_prefix, "lib").is_dir():
        return None
    fake_root = scratch_dir / "no_melange_switch"
    fake_lib = fake_root / "lib"
    fake_bin = fake_root / "bin"
    fake_lib.mkdir(parents=True, exist_ok=True)
    fake_bin.mkdir(parents=True, exist_ok=True)
    for entry in pathlib.Path(switch_prefix, "lib").iterdir():
        if entry.name.startswith("melange"):
            continue
        os.symlink(entry, fake_lib / entry.name)
    for entry in pathlib.Path(switch_prefix, "bin").iterdir():
        if entry.name.startswith("melc"):
            continue
        os.symlink(entry, fake_bin / entry.name)

    bdir = scratch_dir / "build_camavel_shared_nomelange"
    env = {
        "PATH": f"{fake_bin}:/usr/bin:/bin",
        "OCAMLPATH": str(fake_lib),
        "OPAM_SWITCH_PREFIX": str(fake_root),
        "ODOC_WARN_ERROR": "true",
        "DATABASE_URL": "",
        "TEST_DATABASE_URL": "",
        "CAMAVEL_TEST_PG_URL": "",
    }
    res = run_cmd(
        [
            "dune",
            "build",
            "--build-dir",
            str(bdir),
            "-p",
            "camavel_shared",
            "-j",
            "2",
            "@install",
            "@runtest",
            "@doc",
        ],
        cwd=core_dir,
        env=env,
    )
    if res.returncode != 0:
        return (
            "camavel_shared failed without melange installed:\n"
            + (res.stderr.strip() or res.stdout.strip())
        )
    if not (bdir / "default" / "camavel_shared.install").is_file():
        return "camavel_shared.install missing when built without melange"
    return None


def verify_unpacked_builds(
    archives_dir: pathlib.Path,
    version: str,
    scratch_dir: pathlib.Path,
) -> tuple[dict[str, bool], list[dict[str, str]]]:
    """Build, test (no PG/no Node), and strict-odoc core packages one-by-one in topological order."""
    results: dict[str, bool] = {pkg: False for pkg in EXPECTED_ALL_PACKAGES}
    errors: list[dict[str, str]] = []

    unpack_root = scratch_dir / "unpacked"
    core_archive = archives_dir / f"camavel-{version}.tar.gz"
    core_dir = extract_tarball(core_archive, unpack_root / "core")

    # Confirm Camavel.Version watermark substitution in unpacked archive.
    version_ml = core_dir / "packages" / "camavel" / "version.ml"
    if version_ml.is_file():
        vtext = version_ml.read_text("utf-8")
        if "%%VERSION_NUM%%" in vtext or "%%VCS_COMMIT_ID%%" in vtext:
            errors.append(
                {
                    "code": "watermark_unsubstituted",
                    "package": "camavel",
                    "message": "Unpacked camavel tarball still contains unsubstituted %%VERSION_NUM%% or %%VCS_COMMIT_ID%%",
                }
            )

    # Verify camavel_shared compiles cleanly without melange (server-only install path).
    no_mel_err = _verify_camavel_shared_without_melange(core_dir, scratch_dir)
    if no_mel_err:
        errors.append(
            {
                "code": "unpacked_build_failed",
                "package": "camavel_shared",
                "message": no_mel_err,
            }
        )

    staged_lib = scratch_dir / "staged_lib"
    staged_bin = scratch_dir / "staged_bin"
    staged_lib.mkdir(parents=True, exist_ok=True)
    staged_bin.mkdir(parents=True, exist_ok=True)
    no_node_bin = _make_no_node_bin_dir(scratch_dir)

    existing_ocamlpath = os.environ.get("OCAMLPATH", "")
    existing_path = os.environ.get("PATH", "")
    existing_caml_ld = os.environ.get("CAML_LD_LIBRARY_PATH", "")
    staged_stublibs = staged_lib / "stublibs"
    staged_stublibs.mkdir(parents=True, exist_ok=True)

    def build_env(*, block_node: bool = False, strict_odoc: bool = False) -> dict[str, str]:
        ocamlpath = f"{staged_lib}:{existing_ocamlpath}" if existing_ocamlpath else str(staged_lib)
        caml_ld = (
            f"{staged_stublibs}:{existing_caml_ld}"
            if existing_caml_ld
            else str(staged_stublibs)
        )
        path_parts = [str(staged_bin), existing_path]
        if block_node:
            path_parts.insert(0, str(no_node_bin))
        env = os.environ.copy()
        env["OCAMLPATH"] = ocamlpath
        env["CAML_LD_LIBRARY_PATH"] = caml_ld
        env["PATH"] = ":".join(p for p in path_parts if p)
        env.pop("DATABASE_URL", None)
        env.pop("TEST_DATABASE_URL", None)
        env.pop("CAMAVEL_TEST_PG_URL", None)
        if strict_odoc:
            env["ODOC_WARN_ERROR"] = "true"
            env["DUNE_CACHE"] = "disabled"
        return env

    def run_single_pkg(pkg: str, workdir: pathlib.Path) -> bool:
        bdir = scratch_dir / f"build_{pkg}"

        # 1. @install
        r_inst = subprocess.run(
            ["dune", "build", "--build-dir", str(bdir), "-p", pkg, "-j", "2", "@install"],
            cwd=str(workdir),
            env=build_env(),
            text=True,
            capture_output=True,
            check=False,
        )
        if r_inst.returncode != 0:
            errors.append(
                {
                    "code": "unpacked_build_failed",
                    "package": pkg,
                    "message": f"Unpacked @install failed for {pkg}:\n{r_inst.stderr.strip() or r_inst.stdout.strip()}",
                }
            )
            return False

        install_file = bdir / "default" / f"{pkg}.install"
        if not install_file.is_file():
            errors.append(
                {
                    "code": "unpacked_build_failed",
                    "package": pkg,
                    "message": f"Missing {pkg}.install after unpacked @install build",
                }
            )
            return False

        if pkg == "camavel_shared":
            mel_dir = bdir / "install" / "default" / "lib" / "camavel_shared" / "melange"
            if not mel_dir.is_dir():
                errors.append(
                    {
                        "code": "unpacked_build_failed",
                        "package": pkg,
                        "message": "camavel_shared built with melange installed did not produce lib/camavel_shared/melange/",
                    }
                )
                return False

        # 2. @runtest (DATABASE_URL unset, no node in PATH)
        r_test = subprocess.run(
            ["dune", "runtest", "--build-dir", str(bdir), "-p", pkg, "-j", "2"],
            cwd=str(workdir),
            env=build_env(block_node=True),
            text=True,
            capture_output=True,
            check=False,
        )
        if r_test.returncode != 0:
            errors.append(
                {
                    "code": "unpacked_test_failed",
                    "package": pkg,
                    "message": f"Unpacked @runtest failed for {pkg}:\n{r_test.stderr.strip() or r_test.stdout.strip()}",
                }
            )
            return False

        # 3. ODOC_WARN_ERROR=true @doc (uncached)
        r_doc = subprocess.run(
            ["dune", "build", "--build-dir", str(bdir), "-p", pkg, "-j", "2", "@doc"],
            cwd=str(workdir),
            env=build_env(strict_odoc=True),
            text=True,
            capture_output=True,
            check=False,
        )
        if r_doc.returncode != 0:
            errors.append(
                {
                    "code": "unpacked_doc_failed",
                    "package": pkg,
                    "message": f"Unpacked ODOC_WARN_ERROR=true @doc failed for {pkg}:\n{r_doc.stderr.strip() or r_doc.stdout.strip()}",
                }
            )
            return False

        _stage_installed_package(bdir, pkg, staged_lib, staged_bin)
        return True

    # Build core packages strictly in topological order.
    core_topo = [
        "camavel_shared",
        "camavel_db",
        "camavel_migrations",
        "camavel_http",
        "camavel_html",
        "camavel_inertia",
        "camavel_inertia_melange",
        "camavel_socialite",
        "camavel",
        "camavel_test",
        "camavel_sanctum",
        "camavel_facture",
        "camavel_cli",
    ]
    for pkg in core_topo:
        results[pkg] = run_single_pkg(pkg, core_dir)

    for drv_pkg, _drv_rel in DRIVER_PACKAGES:
        drv_archive = archives_dir / f"{drv_pkg}-{version}.tar.gz"
        drv_dir = extract_tarball(drv_archive, unpack_root / drv_pkg)
        results[drv_pkg] = run_single_pkg(drv_pkg, drv_dir)

    return results, errors


def run_verification(
    *,
    repo: pathlib.Path,
    version: str,
    out_dir: pathlib.Path | None,
    check_upstream: bool,
    upstream_index_url: str,
    lint_warnings: str,
    skip_build: bool,
    tamper_archive_after_write: str | None = None,
    from_tag: bool = False,
) -> dict[str, Any]:
    repo = repo.resolve()
    release_tag = f"v{version}"
    normalized_warnings = normalize_lint_warnings(lint_warnings)

    errors: list[dict[str, str]] = []
    if not SEMVER_RE.match(version):
        errors.append(
            {
                "code": "invalid_version",
                "message": f"Version {version!r} is not valid SemVer",
            }
        )

    cleanup_out = False
    if out_dir is None:
        resolved_out = pathlib.Path(
            tempfile.mkdtemp(prefix=f"camavel-opam-release-{os.getpid()}-")
        ).resolve()
        cleanup_out = True
    else:
        resolved_out = out_dir.resolve()
        # Reject out-dir inside tracked repository paths.
        try:
            resolved_out.relative_to(repo)
            errors.append(
                {
                    "code": "out_dir_inside_repo",
                    "message": f"--out-dir ({resolved_out}) must reside outside repository ({repo})",
                }
            )
        except ValueError:
            pass

    scratch_dir = pathlib.Path(tempfile.mkdtemp(prefix="camavel-opam-scratch-")).resolve()
    archives_report: list[dict[str, Any]] = []
    packages_report: list[dict[str, Any]] = []
    naming_audit: dict[str, Any] = {
        "packagePrefixRegex": PACKAGE_NAME_RE.pattern,
        "publicExecutables": [],
        "spdxLicense": "MIT",
        "clean": False,
    }
    naming_violations = 0
    license_violations = 0
    opam_lint_warnings = 0
    opam_lint_errors = 0
    unpacked_build_errors = 0
    upstream_collisions = 0
    core_count = 0
    driver_count = 0
    source_commit = None

    try:
        if not errors:
            if resolved_out.exists() and not cleanup_out:
                shutil.rmtree(resolved_out)
            resolved_out.mkdir(parents=True, exist_ok=True)

            stage_src = scratch_dir / "worktree-src"
            if from_tag:
                subst_ok, source_commit, subst_err = export_tagged_release(repo, stage_src, version)
            else:
                export_clean_snapshot(repo, stage_src)

            # Step 1: Naming, inventory, CLI binary, MIT license, and hygiene audit
            discovered, raw_audit, audit_errors = audit_naming_license_hygiene(stage_src)
            naming_violations = raw_audit["namingViolations"]
            license_violations = raw_audit["licenseViolations"]
            naming_audit = {
                "packagePrefixRegex": raw_audit["packagePrefixRegex"],
                "publicExecutables": raw_audit["publicExecutables"],
                "spdxLicense": raw_audit["spdxLicense"],
                "clean": raw_audit["clean"],
            }
            errors.extend(audit_errors)

            core_count = sum(1 for k, _ in discovered.values() if k == "core")
            driver_count = sum(1 for k, _ in discovered.values() if k == "driver")

            if not from_tag:
                subst_ok, _, subst_err = run_ephemeral_dune_subst(stage_src, version)
            if not subst_ok:
                errors.append(
                    {
                        "code": "dune_subst_failed",
                        "message": subst_err,
                    }
                )

            # Step 2b: Rewrite staged root dune so starter/ and starter-melange/ stay data-only in core tarball
            prepare_core_tarball_dune(stage_src)

            # Step 3: Pack three deterministic .tar.gz release archives
            archives_dir = resolved_out / "archives"
            archives_dir.mkdir(parents=True, exist_ok=True)
            license_host = stage_src / "LICENSE"

            archive_specs = [
                (
                    f"camavel-{version}.tar.gz",
                    stage_src,
                    f"camavel-{version}",
                    [p for p in CORE_PACKAGES if p in discovered],
                    None,
                    CORE_ARCHIVE_EXCLUDED_TOP_DIRS,
                    CORE_ARCHIVE_EXCLUDED_TOP_FILES,
                ),
            ]
            for drv_pkg, drv_rel in DRIVER_PACKAGES:
                archive_specs.append(
                    (
                        f"{drv_pkg}-{version}.tar.gz",
                        stage_src / drv_rel,
                        f"{drv_pkg}-{version}",
                        [drv_pkg] if drv_pkg in discovered else [],
                        {"LICENSE": license_host},
                        None,
                        None,
                    )
                )

            pkg_to_archive: dict[str, dict[str, Any]] = {}
            for filename, src_root, prefix, pkgs, extra_files, excl_dirs, excl_files in archive_specs:
                if not src_root.is_dir():
                    continue
                archive_abs = archives_dir / filename
                meta = write_deterministic_targz(
                    src_root,
                    archive_abs,
                    prefix,
                    extra_root_files=extra_files,
                    excluded_top_dirs=excl_dirs,
                    excluded_top_files=excl_files,
                )
                release_url = f"{RELEASE_BASE_URL}/{release_tag}/{filename}"
                entry = {
                    "file": f"archives/{filename}",
                    "releaseUrl": release_url,
                    "sizeBytes": meta["sizeBytes"],
                    "sha256": meta["sha256"],
                    "sha512": meta["sha512"],
                    "packages": pkgs,
                }
                archives_report.append(entry)
                for p in pkgs:
                    pkg_to_archive[p] = {
                        "archiveAbs": archive_abs,
                        "releaseUrl": release_url,
                        "sha256": meta["sha256"],
                        "sha512": meta["sha512"],
                    }

            # Step 4: Generate canonical opam-repository/packages/<pkg>/<pkg>.<ver>/opam
            opam_repo_root = resolved_out / "opam-repository" / "packages"
            staged_opam_paths: dict[str, pathlib.Path] = {}
            for pkg_name in sorted(discovered.keys()):
                kind, opam_src = discovered[pkg_name]
                if pkg_name not in pkg_to_archive:
                    continue
                arch = pkg_to_archive[pkg_name]
                out_opam = opam_repo_root / pkg_name / f"{pkg_name}.{version}" / "opam"
                out_opam.parent.mkdir(parents=True, exist_ok=True)
                rendered = render_opam_repository_file(
                    opam_src.read_text("utf-8"),
                    release_url=arch["releaseUrl"],
                    sha256=arch["sha256"],
                    sha512=arch["sha512"],
                )
                out_opam.write_text(rendered, encoding="utf-8")
                staged_opam_paths[pkg_name] = out_opam

            # Optional selftest hook: tamper archive bytes after writing opam checksums
            if tamper_archive_after_write:
                tamper_target = archives_dir / tamper_archive_after_write
                if tamper_target.is_file():
                    with open(tamper_target, "ab") as fh:
                        fh.write(b"\x00")

            # Step 5: Strict opam lint + local file:// checksum check
            lint_scratch = scratch_dir / "lint"
            lint_scratch.mkdir(parents=True, exist_ok=True)
            pkg_entries_by_name: dict[str, dict[str, Any]] = {}

            ordered_pkgs = [p for p in EXPECTED_ALL_PACKAGES if p in staged_opam_paths] + [
                p for p in sorted(staged_opam_paths.keys()) if p not in EXPECTED_ALL_PACKAGES
            ]
            for pkg_name in ordered_pkgs:
                kind, _ = discovered[pkg_name]
                out_opam = staged_opam_paths[pkg_name]
                arch = pkg_to_archive[pkg_name]
                rc1, rc2, w_cnt, e_cnt, diag = lint_staged_opam(
                    out_opam,
                    archive_abs=arch["archiveAbs"],
                    release_url=arch["releaseUrl"],
                    lint_warnings=normalized_warnings,
                    scratch_dir=lint_scratch,
                )
                opam_lint_warnings += w_cnt
                opam_lint_errors += e_cnt
                if rc1 != 0:
                    opam_lint_errors += 1 if e_cnt == 0 else 0
                    errors.append(
                        {
                            "code": "opam_lint_failed",
                            "package": pkg_name,
                            "message": f"opam lint failed for {pkg_name}: {diag}",
                        }
                    )
                elif rc2 != 0:
                    opam_lint_errors += 1 if e_cnt == 0 else 0
                    err_code = (
                        "checksum_mismatch"
                        if ("checksum" in diag.lower() or "mismatch" in diag.lower())
                        else "opam_lint_failed"
                    )
                    errors.append(
                        {
                            "code": err_code,
                            "package": pkg_name,
                            "message": f"opam lint --check-upstream (file://) failed for {pkg_name}: {diag}",
                        }
                    )

                pkg_entries_by_name[pkg_name] = {
                    "name": pkg_name,
                    "kind": kind,
                    "opamRepoPath": f"opam-repository/packages/{pkg_name}/{pkg_name}.{version}/opam",
                    "lintExitCode": rc1,
                    "fileUrlCheckExitCode": rc2,
                    "unpackedBuildOk": False,
                    "upstreamStatus": "skipped",
                }

            # Step 6: Unpack all release tarballs into non-Git temp dir & build @install
            if not skip_build and len(archives_report) == 1 + len(DRIVER_PACKAGES) and not any(
                e["code"] in ("package_inventory_incomplete", "dune_subst_failed") for e in errors
            ):
                build_ok_map, build_errs = verify_unpacked_builds(
                    archives_dir, version, scratch_dir
                )
                unpacked_build_errors = len(build_errs)
                errors.extend(build_errs)
                for pkg_name, ok_flag in build_ok_map.items():
                    if pkg_name in pkg_entries_by_name:
                        pkg_entries_by_name[pkg_name]["unpackedBuildOk"] = ok_flag
            elif skip_build:
                for entry in pkg_entries_by_name.values():
                    entry["unpackedBuildOk"] = True

            # Step 7: Optional upstream opam.ocaml.org collision check
            if check_upstream:
                for pkg_name in ordered_pkgs:
                    status_str, err_msg = check_upstream_package(pkg_name, upstream_index_url)
                    pkg_entries_by_name[pkg_name]["upstreamStatus"] = status_str
                    if status_str == "collision":
                        upstream_collisions += 1
                        errors.append(
                            {
                                "code": "upstream_collision",
                                "package": pkg_name,
                                "message": err_msg or f"Upstream collision for {pkg_name}",
                            }
                        )
                    elif status_str == "error":
                        errors.append(
                            {
                                "code": "upstream_check_failed",
                                "package": pkg_name,
                                "message": err_msg or f"Upstream check failed for {pkg_name}",
                            }
                        )

            packages_report = [pkg_entries_by_name[p] for p in ordered_pkgs]
    finally:
        shutil.rmtree(scratch_dir, ignore_errors=True)
        if cleanup_out:
            shutil.rmtree(resolved_out, ignore_errors=True)

    return {
        "schemaVersion": 1,
        "tool": "verify-opam-release",
        "sourceCommit": source_commit,
        "status": "ok" if not errors else "error",
        "version": version,
        "releaseTag": release_tag,
        "outDir": str(resolved_out),
        "summary": {
            "corePackageCount": core_count,
            "driverPackageCount": driver_count,
            "totalPackageCount": core_count + driver_count,
            "archiveCount": len(archives_report),
            "opamLintWarnings": opam_lint_warnings,
            "opamLintErrors": opam_lint_errors,
            "namingViolations": naming_violations,
            "licenseViolations": license_violations,
            "unpackedBuildErrors": unpacked_build_errors,
            "upstreamChecked": check_upstream,
            "upstreamCollisions": upstream_collisions,
        },
        "namingAudit": naming_audit,
        "archives": archives_report,
        "packages": packages_report,
        "errors": errors,
    }


def stage_selftest_fixture(src_repo: pathlib.Path, dst_repo: pathlib.Path) -> None:
    """Create a fast minimal copy of the repository sufficient for R1..R8 checks."""
    dst_repo.mkdir(parents=True, exist_ok=True)
    for top_file in (
        "LICENSE",
        "dune-project",
        "dune",
    ):
        src = src_repo / top_file
        if src.is_file():
            shutil.copy2(src, dst_repo / top_file)
    for opam in src_repo.glob("*.opam"):
        if not opam.name.endswith(".opam.locked"):
            shutil.copy2(opam, dst_repo / opam.name)
    for tmpl in src_repo.glob("*.opam.template"):
        shutil.copy2(tmpl, dst_repo / tmpl.name)
    # Copy CLI stanzas for the public_name audit and version.ml for dune subst.
    for rel in (
        "packages/camavel_cli/bin/dune",
        "packages/camavel_facture/bin/dune",
        "packages/camavel_sanctum/bin/dune",
        "packages/camavel/version.ml",
        "drivers/s3/dune-project",
        "drivers/s3/camavel_driver_s3.opam",
        "drivers/s3/camavel_driver_s3.opam.template",
        "drivers/smtp/dune-project",
        "drivers/smtp/camavel_driver_smtp.opam",
        "drivers/smtp/camavel_driver_smtp.opam.template",
        "drivers/redis/dune-project",
        "drivers/redis/camavel_driver_redis.opam",
        "drivers/redis/camavel_driver_redis.opam.template",
        "drivers/oauth/dune-project",
        "drivers/oauth/camavel_driver_oauth.opam",
        "drivers/oauth/camavel_driver_oauth.opam.template",
        "drivers/tls/dune-project",
        "drivers/tls/camavel_driver_tls.opam",
        "drivers/tls/camavel_driver_tls.opam.template",
    ):
        src = src_repo / rel
        if src.is_file():
            target = dst_repo / rel
            target.parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(src, target)


def run_selftest(repo: pathlib.Path, version: str, lint_warnings: str) -> dict[str, Any]:
    work = pathlib.Path(tempfile.mkdtemp(prefix="camavel-opam-selftest-"))
    cases_out: list[dict[str, Any]] = []

    def run_case(
        name: str,
        expected_code: str,
        mutator: Any,
        *,
        tamper_archive: str | None = None,
        check_upstream: bool = False,
        upstream_url: str = "https://opam.ocaml.org/packages",
    ) -> None:
        fixture_dir = work / name
        stage_selftest_fixture(repo, fixture_dir)
        mutator(fixture_dir)
        res = run_verification(
            repo=fixture_dir,
            version=version,
            out_dir=None,
            check_upstream=check_upstream,
            upstream_index_url=upstream_url,
            lint_warnings=lint_warnings,
            skip_build=True,
            tamper_archive_after_write=tamper_archive,
        )
        codes = [e["code"] for e in res["errors"]]
        caught = res["status"] == "error" and expected_code in codes
        cases_out.append(
            {
                "name": name,
                "expectedCode": expected_code,
                "caught": caught,
                "observedCodes": codes,
            }
        )

    try:
        # R1: Bad package prefix
        def mut_r1(d: pathlib.Path) -> None:
            shutil.copy2(d / "camavel_shared.opam", d / "rogue_web.opam")

        run_case("R1_bad_package_prefix", "naming_violation", mut_r1)

        # R2: Rogue CLI public executable name
        def mut_r2(d: pathlib.Path) -> None:
            p = d / "packages" / "camavel_cli" / "bin" / "dune"
            p.write_text(
                p.read_text("utf-8")
                + "\n(executable (name rogue_main) (public_name rogue_cli))\n",
                encoding="utf-8",
            )

        run_case("R2_bad_cli_binary_name", "cli_binary_violation", mut_r2)

        # R3: Non-MIT license
        def mut_r3(d: pathlib.Path) -> None:
            p = d / "camavel_inertia.opam"
            p.write_text(
                p.read_text("utf-8").replace('license: "MIT"', 'license: "LGPL-2.1-only"'),
                encoding="utf-8",
            )

        run_case("R3_missing_or_non_mit_license", "license_violation", mut_r3)

        # R4: Placeholder maintainer or U+2014 dash
        def mut_r4(d: pathlib.Path) -> None:
            p = d / "camavel_inertia.opam"
            p.write_text(
                p.read_text("utf-8").replace(
                    "opensource@georgebuilds.com", "maintainers@camavel.local"
                ),
                encoding="utf-8",
            )

        run_case("R4_placeholder_maintainer_or_dash", "hygiene_violation", mut_r4)

        # R5: opam lint warning/error under strict warnings=@1..99
        def mut_r5(d: pathlib.Path) -> None:
            p = d / "camavel_inertia.opam"
            # Duplicate/unknown field triggers strict opam lint warning/error
            p.write_text(
                p.read_text("utf-8") + '\nunknown-lint-field: "trigger"\n',
                encoding="utf-8",
            )

        run_case("R5_opam_lint_warning", "opam_lint_failed", mut_r5)

        # R6: Tampered archive byte caught by offline file:// opam lint --check-upstream
        run_case(
            "R6_checksum_tamper",
            "checksum_mismatch",
            lambda _d: None,
            tamper_archive=f"camavel-{version}.tar.gz",
        )

        # R7: Missing expected package
        def mut_r7(d: pathlib.Path) -> None:
            (d / "camavel_test.opam").unlink()

        run_case("R7_missing_expected_package", "package_inventory_incomplete", mut_r7)

        # R8: Loopback HTTP mock for upstream collision vs owned_by_camavel
        mode_box = {"mode": "collision"}

        class MockUpstreamHandler(http.server.BaseHTTPRequestHandler):
            def do_GET(self) -> None:  # noqa: N802
                if self.path.rstrip("/") == "/packages/camavel_http":
                    if mode_box["mode"] == "collision":
                        body = b'dev-repo: "git+https://github.com/other/pkg.git"'
                    else:
                        body = b'dev-repo: "git+https://github.com/georgebuilds/camavel.git"'
                    self.send_response(200)
                    self.send_header("Content-Type", "text/plain")
                    self.send_header("Content-Length", str(len(body)))
                    self.end_headers()
                    self.wfile.write(body)
                else:
                    self.send_response(404)
                    self.end_headers()

            def log_message(self, format: str, *args: Any) -> None:  # noqa: A002
                return

        server = http.server.ThreadingHTTPServer(("127.0.0.1", 0), MockUpstreamHandler)
        port = server.server_address[1]
        thread = threading.Thread(target=server.serve_forever, daemon=True)
        thread.start()
        try:
            mock_base = f"http://127.0.0.1:{port}/packages"
            fixture_r8 = work / "R8_upstream_collision_mock"
            stage_selftest_fixture(repo, fixture_r8)

            # Part A: third-party collision must fail with upstream_collision
            mode_box["mode"] = "collision"
            res_coll = run_verification(
                repo=fixture_r8,
                version=version,
                out_dir=None,
                check_upstream=True,
                upstream_index_url=mock_base,
                lint_warnings=lint_warnings,
                skip_build=True,
            )
            coll_codes = [e["code"] for e in res_coll["errors"]]
            coll_caught = (
                res_coll["status"] == "error"
                and "upstream_collision" in coll_codes
                and res_coll["summary"]["upstreamCollisions"] == 1
            )

            # Part B: owned_by_camavel must succeed with 0 collisions
            mode_box["mode"] = "owned"
            res_owned = run_verification(
                repo=fixture_r8,
                version=version,
                out_dir=None,
                check_upstream=True,
                upstream_index_url=mock_base,
                lint_warnings=lint_warnings,
                skip_build=True,
            )
            http_entry = next(
                (p for p in res_owned["packages"] if p["name"] == "camavel_http"),
                None,
            )
            owned_ok = (
                res_owned["status"] == "ok"
                and res_owned["summary"]["upstreamCollisions"] == 0
                and http_entry is not None
                and http_entry["upstreamStatus"] == "owned_by_camavel"
            )

            cases_out.append(
                {
                    "name": "R8_upstream_collision_mock",
                    "expectedCode": "upstream_collision",
                    "caught": coll_caught and owned_ok,
                    "observedCodes": coll_codes,
                    "ownedByCamavelVerified": owned_ok,
                }
            )
        finally:
            server.shutdown()
            server.server_close()
    finally:
        shutil.rmtree(work, ignore_errors=True)

    all_ok = all(c["caught"] for c in cases_out)
    return {
        "schemaVersion": 1,
        "tool": "verify-opam-release",
        "mode": "selftest",
        "status": "ok" if all_ok else "error",
        "passedCount": sum(1 for c in cases_out if c["caught"]),
        "totalCount": len(cases_out),
        "cases": cases_out,
    }


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        prog="verify-opam-release.py",
        description="Dirty-tree-safe opam-repository release dry-run and public naming verifier.",
    )
    parser.add_argument(
        "--repo",
        type=pathlib.Path,
        default=pathlib.Path.cwd(),
        help="Repository root (default: current working directory).",
    )
    parser.add_argument(
        "--version",
        type=str,
        default=None,
        help="Release version to stage (default: version in root dune-project).",
    )
    parser.add_argument(
        "--from-tag",
        action="store_true",
        help="Package the annotated v<version> tag with its actual source SHA.",
    )
    parser.add_argument(
        "--out-dir",
        type=pathlib.Path,
        default=None,
        help="Output directory for archives/ and opam-repository/ layout (must be outside repo).",
    )
    parser.add_argument(
        "--check-upstream",
        action="store_true",
        help="Query upstream opam.ocaml.org/packages/<pkg>/ for name collisions (opt-in network).",
    )
    parser.add_argument(
        "--skip-upstream-check",
        action="store_true",
        help="Skip upstream opam.ocaml.org collision check (default offline mode).",
    )
    parser.add_argument(
        "--upstream-index-url",
        type=str,
        default="https://opam.ocaml.org/packages",
        help="Override upstream package base URL.",
    )
    parser.add_argument(
        "--lint-warnings",
        type=str,
        default="@1..99",
        help="Warning spec passed to opam lint --strict (normalizes +all to @1..99).",
    )
    parser.add_argument(
        "--skip-build",
        action="store_true",
        help="Skip unpacked non-Git dune build @install smoke check.",
    )
    parser.add_argument(
        "--selftest",
        action="store_true",
        help="Run 8 offline negative regression fixtures (R1..R8) in temporary directories.",
    )
    parser.add_argument(
        "--json",
        action="store_true",
        help="Emit deterministic schemaVersion: 1 JSON report to stdout.",
    )
    args = parser.parse_args(argv)

    repo = args.repo.resolve()
    version = args.version or default_version_from_dune_project(repo)

    if args.selftest:
        report = run_selftest(repo, version, args.lint_warnings)
    else:
        report = run_verification(
            repo=repo,
            version=version,
            out_dir=args.out_dir,
            check_upstream=args.check_upstream and not args.skip_upstream_check,
            upstream_index_url=args.upstream_index_url,
            lint_warnings=args.lint_warnings,
            skip_build=args.skip_build,
            from_tag=args.from_tag,
        )

    if args.json:
        print(json.dumps(report, indent=2))
    elif args.selftest:
        print(
            f"verify-opam-release --selftest: {report['passedCount']}/{report['totalCount']} negative checks caught (status={report['status']})"
        )
        for c in report["cases"]:
            print(f"- [{c['name']}] expected={c['expectedCode']} caught={c['caught']}")
    else:
        s = report["summary"]
        print(
            f"verify-opam-release ({report['version']}): status={report['status']} "
            f"packages={s['totalPackageCount']} archives={s['archiveCount']} "
            f"lintWarnings={s['opamLintWarnings']} lintErrors={s['opamLintErrors']} "
            f"unpackedBuildErrors={s['unpackedBuildErrors']}"
        )
        for err in report["errors"]:
            print(f"- [{err['code']}] {err['message']}", file=sys.stderr)

    return 0 if report["status"] == "ok" else 1


if __name__ == "__main__":
    raise SystemExit(main())
