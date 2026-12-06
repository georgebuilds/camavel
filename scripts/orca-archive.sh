#!/usr/bin/env bash
# Orca workspace archive/teardown script for camavel (wired from gitignored orca.yaml).
#
# Cleans worktree-local Dune and Node build artifacts while preserving the
# shared Dune hardlink cache, opam switch, and npm cache for sibling worktrees.
# Does not delete .notes/, .env, or tracked source files.
#
# Environment overrides:
#   CAMAVEL_DUNE_CACHE_DIR      Shared Dune cache directory
#                               (default: ~/orca/.cache/camavel/dune).
#   CAMAVEL_DUNE_CACHE_MAX_GB   Prune shared Dune cache if it exceeds this GiB cap (default: 8).
#   CAMAVEL_NPM_CACHE_DIR       Shared npm cache directory
#                               (default: ~/orca/.cache/camavel/npm).
#   CAMAVEL_NPM_CACHE_MAX_GB    Prune shared npm cache if it exceeds this GiB cap (default: 4).
#   CAMAVEL_CACHE_CLEAR=1       Remove shared Dune/npm caches when this is the last worktree
#                               (does not delete ~/.opam).

set -euo pipefail

DUNE_CACHE_DIR="${CAMAVEL_DUNE_CACHE_DIR:-${HOME}/orca/.cache/camavel/dune}"
MAX_DUNE_GB="${CAMAVEL_DUNE_CACHE_MAX_GB:-8}"
NPM_CACHE_DIR="${CAMAVEL_NPM_CACHE_DIR:-${HOME}/orca/.cache/camavel/npm}"
MAX_NPM_GB="${CAMAVEL_NPM_CACHE_MAX_GB:-4}"

removed=()

remove_dir_if_real() {
    local dir="$1"
    if [ -d "$dir" ] && [ ! -L "$dir" ]; then
        rm -rf "$dir"
        removed+=("$dir")
    fi
}

# 1. Remove worktree-local Dune build directories.
for d in _build drivers/s3/_build drivers/smtp/_build; do
    remove_dir_if_real "$d"
done

# 2. Remove worktree-local frontend and docs build outputs and node_modules copies.
for d in \
    starter/node_modules \
    starter/public/build \
    starter/storage/dev \
    docs/node_modules \
    docs/.vitepress/cache \
    docs/.vitepress/dist; do
    remove_dir_if_real "$d"
done

# 3. Remove local scratch databases, temporary upload staging, and captured mail.
if [ -d "starter/database" ]; then
    find starter/database -maxdepth 1 \( -name '*.sqlite' -o -name '*.sqlite-wal' -o -name '*.sqlite-shm' -o -name '*.sqlite-journal' -o -name '*.migrate.lock' \) -delete 2>/dev/null || true
fi
remove_dir_if_real "starter/storage/mail-capture"
remove_dir_if_real "starter/storage/app/.tmp"

# 4. Manage shared caches conservatively.
WORKTREE_COUNT="$(git worktree list --porcelain 2>/dev/null | grep -c '^worktree ' || echo 1)"

prune_cache_dir() {
    local label="$1"
    local dir="$2"
    local max_gb="$3"

    [ -d "$dir" ] || return 0
    if [ "${CAMAVEL_CACHE_CLEAR:-0}" = "1" ] && [ "$WORKTREE_COUNT" -le 1 ]; then
        rm -rf "$dir"
        echo "orca-archive: cleared shared ${label} cache ${dir} (last worktree)"
        return 0
    fi
    local size_kb max_kb
    size_kb="$(du -sk "$dir" 2>/dev/null | awk '{print $1}')"
    max_kb=$((max_gb * 1024 * 1024))
    if [ -n "$size_kb" ] && (( size_kb > max_kb )); then
        rm -rf "$dir"
        echo "orca-archive: pruned shared ${label} cache (${size_kb} KiB > ${max_gb} GiB)"
    fi
}

prune_cache_dir "dune" "$DUNE_CACHE_DIR" "$MAX_DUNE_GB"
prune_cache_dir "npm" "$NPM_CACHE_DIR" "$MAX_NPM_GB"

if [ "${#removed[@]}" -gt 0 ]; then
    echo "orca-archive: cleaned ${removed[*]} (preserved shared caches and opam switch, worktrees=${WORKTREE_COUNT})"
else
    echo "orca-archive: workspace already clean (worktrees=${WORKTREE_COUNT})"
fi
