#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."
image=${1:-camavel-app:release}
docker image inspect "$image" > /dev/null
work=$(mktemp -d)
project=camavel-smoke-${work##*.}
project=${project,,}

compose=(docker compose --project-name "$project" --env-file "$work/env"
    -f compose.prod.yaml -f "$work/compose.yaml")
cleanup() {
    local result=$?
    trap - EXIT
    if (( result != 0 )); then "${compose[@]}" logs --no-color >&2 || true; fi
    "${compose[@]}" down --volumes --remove-orphans >/dev/null || result=1
    rm -rf "$work"
    exit "$result"
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

# Docker adds a virtual interface for each container it starts. Its IPv6 address
# becomes usable one to two seconds later, and Chromium then drops open HTTP/2
# connections with ERR_NETWORK_CHANGED. Wait until no address is tentative and
# the list of addresses did not change for two seconds.
wait_for_stable_network() {
    if ! command -v ip > /dev/null; then
        echo 'Skipped the network address check because ip is not installed.'
        return
    fi
    local current previous='' started=$SECONDS unchanged_since=$SECONDS
    while (( SECONDS - started < 30 )); do
        current=$(ip -oneline address show | sed 's/ valid_lft .*//')
        if [[ "$current" != "$previous" ]] \
            || grep ' tentative' <<< "$current" | grep -qv ' dadfailed'; then
            previous=$current
            unchanged_since=$SECONDS
        elif (( SECONDS - unchanged_since > 2 )); then
            echo "Network addresses are stable after $((SECONDS - started)) seconds."
            return
        fi
        sleep 0.2
    done
    echo 'Network addresses did not become stable within 30 seconds:' >&2
    ip -oneline address show >&2
    return 1
}

umask 077
subnet="172.30.$((RANDOM % 254 + 1)).0/24"
port=$(python3 -c 'import socket; s = socket.socket(); s.bind(("127.0.0.1", 0)); print(s.getsockname()[1])')
printf '%s\n' "CAMAVEL_IMAGE=$image" "APP_KEY=base64:$(openssl rand -base64 32)" \
    "POSTGRES_PASSWORD=$(openssl rand -hex 24)" "APP_URL=https://localhost:$port" \
    'CAMAVEL_ALLOW_LOCAL_HTTPS=true' 'MAIL_DRIVER=capture' \
    'CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION=true' \
    "CAMAVEL_EDGE_SUBNET=$subnet" "TRUSTED_PROXIES=$subnet" > "$work/env"
printf '%s\n' 'services:' '  caddy:' '    ports: !override' \
    "      - \"127.0.0.1:$port:443\"" > "$work/compose.yaml"

docker run --rm --network none --read-only --entrypoint /bin/sh "$image" -ec '
    test "$(id -u):$(id -g)" = 10001:10001
    test "$(. /etc/os-release; printf %s "$VERSION_CODENAME")" = trixie
    for tool in opam ocamlc dune node npm gcc; do
        if command -v "$tool"; then exit 1; fi
    done
    camavel --version
'
# Compose startup waits for the database, migrations, and the web readiness
# gate declared by Caddy. Check the non-HTTP processes separately.
timeout 120 "${compose[@]}" up --detach --no-build
for service in migrate worker scheduler; do
    container=$("${compose[@]}" ps --all --quiet "$service")
    expected=running
    if [[ "$service" == migrate ]]; then expected=exited; fi
    docker inspect -f '{{json .State}}' "$container" | python3 -c '
import json
import sys

state = json.load(sys.stdin)
assert state.get("Health") is None, state
assert state["Status"] == sys.argv[1] and state["ExitCode"] == 0, state
' "$expected"
done
"${compose[@]}" exec -T web /usr/local/bin/camavel healthcheck --probe readiness
"${compose[@]}" exec -T web /usr/local/bin/camavel db:check
curl --insecure --fail --silent --show-error --retry 15 --retry-delay 1 \
    --retry-all-errors --max-time 3 "https://localhost:$port/readyz" > /dev/null
wait_for_stable_network
node scripts/starter-browser-smoke.mjs --url "https://localhost:$port"
