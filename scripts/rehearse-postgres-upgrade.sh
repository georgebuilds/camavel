#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."
camavel=${CAMAVEL_BIN:-$PWD/_build/default/packages/camavel_cli/bin/main.exe}
app=${CAMAVEL_APP_BIN:-$PWD/_build/default/starter/bin/main.exe}
if [[ ! -x "$camavel" || ! -x "$app" ]]; then
    echo 'Build packages/camavel_cli/bin/main.exe and starter/bin/main.exe with Dune first.' >&2
    exit 2
fi

work=$(mktemp -d)
source_db=
target_db=
rejected_db=
source_volume=
target_volume=

cleanup() {
    local result=$?
    trap - EXIT
    for container in "$rejected_db" "$target_db" "$source_db"; do
        if [[ -n "$container" ]]; then
            if (( result != 0 )); then docker logs "$container" >&2 || true; fi
            docker rm -fv "$container" >/dev/null || result=1
        fi
    done
    for volume in "$target_volume" "$source_volume"; do
        if [[ -n "$volume" ]]; then docker volume rm "$volume" >/dev/null || result=1; fi
    done
    rm -rf "$work"
    exit "$result"
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

create_database() {
    local image=$1 volume=$2 mount=$3
    shift 3
    docker create "$@" \
        --mount "type=volume,src=$volume,dst=$mount" \
        -e POSTGRES_PASSWORD=camavel-rehearsal -e POSTGRES_DB=camavel \
        "$image"
}

loopback_port() {
    python3 -c 'import socket; s = socket.socket(); s.bind(("127.0.0.1", 0)); print(s.getsockname()[1])'
}

wait_for_database() {
    local container=$1
    for (( attempt=0; attempt<60; attempt++ )); do
        if docker exec "$container" pg_isready -h 127.0.0.1 -U postgres -d camavel >/dev/null 2>&1; then
            return
        fi
        [[ $(docker inspect -f '{{.State.Running}}' "$container") == true ]] || return 1
        sleep 1
    done
    return 1
}

camavel_db() {
    local container=$1
    shift
    local address
    address=$(docker port "$container" 5432/tcp)
    DATABASE_URL="postgresql://postgres:camavel-rehearsal@$address/camavel" "$camavel" "$@"
}

sql() {
    local container=$1
    shift
    docker exec -i "$container" psql -X -v ON_ERROR_STOP=1 -U postgres -d camavel "$@"
}

source_volume=$(docker volume create --label camavel=rehearsal)
target_volume=$(docker volume create --label camavel=rehearsal)
source_db=$(create_database postgres:16-bookworm "$source_volume" /var/lib/postgresql/data \
    --publish "127.0.0.1:$(loopback_port):5432")
target_db=$(create_database postgres:19 "$target_volume" /var/lib/postgresql \
    --publish "127.0.0.1:$(loopback_port):5432")
docker start "$source_db" >/dev/null
wait_for_database "$source_db"
camavel_db "$source_db" migrate --migrations-dir starter/database/migrations
sql "$source_db" -qc "INSERT INTO users (id, email, password_hash) VALUES ('00000000-0000-4000-8000-000000000001', 'upgrade@example.test', 'fixture');"
sql "$source_db" -qc "INSERT INTO sessions (id, user_id, csrf_secret, payload, expires_at) VALUES ('upgrade-session', '00000000-0000-4000-8000-000000000001', 'fixture', '{\"stage\":\"before\"}', now() + interval '1 day');"
fixture="SELECT email || ':' || (payload->>'stage') FROM users JOIN sessions ON user_id = users.id;"
test "$(sql "$source_db" -Atc "$fixture")" = upgrade@example.test:before
docker exec "$source_db" pg_dump -U postgres -d camavel --format=custom > "$work/camavel.dump"
test -s "$work/camavel.dump"
docker stop "$source_db" >/dev/null

# Mounting the old cluster at the new parent path must fail explicitly.
rejected_db=$(create_database postgres:19 "$source_volume" /var/lib/postgresql)
docker start "$rejected_db" >/dev/null
test "$(timeout 30 docker wait "$rejected_db")" = 1
docker logs "$rejected_db" > "$work/wrong-volume.log" 2>&1
grep -F 'PostgreSQL data in:' "$work/wrong-volume.log"
grep -E '^[[:space:]]+/var/lib/postgresql$' "$work/wrong-volume.log"

docker start "$target_db" >/dev/null
wait_for_database "$target_db"
test "$(sql "$target_db" -Atc 'SHOW data_directory')" = /var/lib/postgresql/19/docker

# A truncated archive must fail and leave no application schema on the target.
head -c 128 "$work/camavel.dump" > "$work/truncated.dump"
if docker exec -i "$target_db" pg_restore -U postgres -d camavel \
    --single-transaction --exit-on-error < "$work/truncated.dump"; then
    echo 'pg_restore accepted a truncated archive' >&2
    exit 1
fi
test "$(sql "$target_db" -Atc "SELECT to_regclass('public.users') IS NULL;")" = t

# A schema conflict after earlier DDL must roll back the entire restore.
sql "$target_db" -qc 'CREATE TABLE users (sentinel text);'
if docker exec -i "$target_db" pg_restore -U postgres -d camavel \
    --single-transaction --exit-on-error < "$work/camavel.dump" > "$work/conflict.log" 2>&1; then
    echo 'pg_restore accepted a target with a conflicting users table' >&2
    exit 1
fi
grep -F 'relation "users" already exists' "$work/conflict.log"
test "$(sql "$target_db" -Atc "SELECT to_regclass('public.sessions') IS NULL;")" = t
sql "$target_db" -qc 'DROP TABLE users;'

docker exec -i "$target_db" pg_restore -U postgres -d camavel \
    --single-transaction --exit-on-error < "$work/camavel.dump"
camavel_db "$target_db" migrate:check-drift --migrations-dir starter/database/migrations
camavel_db "$target_db" db:check --app-bin "$app"
test "$(sql "$target_db" -Atc "$fixture")" = upgrade@example.test:before
sql "$target_db" -qc "UPDATE sessions SET payload = '{\"stage\":\"after\"}';"

# Recreate the PostgreSQL 19 container against the same disposable volume.
docker rm -fv "$target_db" >/dev/null
target_db=
target_db=$(create_database postgres:19 "$target_volume" /var/lib/postgresql)
docker start "$target_db" >/dev/null
wait_for_database "$target_db"
test "$(sql "$target_db" -Atc "$fixture")" = upgrade@example.test:after

# The original cluster still starts on 16 and retains its pre-upgrade data.
docker start "$source_db" >/dev/null
wait_for_database "$source_db"
test "$(sql "$source_db" -Atc "$fixture")" = upgrade@example.test:before
echo 'PostgreSQL 16 to 19 backup, restore, and rollback rehearsal passed.'
