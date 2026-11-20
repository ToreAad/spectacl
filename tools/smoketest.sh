#!/usr/bin/env bash
set -eu

host="${SPECTACL_SMOKETEST_HOST:-localhost}"
port="${SPECTACL_SMOKETEST_PORT:-4005}"
startup_timeout_seconds="${SPECTACL_SMOKETEST_STARTUP_TIMEOUT_SECONDS:-15}"
client_timeout_seconds="${SPECTACL_SMOKETEST_CLIENT_TIMEOUT_SECONDS:-30}"

repo_root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
dev_stdout=$(mktemp)
dev_stderr=$(mktemp)
client_stdout=$(mktemp)
client_stderr=$(mktemp)
dev_pid=""

cleanup() {
    if [ -n "$dev_pid" ] && kill -0 "$dev_pid" 2>/dev/null; then
        kill "$dev_pid" 2>/dev/null || true
        wait "$dev_pid" 2>/dev/null || true
    fi

    rm -f "$dev_stdout" "$dev_stderr" "$client_stdout" "$client_stderr"
}

can_connect() {
    if command -v nc >/dev/null 2>&1; then
        nc -z "$host" "$port" >/dev/null 2>&1
    else
        (exec 3<>"/dev/tcp/$host/$port") >/dev/null 2>&1
    fi
}

fail() {
    if [ -s "$client_stdout" ]; then
        printf '%s\n' "Client stdout:"
        cat "$client_stdout"
    fi

    if [ -s "$client_stderr" ]; then
        printf '%s\n' "Client stderr:"
        cat "$client_stderr"
    fi

    if [ -s "$dev_stdout" ]; then
        printf '%s\n' "Dev stdout:"
        cat "$dev_stdout"
    fi

    if [ -s "$dev_stderr" ]; then
        printf '%s\n' "Dev stderr:"
        cat "$dev_stderr"
    fi

    printf '%s\n' "$*" >&2
    exit 1
}

trap cleanup EXIT INT TERM

(
    cd "$repo_root"
    qlot install
)

if can_connect; then
    fail "Port $port is already in use. Stop the existing listener before running the smoke test."
fi

(
    cd "$repo_root"
    qlot exec sbcl --load dev.lisp
) >"$dev_stdout" 2>"$dev_stderr" &
dev_pid=$!

deadline=$(( $(date +%s) + startup_timeout_seconds ))
while :; do
    if ! kill -0 "$dev_pid" 2>/dev/null; then
        fail "Development image exited before accepting connections."
    fi

    if can_connect; then
        break
    fi

    if [ "$(date +%s)" -ge "$deadline" ]; then
        fail "Timed out waiting for $host:$port to accept connections."
    fi

    sleep 0.25
done

(
    cd "$repo_root"
    SPECTACL_SMOKETEST_HOST="$host" \
    SPECTACL_SMOKETEST_PORT="$port" \
        timeout "$client_timeout_seconds" qlot exec sbcl --script tools/smoketest-client.lisp
) >"$client_stdout" 2>"$client_stderr" || fail "Smoke-test client failed."

if [ -s "$client_stdout" ]; then
    cat "$client_stdout"
fi

printf 'Smoke test passed against %s:%s.\n' "$host" "$port"
