#!/usr/bin/env bash
# Live smoke test with the sbcl on PATH (needs slynk; Nix provides it).
# Run from the repository root. Used by `nix run .#smoketest` and by the
# `smoketest` check of `nix flake check`. Starts dev.lisp on a free port
# (SPECTACL_PORT=0) and runs tools/smoketest-client.lisp against it.
set -eu

export CL_SOURCE_REGISTRY="$PWD//"
log=$(mktemp)
SPECTACL_PORT=0 sbcl --noinform --non-interactive --no-userinit --load dev.lisp >"$log" 2>&1 &
dev=$!
trap 'kill "$dev" 2>/dev/null || true; rm -f "$log"' EXIT

port=""
for _ in $(seq 1 240); do
  port=$(sed -n 's/^Slynk listening on localhost:\([0-9][0-9]*\)$/\1/p' "$log")
  if [ -n "$port" ]; then
    break
  fi
  if ! kill -0 "$dev" 2>/dev/null; then
    cat "$log"
    echo "Development image exited before Slynk was listening." >&2
    exit 1
  fi
  sleep 0.5
done
if [ -z "$port" ]; then
  cat "$log"
  echo "Timed out waiting for the development image." >&2
  exit 1
fi

SPECTACL_SMOKETEST_HOST=localhost SPECTACL_SMOKETEST_PORT="$port" \
  sbcl --noinform --non-interactive --no-userinit --load tools/smoketest-client.lisp
