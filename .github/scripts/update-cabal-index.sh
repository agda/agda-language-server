#!/usr/bin/env bash
set -euo pipefail

if [[ $# != 1 ]]; then
  echo "Usage: $0 CABAL_EXECUTABLE" >&2
  exit 64
fi

# Verbose output includes failed primary/mirror requests that Cabal otherwise
# hides behind its final fallback error. Retry the update only, not builds.
for attempt in 1 2 3; do
  echo "Cabal index update: attempt $attempt/3"
  if "$1" update -v2; then
    exit 0
  else
    status=$?
  fi

  if [[ $attempt == 3 ]]; then
    echo "::error::Cabal index update failed after 3 attempts (exit $status)" >&2
    exit "$status"
  fi

  delay=10
  [[ $attempt != 2 ]] || delay=30
  echo "::warning::Cabal index update failed (exit $status); retrying in ${delay}s" >&2
  sleep "$delay"
done
