#!/usr/bin/env bash
# Usage: check-external-dylib.sh RELEASE_DIR FIXTURE
#
# Breaks a copy of the macOS release archive on purpose, the way a packaging
# regression would: its als loads libicuuc from a copy of the archive's own
# dylib directory placed outside the archive. Both the startup audit and the
# completed-load audit must reject it and name that copy.
set -euo pipefail

if [[ $# != 2 ]]; then
  echo "Usage: $0 RELEASE_DIR FIXTURE" >&2
  exit 64
fi

release="$(cd "$1" && pwd)"
fixture="$2"
scratch="$(mktemp -d "${RUNNER_TEMP:-${TMPDIR:-/tmp}}/als-external-dylib.XXXXXX")"
trap 'rm -rf "$scratch"' EXIT

cp -R "$release" "$scratch/leak"
# The whole dylib directory, so ICU's sibling libraries resolve next to it.
cp -R "$release/dylib" "$scratch/external"

ref="$(otool -L "$scratch/leak/als" | awk '/libicuuc/ {print $1}')"
[[ -n "$ref" ]] || { echo "::error::als does not reference libicuuc"; exit 1; }
target="$scratch/external/$(basename "$ref")"
[[ -f "$target" ]] || { echo "::error::no $(basename "$ref") in $release/dylib"; exit 1; }

install_name_tool -change "$ref" "$target" "$scratch/leak/als"
codesign -f -s - "$scratch/leak/als"
# dyld reports canonical paths (for example /private/var, not /var).
leaked="$(python -c 'import os, sys; print(os.path.realpath(sys.argv[1]))' "$target")"

rejected=0
for mode in startup completed-load; do
  args=("$scratch/leak/als" "$fixture")
  [[ "$mode" != startup ]] || args+=(--startup-only)
  if python .github/scripts/check-artifact-lsp.py "${args[@]}" > "$scratch/audit.log" 2>&1; then
    cat "$scratch/audit.log"
    echo "::error::the $mode audit passed an als that loads $leaked"
    exit 1
  fi
  cat "$scratch/audit.log"
  grep -F "loaded from outside the archive and the OS: $leaked" "$scratch/audit.log"
  echo "The $mode audit correctly rejected the external $leaked"
  rejected=$((rejected + 1))
done

[[ $rejected == 2 ]] || { echo "::error::only $rejected of 2 audits rejected the external library"; exit 1; }
