#!/usr/bin/env bash
# Builds every package of pkgs/ with the type checker on (`capy check --types --toolchain`) into a
# scratch directory and fails when the checker reports anything: the packages declare no types a
# checker could find fault with, so the build must be silent.
#
#   scripts/check-types-pkgs.sh [CAPY]      CAPY defaults to stage-2/capy

set -euo pipefail
root=$(cd "$(dirname "$0")/.." && pwd)
capy=${1:-$root/stage-2/capy}

cd "$root"
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT

start=$(date +%s)
if ! "$capy" check --types --toolchain "$scratch" --packages pkgs > "$scratch/log" 2>&1; then
  cat "$scratch/log" >&2
  exit 1
fi
end=$(date +%s)

if grep -q 'type/' "$scratch/log"; then
  grep 'type/' "$scratch/log" >&2
  exit 1
fi
echo "capy check --types over pkgs/: $((end - start))s, no type diagnostics"
