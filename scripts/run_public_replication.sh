#!/usr/bin/env bash
set -euo pipefail

script_dir=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
repo_root=$(cd "$script_dir/.." && pwd)

base_dir="$repo_root/vendor/icpsr/109703-V2"
shrug_dir="${1:-$repo_root/external/shrug}"
stata_bin="${STATA_BIN:-stata-mp}"
timestamp=$(date +%Y%m%d-%H%M%S)
log_path="$repo_root/logs/public-replication-$timestamp.log"

if [[ ! -d "$base_dir/code" ]]; then
  echo "Missing replication package at $base_dir" >&2
  exit 1
fi

if [[ ! -d "$shrug_dir" ]]; then
  echo "Missing SHRUG directory at $shrug_dir" >&2
  exit 1
fi

if ! command -v "$stata_bin" >/dev/null 2>&1; then
  echo "Could not find Stata binary: $stata_bin" >&2
  echo "Set STATA_BIN to stata-mp, stata-se, or a full executable path." >&2
  exit 1
fi

echo "Launching public-use replication"
echo "  base:  $base_dir"
echo "  shrug: $shrug_dir"
echo "  log:   $log_path"

"$stata_bin" -b do "$repo_root/scripts/stata/run_public_replication.do" "$base_dir" "$shrug_dir" >"$log_path" 2>&1

echo "Finished. See $log_path"
