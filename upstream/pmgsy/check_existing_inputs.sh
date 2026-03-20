#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPDATA="${REPDATA:-$(cd "$SCRIPT_DIR/../.." && pwd)}"

echo "Searching existing replication tree for PMGSY construction inputs..."
find "$REPDATA" -name "*.dta" -exec basename {} \; 2>/dev/null | \
  grep -iE "sanction|habitat|progress|roadwise|physical|district.*key|state.*key" | \
  sort -u | sed 's/^/  /' || true
