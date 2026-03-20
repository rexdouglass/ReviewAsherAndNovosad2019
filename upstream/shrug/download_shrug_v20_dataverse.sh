#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPDATA="${REPDATA:-$(cd "$SCRIPT_DIR/../.." && pwd)}"
UPSTREAM="${UPSTREAM:-$REPDATA/upstream}"
OUT="$UPSTREAM/downloads/shrug_v2.0_full.zip"
TMP_OUT="$OUT.part"
URL="https://dataverse.harvard.edu/api/access/dataset/:persistentId/?persistentId=doi:10.7910/DVN/DPESAK"

mkdir -p "$UPSTREAM/downloads"
echo "Downloading SHRUG v2.0 bundle to $OUT"
rm -f "$TMP_OUT"
curl -fL --retry 3 --retry-delay 5 -o "$TMP_OUT" "$URL"
mv "$TMP_OUT" "$OUT"
echo "Saved: $OUT"
