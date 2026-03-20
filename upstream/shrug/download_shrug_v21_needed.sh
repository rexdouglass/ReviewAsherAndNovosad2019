#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPDATA="${REPDATA:-$(cd "$SCRIPT_DIR/../.." && pwd)}"
UPSTREAM="${UPSTREAM:-$REPDATA/upstream}"

mkdir -p "$UPSTREAM/downloads"

python3 - "$UPSTREAM" <<'PY'
import json
import os
import sys
import urllib.request

upstream = sys.argv[1]
downloads = os.path.join(upstream, "downloads")
url = "https://www.devdatalab.org/shrug_download/data"
rows = json.loads(urllib.request.urlopen(url, timeout=60).read().decode("utf-8"))

targets = {
    ("Core keys", "Population Census keys"): "shrug-pc-keys-dta.zip",
    ("Core keys", "Shrug Location Names and Additional Keys"): "shrug-shrid-keys-dta.zip",
    ("Population Census", "1991 Population Census Abstract"): "shrug-pca91-dta.zip",
    ("Population Census", "2001 Population Census Abstract"): "shrug-pca01-dta.zip",
    ("Population Census", "2001 Population Census Village Directory"): "shrug-vd01-dta.zip",
    ("Population Census", "2011 Population Census Abstract"): "shrug-pca11-dta.zip",
    ("Population Census", "2011 Population Census Village Directory"): "shrug-vd11-dta.zip",
    ("Economic Census", "2013 Economic Census"): "shrug-ec13-dta.zip",
    ("Socio-Economic and Caste Census (2012)", "SECC Rural"): "shrug-secc-mord-rural-dta.zip",
    ("SECC consumption", "SECC Rural Consumption"): "shrug-secc-cons-rural-dta.zip",
    ("PMGSY roads", "PMGSY"): "shrug-pmgsy-dta.zip",
}

selected = []
for row in rows:
    key = (row.get("module_short_label"), row.get("table_short_label"))
    if key in targets and row.get("primary_download"):
        selected.append((targets[key], row["primary_download"]))

missing = sorted(set(targets.values()) - {name for name, _ in selected})
if missing:
    raise SystemExit(f"Could not resolve current signed URLs for: {', '.join(missing)}")

for filename, download_url in selected:
    out_path = os.path.join(downloads, filename)
    tmp_path = out_path + ".part"
    print(f"Downloading {filename}")
    with urllib.request.urlopen(download_url, timeout=600) as response, open(tmp_path, "wb") as handle:
      while True:
        chunk = response.read(1024 * 1024)
        if not chunk:
          break
        handle.write(chunk)
    os.replace(tmp_path, out_path)
    print(f"Saved {out_path}")
PY
