#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPDATA="${REPDATA:-$(cd "$SCRIPT_DIR/.." && pwd)}"
UPSTREAM="${UPSTREAM:-$REPDATA/upstream}"

export REPDATA
export UPSTREAM

echo "============================================"
echo "Asher & Novosad (2020) Upstream Data Builder"
echo "============================================"
echo "REPDATA: $REPDATA"
echo "UPSTREAM: $UPSTREAM"
echo

mkdir -p \
  "$UPSTREAM"/{downloads,pmgsy,census_match,secc,ihds,nss,bpl} \
  "$UPSTREAM"/shrug/{keys,pc,ec,secc_cons,spatial,pmgsy_module}

if [[ "${DOWNLOAD_SHRUG_V20:-0}" == "1" ]]; then
  echo ">>> Downloading SHRUG v2.0 Harvard Dataverse archive..."
  "$UPSTREAM/shrug/download_shrug_v20_dataverse.sh"
fi

echo ">>> Organizing ZIP downloads from $UPSTREAM/downloads ..."
cd "$UPSTREAM/downloads"
shopt -s nullglob
for f in *.zip; do
  unzip -n "$f" -d "${f%.zip}" >/dev/null 2>&1 || true
done
shopt -u nullglob

find . -name "pc01r_shrid_key.dta" -exec cp -f {} "$UPSTREAM/shrug/keys/" \; 2>/dev/null || true
find . -name "pc11r_shrid_key.dta" -exec cp -f {} "$UPSTREAM/shrug/keys/" \; 2>/dev/null || true
find . -name "pc01_pca_shrid.dta" -exec cp -f {} "$UPSTREAM/shrug/pc/" \; 2>/dev/null || true
find . -name "pc01_pca_r_shrid.dta" -exec cp -f {} "$UPSTREAM/shrug/pc/" \; 2>/dev/null || true
find . -name "pc01_pca_clean_shrid.dta" -exec cp -f {} "$UPSTREAM/shrug/pc/" \; 2>/dev/null || true
find . -name "pc01_vd_clean_shrid.dta" -exec cp -f {} "$UPSTREAM/shrug/pc/" \; 2>/dev/null || true
find . -name "pc91_pca_clean_shrid.dta" -exec cp -f {} "$UPSTREAM/shrug/pc/" \; 2>/dev/null || true
find . -name "pc91_pca_shrid.dta" -exec cp -f {} "$UPSTREAM/shrug/pc/" \; 2>/dev/null || true
find . -name "pc11_pca_shrid.dta" -exec cp -f {} "$UPSTREAM/shrug/pc/" \; 2>/dev/null || true
find . -name "pc11_pca_r_shrid.dta" -exec cp -f {} "$UPSTREAM/shrug/pc/" \; 2>/dev/null || true
find . -name "pc11_pca_clean_shrid.dta" -exec cp -f {} "$UPSTREAM/shrug/pc/" \; 2>/dev/null || true
find . -name "pc11_vd_clean_shrid.dta" -exec cp -f {} "$UPSTREAM/shrug/pc/" \; 2>/dev/null || true
find . -name "ec13_shrid.dta" -exec cp -f {} "$UPSTREAM/shrug/ec/" \; 2>/dev/null || true
find . -name "ec05_shrid.dta" -exec cp -f {} "$UPSTREAM/shrug/ec/" \; 2>/dev/null || true
find . -name "secc_cons_rural_shrid.dta" -exec cp -f {} "$UPSTREAM/shrug/secc_cons/" \; 2>/dev/null || true
find . -name "secc_rural_shrid.dta" -exec cp -f {} "$UPSTREAM/shrug/secc_cons/" \; 2>/dev/null || true
find . -name "pmgsy_shrid.dta" -exec cp -f {} "$UPSTREAM/shrug/pmgsy_module/" \; 2>/dev/null || true
find . -name "pmgsy_2015_shrid.dta" -exec cp -f {} "$UPSTREAM/shrug/pmgsy_module/" \; 2>/dev/null || true
find . -iname "*spatial*.dta" -exec cp -f {} "$UPSTREAM/shrug/spatial/" \; 2>/dev/null || true
find . -iname "*centroid*.dta" -exec cp -f {} "$UPSTREAM/shrug/spatial/" \; 2>/dev/null || true

echo ">>> Organizing IHDS downloads from $UPSTREAM/downloads ..."
find . -iname "*36151*.zip" -exec unzip -n {} -d "$UPSTREAM/ihds" \; >/dev/null 2>&1 || true
find . -path "*ihds*" -iname "*.dta" -exec cp -f {} "$UPSTREAM/ihds/" \; 2>/dev/null || true

echo ">>> Building merged SHRUG files..."
Rscript "$UPSTREAM/shrug/build_shrug_pcec.R"
Rscript "$UPSTREAM/shrug/rename_shrug_keys.R"

echo ">>> Building SECC equivalents..."
Rscript "$UPSTREAM/secc/build_secc_equivalents.R"

echo ">>> Building coordinate and village-match proxies..."
Rscript "$UPSTREAM/census_match/build_village_coords.R"
Rscript "$UPSTREAM/census_match/build_pmgsy_village_match_proxy.R"

if compgen -G "$UPSTREAM/ihds/*.dta" > /dev/null; then
  echo ">>> Building IHDS rural extract..."
  Rscript "$UPSTREAM/ihds/build_ihds_rural.R"
else
  echo ">>> SKIP: no IHDS .dta files in $UPSTREAM/ihds"
fi

echo ">>> NSS status..."
Rscript "$UPSTREAM/nss/build_nss_sch10.R"

echo ">>> PMGSY helper checks..."
"$UPSTREAM/pmgsy/check_existing_inputs.sh"
Rscript "$UPSTREAM/pmgsy/inspect_shrug_pmgsy.R"
"$UPSTREAM/pmgsy/check_wayback_omms.sh"

echo ">>> Building BPL proxy from shipped checkpoint..."
Rscript "$UPSTREAM/bpl/build_bpl_proxy_from_working.R"

echo ">>> BPL status..."
Rscript "$UPSTREAM/bpl/check_bpl_in_main.R"

echo
echo "============================================"
echo "DONE. Review warnings above for missing manual downloads."
echo
echo "Manual steps still required:"
echo "  1. Download SHRUG v2.1 modules in a browser from https://www.devdatalab.org/shrug_download/"
echo "     Save ZIPs to: $UPSTREAM/downloads/"
echo "  2. Download IHDS-II Stata files from https://www.icpsr.umich.edu/web/DSDR/studies/36151"
echo "     Save to: $UPSTREAM/ihds/ or $UPSTREAM/downloads/"
echo "  3. Download NSS 68th Round Schedule 10 from http://microdata.gov.in/nada43/index.php/catalog/127"
echo "     Save to: $UPSTREAM/nss/"
echo "  4. Contact the authors for the original BPL 2002 input or omitted build intermediates if needed."
echo "     The repo now builds a checkpoint-derived BPL compatibility proxy automatically, but that does not replace the original source."
echo
echo "Unavailable or likely blocked:"
echo "  - raw OMMS CSV scrape bundle from the retired portal"
echo "  - original ML Infomap village coordinates"
echo "  - BPL 2002 microdata without author or Ministry access"
echo "============================================"
