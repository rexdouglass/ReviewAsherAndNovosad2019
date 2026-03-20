# Upstream Input Reconstruction

This directory holds scripts and staged data for recovering the upstream inputs omitted from the public ICPSR replication package.

The code is split into two kinds of work:

- automatic organization and reconstruction for files we can build locally once source downloads exist
- manual acquisition notes for datasets that require a browser login, a JS-driven portal, or direct author contact

## Layout

- `downloads/`: temporary landing area for downloaded ZIPs and raw bundles
- `shrug/`: SHRUG modules, key compatibility files, and merged `shrug_pcec.dta`
- `secc/`: SECC-equivalent village aggregates rebuilt from SHRUG modules
- `census_match/`: proxies for the omitted habitation and coordinate match files
- `ihds/`: IHDS-II downloads and the rural extract builder
- `nss/`: NSS staging area and parsing stub
- `pmgsy/`: PMGSY helper scripts and inventory checks
- `bpl/`: BPL status checks, proxy builder, and provenance outputs

## Default Paths

If `REPDATA` is unset, the scripts assume the repo root is the replication data root. If `UPSTREAM` is unset, the scripts use `"$REPDATA/upstream"`.

## Current acquisition state

The repo now already contains the programmatically accessible SHRUG modules needed for the public-use and early raw-build branches. Running `./upstream/run_all.sh` currently rebuilds:

- `shrug/shrug_pcec.dta`
- `shrug/shrug_pc01r_key.dta`
- `shrug/shrug_pc11r_key.dta`
- `secc/village_collapsed_master_dupsdrop.dta`
- `secc/village_consumption_imputed_pc01.dta`
- `census_match/village_coords_clean.dta`
- `census_match/pc01_hl_village_match.dta`
- `bpl/bpl_fam_village.dta` as a checkpoint-derived compatibility proxy

An external openICPSR V1 versus V2 inventory check also suggests that the public archive exposed the same 15 shipped files in both versions. Operationally, that means the upstream build files missing from this repo were probably absent from both public releases rather than lost in the V2 update.

The SHRUG acquisition/build path now also pulls:

- `1991 Population Census Abstract`
- `2011 Population Census Village Directory`

That change matters because the rebuilt `shrug_pcec.dta` now contains the legacy fields `pc91_pca_tot_p`, `pc11_vd_land_misc_trcp`, `pc11_vd_land_nt_swn`, `pc11_vd_bus_gov`, and `pc11_vd_bus_priv`, which the original Stata constructor expects.

With those SHRUG modules plus the current SECC, coordinate, and BPL proxy rebuilds in place, the R-side `create_pmgsy_aer.R` constructor now completes end to end. The constructor now also supports a documented legacy-SHRID PMGSY fallback targeted to missing vendored working-file keys, which lifts vendored working-file recall to about `98.8%` while preserving exact vendored mainsample agreement. The remaining non-independent pieces are narrower than before:

- `prep_pmgsy_aer.R` still uses direct SECC aliases plus a small checkpoint backfill for `ec13_emp_act1-6`, `ec13_count_act1-6`, and `secc_asset_index`
- `create_pmgsy_aer.R` now uses a checkpoint-assisted PMGSY proxy fallback targeted to missing vendored working-file keys; this improves reproduction of `pmgsy_working_aer.dta`, but it is not an independent raw reconstruction of the original name-level PMGSY bridge
- `gen_spillover_data_indexes.R` now runs locally, but it still needs a narrow checkpoint backfill for `secc_high_inc1-3` and `secc_nco04_1d_Y/Z`, and it currently uses `secc_tot_p` as the proxy for `secc_vill_pop`
- the OMMS raw-scrape branch, IHDS branch, NSS branch, and proprietary consumption branch remain outside the currently runnable path

## Manual Downloads Still Needed

### SHRUG v2.1

There are now two acquisition paths:

- preferred automated path: `./upstream/shrug/download_shrug_v21_needed.sh`
- manual browser fallback at `https://www.devdatalab.org/shrug_download/`

The automated path queries the live `shrug_download/data` feed and downloads the current signed DTA ZIP URLs for the minimum required modules.

Modules targeted by the automated script:

- `Population Census keys`
- `Shrug Location Names and Additional Keys`
- `1991 Population Census Abstract`
- `2001 Population Census Abstract`
- `2001 Population Census Village Directory`
- `2011 Population Census Abstract`
- `2011 Population Census Village Directory`
- `2013 Economic Census`
- `SECC Rural`
- `SECC Rural Consumption`
- `PMGSY roads`

### IHDS-II

Register at `https://www.icpsr.umich.edu/web/DSDR/studies/36151`, download the individual and household Stata files, and place them in `upstream/ihds/` or `upstream/downloads/`.

### NSS 68th Round Schedule 10

Register at `http://microdata.gov.in/nada43/index.php/catalog/127`, download the fixed-width microdata and record layouts, and place them in `upstream/nss/`.

## Programmatic Download

The only large public upstream bundle with a direct URL is the older SHRUG Harvard Dataverse archive. Use:

```bash
DOWNLOAD_SHRUG_V20=1 ./upstream/run_all.sh
```

That downloads the full v2.0 bundle to `upstream/downloads/shrug_v2.0_full.zip`. It is large and optional because the preferred v2.1 download path is browser-driven.

## Known Hard Blockers

- original OMMS raw CSV scrape bundle from the retired `omms.nic.in` portal
- original ML Infomap village coordinates
- BPL 2002 microdata unless the authors or Ministry provide access

## Runner

```bash
./upstream/run_all.sh
```

The runner is safe to execute before the manual downloads exist. Missing-input branches print warnings and continue.

At the current repo state, the remaining non-SHRUG missing-input blockers are:

- `upstream/ihds/` is still empty because IHDS-II requires ICPSR login/acceptance
- `upstream/nss/` is still empty because NSS requires portal registration and manual layout handling
- the original `bpl_fam_village.dta` source remains unavailable even though the repo now builds a documented compatibility proxy for that filename
