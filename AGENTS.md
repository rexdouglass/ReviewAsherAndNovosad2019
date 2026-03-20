# Repository Working Rules

This repository is an R-side replication workspace for *Rural Roads and Local Economic Development* (Asher and Novosad, 2019). The vendored ICPSR package under `vendor/icpsr/109703-V2/` is treated as read-only.

## Ground-truth hierarchy

Use the following validation order and do not silently swap one level for another:

1. Published-output ground truth
   The paper PDF, the online appendix, and any recovered author-produced tables, figures, or run logs are the final authority for reported estimates, statistics, figures, and wording.
2. Intermediate-checkpoint ground truth
   Vendored `.dta` files shipped in the public package are canonical checkpoints for the DAG nodes that produce them. These files are valid targets for matching row counts, keys, constructed variables, sample flags, and descriptive summaries.
3. Input-source validation
   Lower-level source files validate ingestion and merge logic only. Matching a raw or upstream source file is not enough to claim that a final estimate is replicated.

## What this means in practice

- If an original Stata script starts from a shipped checkpoint such as `data/pmgsy/pmgsy_working_aer.dta`, it is acceptable to port downstream estimation code against that checkpoint before rebuilding the upstream constructor scripts.
- If we later port the upstream constructor chain, the R output should be compared against the shipped checkpoint `.dta` before it is used as a replacement input for downstream scripts.
- Matching a vendored checkpoint `.dta` is a data-state validation. Matching the paper is an output validation. Both matter and they are not interchangeable.

## Audit-versus-port rule

This project has two separate objectives and they must not be conflated:

1. `Port fidelity`
   Reproduce the original Stata processing choices as closely as possible in R.
2. `Audit and extension`
   After the port is stable, test robustness, questionable processing decisions, fragile assumptions, and alternative analyses.

Working rule:

- Do not treat a difference from the paper or vendored checkpoints as substantively interesting until the corresponding R node has already cleared the relevant parity gate.
- If a change is introduced only to improve checkpoint alignment, label it as `checkpoint-assisted` rather than silently treating it as an independent reconstruction.
- Prefer preserving both a stricter mode and a checkpoint-aligned mode when a raw-build node needs checkpoint targeting to match the vendored data.

Current explicit example:

- `R/code/create_pmgsy_aer.R` supports `proxy_reference_scope = "working"`, `"mainsample"`, or `"none"` for the legacy PMGSY proxy fallback.
- `working` is the best checkpoint-aligned mode.
- `none` is the stricter mode for investigating whether our remaining differences come from the bridge logic rather than the vendored checkpoint target.

## Tracking rule

Whenever a mirrored R script or data-preparation node materially changes, update the repository `README.md` tracker:

- `Node`
- `Checkpoint/input used`
- `Validation target`
- `Status`
- `Latest comparison`
- `Last updated`

Use these status labels:

- `not started`
- `mirror only`
- `runs`
- `checkpoint matched`
- `published output close`
- `published output matched`

If a node is fully ported in R but cannot execute because an external input is absent, keep it at `mirror only` and name the missing file(s) explicitly in `Latest comparison`.

If a node runs but the published paper and the distributed Stata logic appear to disagree, do not blur that into a generic status. Keep the best-fitting status label and state the discrepancy explicitly in `Latest comparison`, including which side currently matches more closely: the paper, the appendix, the shipped checkpoint, or the distributed Stata code.

If a node is unblocked with a documented proxy or replacement input rather than the original file, it may move to `runs`, but the proxy must be named explicitly in `Latest comparison`. Do not promote a proxy-backed node to `checkpoint matched` or any published-output status unless the output itself has been compared successfully against the relevant ground truth.

## Current checkpoint files to treat as stable nodes

- `vendor/icpsr/109703-V2/data/pmgsy/pmgsy_working_aer.dta`
- `vendor/icpsr/109703-V2/data/pmgsy/pmgsy_working_aer_mainsample.dta`
- `vendor/icpsr/109703-V2/data/ec_collapsed/ec13_collapse_village_pc01.dta`
- `vendor/icpsr/109703-V2/data/pc11/pc11_hpca_village_pc01.dta`
- `vendor/icpsr/109703-V2/data/ndvi/ndvi_pc01.dta`
- `vendor/icpsr/109703-V2/data/ndvi/evi_pc01.dta`

## Current R-side output locations

- Code mirrors live in `R/code/`
- R-side intermediate products live in `intermediate/`
- R-side rendered tables and figures live in `outputs/pmgsy/aer_shrug_r/`

## Canonical original-computation status

The generated status dashboard is the canonical live summary of the original computational replication:

- `docs/status-report.qmd`
- machine-readable DAG: `tracking/dag_nodes.csv`, `tracking/dag_edges.csv`
- curated paper touch points: `tracking/ground_truth_touchpoints.csv`
- helper/parsing logic: `scripts/reporting_helpers.R`

When reporting “how far we got” on the original computation, prefer the generated dashboard over freehand prose. The dashboard currently separates:

1. `High level`
   Paper-output replication status versus data-processing replication status.
2. `Medium level`
   Counts of tables, figures, tracker nodes, DAG nodes/edges, LOC, and DTA column counts.
3. `Low level`
   The full DAG of inputs, transformations, and outputs.

## Current original-computation baseline

This is the current baseline we are trying to preserve before doing audit or extension work:

- Top-level Stata-to-R structural mirroring: `47/47`
- Main public-use paper nodes at `published output close` or `published output matched`: `10/11`
- Main public-use paper nodes at serious validation or better: `11/11`
- Checkpoint-aligned constructor:
  - vendored working-file recall about `98.75%`
  - exact mainsample agreement: `11,432 / 11,432`
- Constructor mode-comparison result:
  - tested core paper outputs are unchanged between `proxy_reference_scope = "working"` and `proxy_reference_scope = "none"`

Interpretation:

- For the public-use main result, the R port now reproduces the paper’s central claims closely enough to use as the baseline for audit work.
- For full upstream data construction, the repo is still not an independent exact reconstruction. The remaining gaps are mainly the rebuilt-only working-file tail, the checkpoint-assisted PMGSY fallback, the proxy-backed SECC/spillover pieces, the slow `ndvi_validation_table.R` branch, and the proprietary consumption branch.

## Remaining original-computation gaps

Treat these as open computational-replication gaps, not yet as substantive findings about the paper:

- `R/code/roads_by_year.R`
  - checkpoint matched only; the published figure was manually assembled in the original workflow
- `R/code/create_pmgsy_aer.R`
  - exact on mainsample, but not exact on the full working-file key set
- `R/code/prep_pmgsy_aer.R`
  - still uses narrow checkpoint backfills/overlays for some EC13, SECC, and PC01 source fields
- `R/code/gen_spillover_data_indexes.R`
  - no longer a stub, but still partly checkpoint-assisted and weakest on unemployment/unclassifiable-labor spillovers
- `R/code/ndvi_validation_table.R`
  - runs remain slow and not yet promoted
- proprietary/raw-input branches
  - OMMS raw scrape, IHDS/SECC consumption branch, NSS branch

Keep this file aligned with the tracker in `README.md`.
