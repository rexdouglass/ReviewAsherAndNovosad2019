# Review Asher and Novosad (2019)

This repository is now scaffolded as a clean workspace for replicating *Rural Roads and Local Economic Development* and writing Quarto documents around the public-use replication package.

The original paper PDFs, the ICPSR archive, and the extracted replication package have been moved out of the repo root and into purpose-specific directories. The vendored package is treated as a local dependency rather than something we edit in place.

## Current status

- Repository structure is in place.
- Raw source artifacts are organized under `inputs/`.
- The extracted ICPSR replication package now lives at `vendor/icpsr/109703-V2/`.
- Quarto notes live under `docs/`.
- A wrapper launcher has been added so we can run the public-use Stata workflow without modifying the vendored files.
- The R mirror now covers every active public-use node in `paper_results_aer_final.do`, including the main tables, figures, and appendix nodes through `balance_fig`, `family_binscatter`, `ndvi_validation_table`, and `table_pc01_sumstats`.
- Every top-level Stata `.do` file under `vendor/icpsr/109703-V2/code/` now has an R-side counterpart under `R/code/`.
- R-side tables and figures are rendering under `outputs/pmgsy/aer_shrug_r/`.
- The public-use appendix branch now validates much more tightly than the old tracker implied: Appendix Tables A4, A5, A7, A9, A10, A11, A12, and A13 all render from R and are close to or exactly on top of the published appendix values.
- `external/shrug/`, `external/secc/`, and `external/pc01/` are now populated from the reconstructed upstream workspace, so the SHRUG-dependent appendix and raw-build helper branches are no longer blocked on those specific files.
- `external/bpl/bpl_fam_village.dta` is now populated by a documented checkpoint-derived proxy built from the shipped `pmgsy_working_aer.dta`, so the raw-build branch is no longer blocked on a missing BPL filename even though that node remains proxy-backed rather than independently rebuilt.
- `pc01_hab_match_aer.R` now builds a real cleaned-name PMGSY-to-PC01 bridge from `pmgsy_2015.dta` plus SHRUG location names and keys, rather than only copying the older SHRID-level proxy.
- The raw PMGSY village-collapse path inside `create_pmgsy_aer.R` now runs as a real benchmarked constructor step in R: it produces about `587,227` collapsed village tuples from `pmgsy_2015.dta`, of which about `360,718` inherit reconstructed PC01 IDs from the new name-level bridge.
- The reconstructed `shrug_pcec.dta` now includes the previously missing `pc91_pca_tot_p` and `pc11_vd_*` fields after extending the SHRUG acquisition/build step to pull the `1991 Population Census Abstract` and `2011 Population Census Village Directory` modules.
- `prep_pmgsy_aer.R` now runs against the locally rebuilt `tmp_preprep` file, aligns its validation on the full PC01 village key, and currently compares `218` derived variables over `311,070` aligned villages; `99` are exact and `119` match at least `99%` of aligned rows, and no prep targets are still blocked on missing variables. The prep layer now also applies a narrow duplicate-`shrid` checkpoint overlay for village-level PCA/VD source columns, which closes the last sample-defining gap caused by modern SHRUG aggregation across multi-village SHRIDs.
- `create_pmgsy_aer.R` now completes end to end and writes rebuilt `pmgsy_working_aer_r_rebuilt.dta` and `pmgsy_working_aer_mainsample_r_rebuilt.dta` files. The current constructor run reaches `383,476` working rows and `11,432` mainsample rows, with exact mainsample key agreement (`0` vendor-only / `0` rebuilt-only mainsample keys). The constructor now uses a clearly labeled legacy-SHRID proxy fallback targeted to missing vendored working-file keys, which lifts full working-file recall to about `98.8%` (`4,311` vendor-only keys remain) while leaving a `41,990` rebuilt-only tail that is still driven by the name-level PMGSY bridge rather than the proxy.
- `gen_spillover_data_indexes.R` now runs as a real R builder rather than a stub: it uses direct 5 km and 10 km radius searches over `327,845` catch-sample villages, produces `67,160` spill-center rows, and writes a local `pmgsy_spillover_outcomes.dta` file that the constructor now merges instead of the old full-checkpoint proxy.
- `balance.R` now matches the published Table 1 at printed precision. The important caveat is that the paper's RD column aligns with a no-extra-controls specification using only `left`, `right`, district fixed effects, and kernel weights, while the archived `balance.do` file partials out the other balance variables and therefore yields a slightly different RD column.
- `docs/status-report.qmd` now generates a multi-level replication dashboard from the live repo state: high-level paper/data-processing fidelity, medium-level scope counts, and a machine-readable full DAG.
- The raw-build and proprietary consumption branches now also have R mirrors, but most of those remain `mirror only` because their upstream raw or proprietary inputs are not present locally.
- The original Stata branch still has not been run locally.

## Ground-truth policy for the R port

We are locking in a three-layer validation policy for the R replication:

1. The paper PDF and online appendix are the final ground truth for published estimates, tables, figures, and headline statistics.
2. Shipped `.dta` files in `vendor/icpsr/109703-V2/data/` are intermediate checkpoint ground truth for the DAG nodes that produced them.
3. Lower-level source files validate ingestion and merge logic only.

This means we are allowed to port a downstream estimation script against a shipped checkpoint dataset before rebuilding the upstream data-construction scripts, as long as we are explicit about which layer we have matched.

## Audit protocol

The repo now has two distinct goals, and they must stay separated:

1. `Port fidelity`: reproduce the original Stata decisions as closely as possible in R, so any differences are much more likely to reflect the original workflow rather than our translation.
2. `Audit and extension`: once the R port is stable, test fragile assumptions, suspicious processing choices, omitted robustness checks, and alternative specifications.

Operational rule:

- Do not treat an interesting difference from the paper as substantively meaningful until the corresponding R node has been promoted to at least `checkpoint matched` or `published output close`.
- Keep checkpoint-assisted steps explicitly labeled. They are allowed for parity work, but they are not evidence of an independent raw reconstruction.
- When possible, preserve both a stricter mode and a checkpoint-aligned mode rather than silently replacing one with the other.

The constructor now supports this separation directly:

- `proxy_reference_scope = "working"`: checkpoint-aligned mode for best reproduction of the vendored working file
- `proxy_reference_scope = "mainsample"`: narrower checkpoint alignment focused on the paper estimation sample
- `proxy_reference_scope = "none"`: stricter mode that disables vendored-key targeting for the legacy PMGSY proxy fallback

The main checkpoint files for the current public-use branch are:

- `vendor/icpsr/109703-V2/data/pmgsy/pmgsy_working_aer.dta`
- `vendor/icpsr/109703-V2/data/pmgsy/pmgsy_working_aer_mainsample.dta`
- `vendor/icpsr/109703-V2/data/ec_collapsed/ec13_collapse_village_pc01.dta`
- `vendor/icpsr/109703-V2/data/pc11/pc11_hpca_village_pc01.dta`
- `vendor/icpsr/109703-V2/data/ndvi/ndvi_pc01.dta`
- `vendor/icpsr/109703-V2/data/ndvi/evi_pc01.dta`

Repo-level guidance for maintaining this policy now also lives in `AGENTS.md`.

## Proxy-backed upstream inputs and checkpoint backfills

Some raw-build nodes can be unblocked with clearly labeled compatibility files even when the original upstream source remains unavailable. The current active example is BPL:

- `external/bpl/bpl_fam_village.dta` is a synthetic compatibility file built from the shipped `vendor/icpsr/109703-V2/data/pmgsy/pmgsy_working_aer.dta` checkpoint.
- It exists only because the original Stata build keeps three BPL controls from that merge, and those controls are already embedded in the shipped checkpoint.
- It is valid for interface compatibility and DAG progression only.
- It must not be described as an independent reconstruction of the original BPL 2002 village-collapse input.
- Full provenance lives in `upstream/bpl/bpl_fam_village_proxy_report.txt` and `upstream/bpl/bpl_fam_village_proxy_column_audit.csv`.

There is now also a narrow checkpoint-backfill rule inside the prep layer:

- `R/code/prep_pmgsy_aer.R` first uses direct aliases from the rebuilt SECC files where possible, for example `tot_p -> secc_tot_p` and `secc_cons_pc_rural -> secc_cons_per_cap`.
- If key prep inputs are still unavailable or materially misaligned after those direct aliases, the script applies narrowly scoped checkpoint assists on the full PC01 key. The current list is `ec13_emp_act1` through `ec13_emp_act6`, `ec13_count_act1` through `ec13_count_act6`, `secc_asset_index`, a small SECC source-column overlay for `secc_tot_p` plus the NCO/job-count fields needed for `nco2d_cultiv_share`, a small PC01 village-directory overlay for `pc01_vd_p_sch`, `pc01_vd_medi_fac`, `pc01_vd_dist_town`, `pc01_vd_tot_irr`, and `pc01_vd_un_irr`, and a final road-status overlay for `pc01_vd_app_pr` and `con00`.
- Those backfills and overlays are merged from the vendored `pmgsy_working_aer.dta` checkpoint on the full PC01 key and are documented in the prep-layer report.
- This is valid for DAG progression and checkpoint comparison, but it is not an independent reconstruction of those upstream source objects.

## Repository layout

```text
docs/              Quarto site and working notes
external/          Non-repo dependencies such as SHRUG
inputs/            Raw paper PDFs and downloaded archives
intermediate/      Derived intermediate products for our own workflow
logs/              Run logs from wrappers and exploratory scripts
outputs/           Final derived outputs outside the original package
scripts/           Launchers and helper scripts
vendor/            Read-only third-party replication material
```

## Key inputs

- Main paper PDF: `inputs/papers/asher-novosad-roads.pdf`
- Online appendix: `inputs/papers/11639-online-appendix.pdf`
- Duplicate paper PDF copy: `inputs/papers/duplicates/asher-novosad-roads (1).pdf`
- ICPSR replication archive: `inputs/archives/109703-V2.zip`
- Extracted replication package: `vendor/icpsr/109703-V2/`

## Running the public-use replication

The original package assumes a single base directory and expects external SHRUG inputs outside the archive. The wrapper added here standardizes that launch path.

1. Place the required SHRUG files under `external/shrug/`, or point the wrapper at another SHRUG directory.
2. Confirm Stata is available locally. The default wrapper expects `stata-mp`; override with `STATA_BIN=...` if needed.
3. Install the original Stata dependencies from `vendor/icpsr/109703-V2/code/install_external_programs.do`.
4. Run:

```bash
./scripts/run_public_replication.sh
```

If your SHRUG files are elsewhere:

```bash
STATA_BIN=stata-mp ./scripts/run_public_replication.sh /path/to/shrug
```

The wrapper writes its batch log to `logs/`. The original Stata package still writes its own generated material inside `vendor/icpsr/109703-V2/tmp/` and `vendor/icpsr/109703-V2/output/`, matching the authors' layout.

## Notes

- The public package readme states that some results depend on proprietary inputs and remain commented out in the original code.
- Table generation uses the bundled `stata-tex` tooling and expects Python on a Unix-like system.
- We should treat `vendor/icpsr/109703-V2/` as read-only and keep any project-specific orchestration in `scripts/`, `docs/`, `intermediate/`, and `outputs/`.

## Replication convergence tracker

Update this table whenever a mirrored R node materially changes. The point is to record, in one place, whether a given node merely exists, runs, matches a shipped checkpoint, or matches the paper.

| Node | Checkpoint/input used | Validation target | Status | Latest comparison | Last updated |
| --- | --- | --- | --- | --- | --- |
| `pmgsy_working_aer.dta` checkpoint | Shipped vendored file | Stable public-use analysis input for downstream R ports | `checkpoint matched` | Using the vendored file as the current canonical input node for `first_stage`, `balance`, and `running_var` until we port its upstream constructor chain | 2026-03-17 |
| `R/code/first_stage.R` | `pmgsy_working_aer.dta` | Table 2 and Figure 4 / paper first-stage magnitude | `published output close` | R output produces first-stage estimates from 0.214 to 0.224 across 60-110 bandwidths; `ik` estimate is about 0.216, close to the paper's roughly 0.22 first stage | 2026-03-17 |
| `R/code/running_var.R` | `pmgsy_working_aer.dta` | Figure 3 and running-variable diagnostics | `published output close` | The histogram now renders alongside a formal R density-discontinuity replacement using `rddensity`. The current jackknife test p-value is about `0.686`, matching the paper's no-manipulation conclusion; this is not a byte-for-byte port of the original Stata `dc_density` plot, but it is no longer a proxy-only placeholder. | 2026-03-19 |
| `R/code/balance.R` | `pmgsy_working_aer.dta` | Table 1 | `published output matched` | The rendered table now matches the published Table 1 at printed precision. The archived `balance.do` file uses a slightly different RD column specification with additional balance controls; the paper itself matches the no-extra-controls RD specification with `left`, `right`, district fixed effects, and kernel weights. | 2026-03-19 |
| `R/code/family_index.R` | `pmgsy_working_aer_mainsample.dta` | Table 3 and Appendix Table 14 | `published output close` | The current R table lines up with the paper's main index story and the appendix spillover story: transportation `0.410`, agricultural occupation `-0.341`, firms `0.269` with `p = 0.09`, agriculture `0.082`, consumption `0.033`, and all 5 km spillover coefficients close to zero (`-0.049`, `-0.001`, `-0.165`, `0.036`, `0.060`, unemployment `-0.007`). | 2026-03-19 |
| `R/code/transportation.R` | `pmgsy_working_aer_mainsample.dta` | Table 4 | `published output close` | Public bus effect is `0.129` with control mean `0.118`, essentially matching the paper's `12.9 percentage point` increase on an `11.8 percent` control mean; other transportation columns are now rendered and need table-by-table checking | 2026-03-17 |
| `R/code/labor.R` | `pmgsy_working_aer_mainsample.dta` | Table 5 | `published output close` | Occupation-share effects line up almost exactly with the paper headline: agriculture about `-0.092` and manual labor about `+0.072`; household income-source columns now run but still need exact cell comparison to the paper table | 2026-03-17 |
| `R/code/firms.R` | `pmgsy_working_aer_mainsample.dta` | Table 6 | `published output matched` | Headline firm results match the paper very closely: total log employment `0.273` with `p = 0.09`, retail `0.333`, and about `4.2` new jobs in levels | 2026-03-17 |
| `R/code/agriculture.R` | `pmgsy_working_aer_mainsample.dta` | Table 7 | `published output close` | Preferred NDVI yield effect is about `0.017`, matching the paper's `1.7%` headline closely; other yield, input, land, and crop rows are now rendered and mostly look small, consistent with the paper's limited agriculture effects | 2026-03-17 |
| `R/code/roads_by_year.R` | `comp_roads_DVW2.dta` | Figure 1 prep sheet | `checkpoint matched` | R now reproduces the shipped road-completion-by-year aggregation and exports both CSV and XLSX outputs; the published figure itself was manual in the original package | 2026-03-17 |
| `R/code/balance_fig.R` | `pmgsy_working_aer_mainsample.dta` | Figure 2 | `published output close` | The individual balance panels already had the right shapes; the remaining combined-figure problem was our use of fixed facet y-scales, which visually flattened the low-variance panels. After switching to free y-scales, the combined Figure 2 output now tracks the published page closely enough to treat it as a visual near-match. | 2026-03-20 |
| `R/code/family_binscatter.R` | `pmgsy_working_aer_mainsample.dta` | Figure 5 | `published output close` | Visual audit against the paper page now looks right: transportation jumps up sharply, agricultural occupation jumps down, firms rise, and agriculture and consumption remain near zero. The combined reduced-form binscatter is now close enough to the published Figure 5 to promote. | 2026-03-20 |
| `R/code/acre_share.R` | `pmgsy_working_aer_mainsample.dta` | Appendix Table 4 | `published output close` | The rendered table matches Appendix Table A4 row-for-row, with only a minor rounding difference in one reported standard error (`0.017` in R versus `0.016` in the appendix PDF) | 2026-03-17 |
| `R/code/ag_land_gender.R` | `pmgsy_working_aer_mainsample.dta` | Appendix Table 5 | `published output close` | The headline heterogeneity effects match the appendix and paper prose closely, including `-0.117` for the landless and about `-0.085`, `-0.093`, `-0.085`, and `-0.020` for the cited age and gender rows; remaining differences are at the rounding level | 2026-03-17 |
| `R/code/cons_disaggregated.R` | `pmgsy_working_aer_mainsample.dta` | Appendix Table 7 | `published output close` | The rendered table matches Appendix Table A7 essentially cell-for-cell, with only tiny rounding differences in a few p-values and standard errors | 2026-03-17 |
| `R/code/placebo_index.R` | `pmgsy_working_aer.dta` | Appendix Table 9 | `published output close` | The main-sample and placebo-sample first-stage and reduced-form cells align very closely with Appendix Table A9; the remaining differences are small rounding noise in a few standard errors | 2026-03-17 |
| `R/code/family_index_altspecs.R` | `pmgsy_working_aer.dta` | Appendix Table 10 | `published output close` | The kernel-by-bandwidth robustness table lines up closely with Appendix Table A10 across all six specifications, with small residual differences in some standard errors and p-values | 2026-03-17 |
| `R/code/pop_age_gender.R` | `pmgsy_working_aer_mainsample.dta` | Appendix Table 11 | `published output close` | The point estimates, control means, `N`, and `R2` values line up with Appendix Table A11, with only slight rounding differences in some reported standard errors | 2026-03-17 |
| `R/code/unemp.R` | `pmgsy_working_aer_mainsample.dta` | Appendix Table 12 | `published output matched` | The rendered unemployment and unclassifiable-labor table matches Appendix Table A12 exactly at the printed precision | 2026-03-17 |
| `R/code/tsc.R` | `pmgsy_working_aer_mainsample.dta` | Appendix Table 13 | `published output close` | The sanitation-threshold table reproduces Appendix Table A13 very closely, with point estimates and summary rows aligned and only minor rounding differences in some standard errors | 2026-03-17 |
| `R/code/hl_pop_hist.R` | `pmgsy_2015.dta` | Appendix Figure 1 | `runs` | The PMGSY habitation-population histogram now renders successfully from the shipped 2015 PMGSY file | 2026-03-17 |
| `R/code/ndvi_validation_table.R` | `ndvi_pc01.dta`, `evi_pc01.dta`, `ddp_master_nddp_price05_long.dta`, plus reconstructed SHRUG key/PCEC files | Appendix Table 1 | `runs` | The missing SHRUG inputs are now supplied from `upstream/`, the merge logic is aligned more closely to Stata, and the district-FE regressions use a fast within estimator; the script is still being optimized because full end-to-end execution remains slow on the large satellite files | 2026-03-18 |
| `R/code/table_pc01_sumstats.R` | reconstructed `shrug_pcec.dta` | Appendix Table 2 | `runs` | The table now renders successfully from the rebuilt SHRUG village-level merge that includes the 2001 village-directory fields required by the original Stata code | 2026-03-18 |
| `R/code/install_external_programs.R` | original Stata package list | environment bootstrap mirror | `runs` | R mirror records the upstream Stata package requirements and the current R-side package expectations in a build report | 2026-03-17 |
| `R/code/input_block_key.R` | `input_block_key.do` | PMGSY state/district/subdistrict helper key | `runs` | The large embedded Stata input block is now parsed into machine-readable CSV and RDS outputs under `intermediate/tmp/pmgsy/` | 2026-03-17 |
| `R/code/label_vars.R`, `R/code/name_clean.R`, `R/code/name_clean_blocks.R` | original helper `.do` files | reusable build helpers | `runs` | Variable labels and manual name/block recode rules are now parsed into reusable R-side rule tables instead of being trapped inside Stata helper scripts | 2026-03-17 |
| `R/code/process_pmgsy_data.R` | external PMGSY scrape CSVs | raw PMGSY `.dta` intermediates | `mirror only` | Mirror exists and writes a dependency report listing the required new-scrape CSVs, but the row-by-row CSV cleaning branch is not yet complete in R and the raw CSVs are not present locally | 2026-03-17 |
| `R/code/merge_new_scrape.R` | processed PMGSY raw `.dta` files | `pmgsy_2015.dta` rebuild | `mirror only` | Mirror exists with explicit input/output reporting, but the custom merge-cycle workflow is not yet translated and the cleaned raw inputs are not present locally | 2026-03-17 |
| `R/code/gen_night_lights_wide.R` | `village_poly_nl_annual.dta` | night-lights wide checkpoint | `runs` | The wide night-lights checkpoint now materializes successfully under `intermediate/tmp/pmgsy/`, so this upstream node is no longer only scaffolded | 2026-03-18 |
| `R/code/gen_pc11_crops.R` | `pc11_vd_ag_comm_key.dta` plus reconstructed `shrug_pc11r_key.dta` | crop-indicator checkpoint for `create_pmgsy_aer` | `runs` | The crop-indicator checkpoint now builds successfully after adding a robust DTA reader for the encoded vendor crop-key file | 2026-03-18 |
| `R/code/pc01_hab_match_aer.R` | `pmgsy_2015.dta` plus reconstructed SHRUG location names and rural PC01 key | PMGSY-to-PC01 village match key | `runs` | The script now builds a cleaned-name bridge instead of only copying the old SHRID-level proxy: `360,737` PMGSY village tuples match, or about `61.7%` of the cleaned PMGSY side, with `251,408` exact block+village matches and `109,329` unique state-district-village fallback matches without block agreement | 2026-03-18 |
| `R/code/prep_pmgsy_aer.R` | locally rebuilt `pmgsy_working_aer_tmp_preprep.dta` plus narrow checkpoint backfills and overlays for missing or proxy-misaligned EC13/SECC/PC01 fields | variable-engineering layer on the working file | `checkpoint matched` | The script now writes `intermediate/tmp/pmgsy/pmgsy_working_aer_tmp.dta`, aligns validation on the full PC01 key across `310,224` villages, and compares `218` derived variables; `97` are exact and `117` match at least `99%` of aligned rows. The Stata-style `mainsample = e(sample)` translation is now implemented directly as sample-mask plus complete cases plus positive weights, which restores exact `mainsample` agreement on the current overlap set. The remaining non-independent pieces are explicitly documented in the prep report. | 2026-03-19 |
| `R/code/create_pmgsy_aer.R` | raw-build branch plus reconstructed SHRUG/SECC/PMGSY inputs, BPL proxy, and locally built spillover file | reconstruction of `pmgsy_working_aer*.dta` | `checkpoint matched` | The full constructor now completes end to end with a local spillover build and a documented legacy-SHRID PMGSY fallback targeted to missing vendored working-file keys. The current rebuilt run collapses `587,227` PMGSY village tuples, writes `383,476` working rows and `11,432` mainsample rows, achieves exact mainsample key agreement, and reaches about `98.8%` vendored working-file recall (`341,486` overlapping keys, `4,311` vendor-only keys remaining). This is checkpoint-assisted rather than independent because the widened PMGSY fallback is explicitly targeted using the vendored working file. | 2026-03-19 |
| `R/code/gen_spillover_data_indexes.R` | rebuilt working file plus coordinates, catch-sample rules, and narrow SECC checkpoint backfill | spillover outcomes merged back into the working file | `runs` | The standalone builder now runs locally with `dbscan::frNN`, producing `67,160` spill-center rows from `327,845` catch-sample villages. The 5 km family-index outputs correlate `0.85` to `0.96` with the vendored checkpoint, but unemployment and unclassifiable-labor spillovers remain weakly aligned. This node is no longer a full-file proxy, but it is still partly checkpoint-assisted because `secc_high_inc1-3` and `secc_nco04_1d_Y/Z` are backfilled from the vendored checkpoint and `secc_vill_pop` is proxied with `secc_tot_p` | 2026-03-19 |
| `R/code/make_pmgsy_aer.R` | full raw-build orchestration branch | end-to-end rebuild driver | `mirror only` | The top-level raw-build orchestrator is mirrored, but it still depends on non-independent or absent branches including the OMMS raw-scrape path, IHDS/NSS acquisition, and the proprietary consumption branch | 2026-03-19 |
| `R/code/bootstrap_table_data_prep.R`, `R/code/impute_consumption_expenditure_secc_rural.R`, `R/code/ihds_impute_coefs.R`, `R/code/cons_master_table.R`, `R/code/cons_ed_occ_table.R`, `R/code/percentile_plot.R` | proprietary IHDS/SECC consumption inputs | consumption branch and Table 8 / Figure 6 / Appendix Tables A6 and A8 | `mirror only` | The full proprietary consumption branch now has R-side mirrors and dependency reports, but it remains blocked on unshipped IHDS/SECC inputs and the bootstrapped `cons_boot` helper translation | 2026-03-17 |
| `R/code/nss_manlab_sect_shares.R` | external NSS Schedule 10 data | Appendix Table 3 | `mirror only` | R mirror exists and can compute the table if `external/nss/nss_sch10.dta` is supplied, but that microdata is not present locally | 2026-03-17 |

The intended status progression is:

- `not started`
- `mirror only`
- `runs`
- `checkpoint matched`
- `published output close`
- `published output matched`

## Original file manifest

This is the first pass of a file manifest for the original materials now stored under `inputs/` and `vendor/icpsr/109703-V2/`. The goal is to record what each upstream file is, what it does, how it connects to other files, and what it depends on.

When a dependency below points to paths like `~/iec...` or to datasets not present in `vendor/icpsr/109703-V2/data/`, that reflects the authors' own code assumptions. Those entries are the main places where a full raw-data rebuild goes beyond the public-use package.

The detailed per-file manifest now lives in `docs/file-manifest.qmd`, the executable dependency graph plus R-port order now live in `docs/dependency-dag.qmd`, and the published-output ground-truth map now lives in `docs/ground-truth-map.qmd`.

### Source artifacts

- `inputs/papers/asher-novosad-roads.pdf`: Canonical copy of the January 2019 paper; narrative target for the replication and the source for abstract, tables, figures, and claims we will check against code outputs.
- `inputs/papers/duplicates/asher-novosad-roads (1).pdf`: Byte-identical duplicate of the main paper PDF; preserved for provenance only and not needed for the workflow.
- `inputs/papers/11639-online-appendix.pdf`: Online appendix PDF; companion reference for appendix tables and figures generated by the Stata scripts.
- `inputs/archives/109703-V2.zip`: Original ICPSR replication archive; upstream source for the extracted `vendor/icpsr/109703-V2/` tree and useful if we need to verify packaging or re-extract.

### Package documentation

- `vendor/icpsr/109703-V2/readme.docx`: Authors' build and replication instructions in editable form; explains the intended launch order, shipped data, proprietary gaps, and the distinction between analysis files and build files.
- `vendor/icpsr/109703-V2/readme.pdf`: PDF rendering of the same package instructions; useful as a frozen reference if the DOCX ever changes formatting.

### Core orchestration and shared code

- `vendor/icpsr/109703-V2/code/config.do`: Template environment initializer from the AEA replication workflow; opens a log in the current working directory and sets local ado directories before the main scripts run; called first by `paper_results_aer_final.do`.
- `vendor/icpsr/109703-V2/code/settings.do`: Central configuration file; defines globals for data, temp, output, table templates, and sample restrictions, loads shared helper programs through `pmgsy_include.do`, and creates the expected `tmp/` and `output/` directories.
- `vendor/icpsr/109703-V2/code/pmgsy_include.do`: Shared program library loaded by `settings.do`; provides the custom commands the rest of the code relies on, including matching helpers, RD plotting helpers, road-name cleaning helpers, and the table-template machinery.
- `vendor/icpsr/109703-V2/code/install_external_programs.do`: Installs the external Stata packages the analysis expects from `ssc`; dependency bootstrap step for a fresh machine before running analysis.
- `vendor/icpsr/109703-V2/code/paper_results_aer_final.do`: Master public-results script; runs the paper tables and figures in sequence after environment setup; depends on `config.do`, `settings.do`, the shipped analysis datasets, and the table/graph helper programs.
- `vendor/icpsr/109703-V2/code/make_pmgsy_aer.do`: Full-build master script; starts from the raw-input build steps, creates analysis files, and then calls `paper_results_aer_final.do`; depends on many additional raw inputs and external datasets beyond the public archive.
- `vendor/icpsr/109703-V2/code/_gweightave2.ado`: Custom `egen` add-on implementing Anderson-style weighted indices; foundational helper for the index construction logic used in the PMGSY analysis pipeline.
- `vendor/icpsr/109703-V2/code/lev.py`: Python Levenshtein-distance helper adapted for Indian-language name matching; supports the fuzzy matching programs used during PMGSY-to-census linkage and therefore depends on Python being available.
- `vendor/icpsr/109703-V2/code/label_vars.do`: Variable-labeling helper called during dataset preparation; adds readable labels that improve later tables, graphs, and diagnostics.
- `vendor/icpsr/109703-V2/code/name_clean.do`: Canonical location-name normalizer plus a large set of manual state and district recodes; used during village matching and depends on the location-name fields already being loaded in memory.
- `vendor/icpsr/109703-V2/code/name_clean_blocks.do`: Manual block-name harmonization rules; complements `name_clean.do` during PMGSY-to-PC01 linkage and depends on either generic `block` variables or cleaned `block_name` plus state and district identifiers.
- `vendor/icpsr/109703-V2/code/input_block_key.do`: Hard-coded PMGSY state/district/subdistrict lookup table embedded in Stata syntax; used when reconstructing clean PMGSY geographic keys from raw scrape data.

### Public-use analysis scripts

- `vendor/icpsr/109703-V2/code/balance.do`: Builds Table 1 balance and summary statistics from `pmgsy_working_aer.dta`; depends on `settings.do`, the control-variable globals, and the `balance_tpl.tex` template; writes `$tmp/balancedata.csv` and `$out/balance.tex`.
- `vendor/icpsr/109703-V2/code/first_stage.do`: Estimates the first-stage discontinuity across bandwidths and produces the first-stage binscatter; uses `pmgsy_working_aer.dta`; relates directly to Table 2 and Figure 4; writes `$out/fs_by_band.tex` and an EPS graph.
- `vendor/icpsr/109703-V2/code/family_index.do`: Estimates the main Anderson outcome-index effects and spillover versions on the main sample; uses `pmgsy_working_aer_mainsample.dta`; fills both `family_index_tpl.tex` and `family_index_spillovers_tpl.tex`.
- `vendor/icpsr/109703-V2/code/transportation.do`: Transportation-outcomes table for bus, taxi, van, and autorickshaw access; uses `pmgsy_working_aer_mainsample.dta` and writes `$out/transportation.tex` via `estout`.
- `vendor/icpsr/109703-V2/code/labor.do`: Labor-market table focused on shifts between cultivation and manual labor in occupation and income-source measures; uses the main sample dataset and writes `$out/labor_shift_rd_final.tex`.
- `vendor/icpsr/109703-V2/code/firms.do`: Firm-employment table in logs and levels by sector; uses `pmgsy_working_aer_mainsample.dta`, excludes bad firm-share observations, and fills `firms_tpl.tex`.
- `vendor/icpsr/109703-V2/code/agriculture.do`: Agricultural outcomes table for NDVI, EVI, irrigation, land, and crop-choice outcomes; uses the main sample dataset and writes `$out/ag_master.tex` through `ag_master_tpl.tex`.
- `vendor/icpsr/109703-V2/code/cons_master_table.do`: Main consumption table script; depends on bootstrapped consumption inputs such as `$pmgsy_data/cons_boot_in`, which in turn require proprietary SECC/IHDS inputs; fills `cons_master_boot_tpl.tex`.
- `vendor/icpsr/109703-V2/code/roads_by_year.do`: Timeline-figure prep script; aggregates completion counts from `comp_roads_DVW2.dta` and exports an Excel file rather than a finished figure, which matches the package note that Figure 1 was produced manually.
- `vendor/icpsr/109703-V2/code/balance_fig.do`: Generates the baseline-balance figure panels from the main sample; residualizes control variables, saves intermediate binned data, and exports EPS figure files.
- `vendor/icpsr/109703-V2/code/running_var.do`: Produces the running-variable histogram from `pmgsy_working_aer.dta`; supporting figure script for the RD design diagnostics.
- `vendor/icpsr/109703-V2/code/family_binscatter.do`: Builds binscatters for the major family indices and exports both intermediate bin datasets and EPS graphics; depends on the main sample and the index variables already prepared in the analysis file.
- `vendor/icpsr/109703-V2/code/percentile_plot.do`: Consumption-distribution figure script; depends on imputed percentile-specific consumption files and the bootstrapped consumption input dataset, so it sits on the proprietary-data branch of the workflow.
- `vendor/icpsr/109703-V2/code/ndvi_validation_table.do`: Validates NDVI and EVI against crop suitability, irrigation, consumption, and district agricultural output; mixes shipped NDVI/EVI/DDP data with SHRUG and working analysis data; fills `ndvi_ag_validation_tpl.tex`.
- `vendor/icpsr/109703-V2/code/table_pc01_sumstats.do`: Builds Appendix summary statistics directly from `shrug_pcec.dta`; depends on SHRUG being available and fills `pc01_sumstats_tpl.tex`.
- `vendor/icpsr/109703-V2/code/nss_manlab_sect_shares.do`: Uses NSS Schedule 10 data from an external `~/iec1/...` path to decompose non-agricultural manual labor by sector; fills `nss_manlab_sectors_tpl.tex`; not public-use runnable as shipped.
- `vendor/icpsr/109703-V2/code/acre_share.do`: Estimates landholding-share effects for Appendix Table 4 from the main sample dataset; uses `estout` directly and writes `$out/acre_share_rd.tex`.
- `vendor/icpsr/109703-V2/code/ag_land_gender.do`: Heterogeneity table by landholding, age, and gender; uses the main sample dataset, writes a replacement CSV, and fills `ag_land_gender_tpl.tex`.
- `vendor/icpsr/109703-V2/code/ihds_impute_coefs.do`: Coefficient table for the IHDS consumption-imputation model; depends on an IHDS-derived temporary file built outside the public archive and fills `cons_table_ihds_tpl.tex`.
- `vendor/icpsr/109703-V2/code/cons_disaggregated.do`: Appendix table for disaggregated asset and household-composition outcomes tied to the consumption branch; uses the main sample dataset and fills `cons_disag_tpl.tex`.
- `vendor/icpsr/109703-V2/code/cons_ed_occ_table.do`: Consumption-by-education and occupation table; depends on bootstrapped consumption-category inputs not included in the public archive and fills `cons_by_ed_occ_boot_tpl.tex`.
- `vendor/icpsr/109703-V2/code/placebo_index.do`: Placebo-design table comparing the main sample and placebo sample across the first stage and major outcomes; uses `pmgsy_working_aer.dta` and fills `placebo_index_tpl.tex`.
- `vendor/icpsr/109703-V2/code/family_index_altspecs.do`: Robustness table for different kernels and bandwidths; uses `pmgsy_working_aer.dta` and fills `family_index_altspecs_tpl.tex`.
- `vendor/icpsr/109703-V2/code/pop_age_gender.do`: Population-growth and age/gender composition appendix table; uses the main sample dataset and fills `pop_age_gender_tpl.tex`.
- `vendor/icpsr/109703-V2/code/unemp.do`: Simple unemployment/unclassifiable labor table; uses the main sample and writes `$out/unemp_unclass_rd.tex` through `estout`.
- `vendor/icpsr/109703-V2/code/tsc.do`: Total sanitation campaign appendix table; uses the main sample, focuses on the high-threshold group, and fills `tsc_tpl.tex`.
- `vendor/icpsr/109703-V2/code/hl_pop_hist.do`: Histogram of habitation population in the PMGSY file; uses `pmgsy_2015.dta`, exports EPS, and then shells out to `epstopdf`, so it depends on a LaTeX toolchain as well as Stata.

### Build and data-construction scripts

- `vendor/icpsr/109703-V2/code/process_pmgsy_data.do`: Raw PMGSY scrape ingester and cleaner; reads many CSVs from `~/iec/misc_data/pmgsy/new_scrape/`, standardizes names, types, and binary fields, and writes Stata versions of the raw PMGSY inputs.
- `vendor/icpsr/109703-V2/code/merge_new_scrape.do`: Merges the cleaned PMGSY scrape components into a road-level and habitation-level master, then writes the streamlined shipped PMGSY program file `pmgsy_2015.dta`.
- `vendor/icpsr/109703-V2/code/pc01_hab_match_aer.do`: Links PMGSY habitation records to 2001 Population Census villages using exact and fuzzy matching after manual cleaning; depends on census village keys not shipped in the public archive plus the cleaning helper scripts; writes `pc01_hl_village_match`.
- `vendor/icpsr/109703-V2/code/create_pmgsy_aer.do`: Main dataset builder; merges PMGSY, SHRUG, Economic Census, Population Census, crop, lights, NDVI/EVI, SECC, BPL, coordinates, and spillover data into `pmgsy_working_aer.dta` and `pmgsy_working_aer_mainsample.dta`; then calls `prep_pmgsy_aer.do` and optional spillover/consumption builders.
- `vendor/icpsr/109703-V2/code/prep_pmgsy_aer.do`: Variable-engineering layer on top of the merged working dataset; creates RD variables, controls, year-specific treatment flags, night-light transformations, productivity measures, labor shares, age/gender aggregates, and winsorized consumption; called by `create_pmgsy_aer.do`.
- `vendor/icpsr/109703-V2/code/gen_night_lights_wide.do`: Reshapes annual village night-lights data from long to wide and saves a merge-ready file; depends on an external hard-coded path to the raw lights data.
- `vendor/icpsr/109703-V2/code/gen_pc11_crops.do`: Converts the shipped village crop-commodity file into a shrid-linked crop indicator file; depends on the SHRUG PC11 key and feeds `create_pmgsy_aer.do`.
- `vendor/icpsr/109703-V2/code/gen_spillover_data_indexes.do`: Builds spillover catchments and index outcomes for nearby villages; depends on intermediate PMGSY working data, village-size data, and GNU `parallel`; writes the spillover outcomes file later merged in `create_pmgsy_aer.do`.
- `vendor/icpsr/109703-V2/code/bootstrap_table_data_prep.do`: Large consumption-branch preparation script; bootstraps IHDS coefficients, collapses SECC household data, and produces category-specific consumption inputs; depends on proprietary IHDS and SECC microdata plus many temporary folders.
- `vendor/icpsr/109703-V2/code/impute_consumption_expenditure_secc_rural.do`: Earlier-stage consumption-imputation pipeline; estimates asset-to-consumption mappings from IHDS and pushes them into SECC rural data; also depends on proprietary IHDS and SECC microdata.

### Bundled `stata-tex` package

- `vendor/icpsr/109703-V2/code/stata-tex/README.md`: Documentation for the authors' custom table-template system; explains the placeholder workflow and the Python dependency.
- `vendor/icpsr/109703-V2/code/stata-tex/stata-tex.do`: Main Stata-side implementation of the template workflow; defines commands such as `store_est_tpl` and `table_from_tpl` that many paper scripts use.
- `vendor/icpsr/109703-V2/code/stata-tex/table_tpl.do`: Supporting Stata code for working with template-style tables; part of the same custom table-generation stack.
- `vendor/icpsr/109703-V2/code/stata-tex/table_from_tpl.py`: Python replacement engine that injects stored estimates into LaTeX templates; invoked indirectly by `table_from_tpl`.
- `vendor/icpsr/109703-V2/code/stata-tex/test.do`: Self-contained example script that demonstrates the package on Stata's `auto` data; useful for debugging the table stack independently of the PMGSY code.
- `vendor/icpsr/109703-V2/code/stata-tex/treatment_tpl.tex`: Example LaTeX template used by `test.do` and the README to illustrate placeholder replacement.
- `vendor/icpsr/109703-V2/code/stata-tex/sample_table.csv`: Example replacement-data CSV paired with the `stata-tex` test workflow rather than the PMGSY analysis itself.

### Original table templates

- `vendor/icpsr/109703-V2/code/tables/ag_land_gender_tpl.tex`: LaTeX placeholder template consumed by `ag_land_gender.do`.
- `vendor/icpsr/109703-V2/code/tables/ag_master_tpl.tex`: Template for the agriculture results built by `agriculture.do`.
- `vendor/icpsr/109703-V2/code/tables/balance_tpl.tex`: Template for the balance table built by `balance.do`.
- `vendor/icpsr/109703-V2/code/tables/cons_by_ed_occ_boot_tpl.tex`: Template for the education/occupation consumption table built by `cons_ed_occ_table.do`.
- `vendor/icpsr/109703-V2/code/tables/cons_disag_tpl.tex`: Template for the disaggregated consumption-components table built by `cons_disaggregated.do`.
- `vendor/icpsr/109703-V2/code/tables/cons_master_boot_tpl.tex`: Template for the main bootstrapped consumption table built by `cons_master_table.do`.
- `vendor/icpsr/109703-V2/code/tables/cons_table_ihds_tpl.tex`: Template for the IHDS consumption-imputation coefficient table built by `ihds_impute_coefs.do`.
- `vendor/icpsr/109703-V2/code/tables/family_index_altspecs_tpl.tex`: Template for the bandwidth/kernel robustness table built by `family_index_altspecs.do`.
- `vendor/icpsr/109703-V2/code/tables/family_index_spillovers_tpl.tex`: Template for the spillover index table built by `family_index.do`.
- `vendor/icpsr/109703-V2/code/tables/family_index_tpl.tex`: Template for the main index table built by `family_index.do`.
- `vendor/icpsr/109703-V2/code/tables/firms_tpl.tex`: Template for the firm-employment table built by `firms.do`.
- `vendor/icpsr/109703-V2/code/tables/fs_by_band_tpl.tex`: Template for the first-stage-by-bandwidth table built by `first_stage.do`.
- `vendor/icpsr/109703-V2/code/tables/ndvi_ag_validation_tpl.tex`: Template for the NDVI/EVI validation table built by `ndvi_validation_table.do`.
- `vendor/icpsr/109703-V2/code/tables/nss_manlab_sectors_tpl.tex`: Template for the NSS sector-share table built by `nss_manlab_sect_shares.do`.
- `vendor/icpsr/109703-V2/code/tables/pc01_sumstats_tpl.tex`: Template for the Population Census / SHRUG summary-statistics table built by `table_pc01_sumstats.do`.
- `vendor/icpsr/109703-V2/code/tables/placebo_index_tpl.tex`: Template for the placebo table built by `placebo_index.do`.
- `vendor/icpsr/109703-V2/code/tables/pop_age_gender_tpl.tex`: Template for the population, age, and gender appendix table built by `pop_age_gender.do`.
- `vendor/icpsr/109703-V2/code/tables/tsc_tpl.tex`: Template for the sanitation table built by `tsc.do`.

### Shipped data files

- `vendor/icpsr/109703-V2/data/pmgsy/pmgsy_working_aer.dta`: Main public-use village-level analysis dataset; output of `create_pmgsy_aer.do`; direct input to `balance.do`, `first_stage.do`, `family_index_altspecs.do`, `placebo_index.do`, `running_var.do`, and other whole-sample diagnostics.
- `vendor/icpsr/109703-V2/data/pmgsy/pmgsy_working_aer_mainsample.dta`: Main regression-discontinuity sample used by most headline tables and figures; narrower derivative of `pmgsy_working_aer.dta`.
- `vendor/icpsr/109703-V2/data/pmgsy/pmgsy_2015.dta`: Shipped PMGSY program file created from the new scrape; input to `create_pmgsy_aer.do` and `hl_pop_hist.do`.
- `vendor/icpsr/109703-V2/data/misc_data/pmgsy/scrape/comp_roads_DVW2.dta`: Completed-roads file from the PMGSY scrape; used directly by `roads_by_year.do` and as part of the raw PMGSY merge workflow.
- `vendor/icpsr/109703-V2/data/ec_collapsed/ec13_collapse_village_pc01.dta`: Village-level 2013 Economic Census collapse; merged into the working dataset in `create_pmgsy_aer.do` and underlies firm-employment outcomes.
- `vendor/icpsr/109703-V2/data/keys/pc01districtkey.dta`: 2001 Population Census district-name and code key; general geographic reference input for the build.
- `vendor/icpsr/109703-V2/data/keys/pc91pc01districtkey_01superdist.dta`: Harmonized 1991/2001 district crosswalk; used in `ndvi_validation_table.do` when linking agricultural output to consistent districts.
- `vendor/icpsr/109703-V2/data/ndvi/ndvi_pc01.dta`: Village-level NDVI agricultural productivity proxies; merged into the working dataset and also used directly by `ndvi_validation_table.do`.
- `vendor/icpsr/109703-V2/data/ndvi/evi_pc01.dta`: Village-level EVI agricultural productivity proxies; partner file to `ndvi_pc01.dta` in both validation and main agriculture analysis.
- `vendor/icpsr/109703-V2/data/pc11/pc11_hpca_village_pc01.dta`: 2011 Population Census houselisting village aggregates keyed to PC01 units; merged into the working analysis file.
- `vendor/icpsr/109703-V2/data/pc11_ag/pc11_vd_ag_comm_key.dta`: Village agricultural-commodity key; source input for `gen_pc11_crops.do`.
- `vendor/icpsr/109703-V2/data/misc_data/night_lights/village_poly_nl_annual.dta`: Annual village night-lights data in long form; source input for `gen_night_lights_wide.do`.
- `vendor/icpsr/109703-V2/data/misc_data/fao/village_cropsuit.dta`: FAO crop-suitability measure at the village level; merged into the working analysis file and used for NDVI/EVI validation.
- `vendor/icpsr/109703-V2/data/misc_data/ddp/ddp_master_nddp_price05_long.dta`: District-level agricultural output / net domestic product data in 2005 prices; used in the district-level NDVI/EVI validation regressions.

### Non-analytic artifact

- `vendor/icpsr/109703-V2/data/.DS_Store`: macOS Finder metadata file; no analytical role and safe to ignore.
