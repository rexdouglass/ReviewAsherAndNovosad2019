# External Dependencies

Place non-repo dependencies here.

The main public dependency for this project is the SHRUG archive referenced by the original authors. The default wrapper expects it under `external/shrug/`, but you can also pass another path to `scripts/run_public_replication.sh`.

This directory also holds clearly labeled stand-ins when an original upstream input is unrecoverable but we need a compatibility file to keep moving through the R raw-build branch.

Current local stand-ins:

- `external/bpl/bpl_fam_village.dta`: synthetic proxy built from the shipped `pmgsy_working_aer.dta` checkpoint. This is for pipeline unblocking only and must not be described as an independent reconstruction of the original BPL 2002 input.
- Supporting provenance for that proxy lives under `upstream/bpl/`, especially `bpl_fam_village_proxy_report.txt` and `bpl_fam_village_proxy_column_audit.csv`.
