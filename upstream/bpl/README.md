# BPL Proxy Builder

The original `bpl_fam_village.dta` file is not present in the public archive and does not have a normal public download path.

This folder therefore contains a clearly labeled fallback:

- `build_bpl_proxy_from_working.R`

What it does:

- reads the shipped `pmgsy_working_aer.dta` checkpoint
- extracts the three BPL controls already embedded in that checkpoint
- restores the pre-prep variable name `bpl_inc_source_subsistence_share`
- writes a compatibility `bpl_fam_village.dta`
- copies that compatibility file into `external/bpl/` for the R raw-build branch

What it does not do:

- reconstruct the original BPL 2002 microdata
- independently reproduce the village-level BPL collapse used by the authors
- remove checkpoint circularity from the raw-build branch

Use this builder only to unblock the pipeline while documenting that the BPL node remains proxy-backed.
