# BPL Proxy

This directory contains a synthetic compatibility file for the missing `bpl_fam_village.dta` input.

It was built from the shipped `pmgsy_working_aer.dta` checkpoint, not from original BPL 2002 microdata.

Files:
- `bpl_fam_village.dta`: compatibility DTA used by the R raw-build branch
- `../../upstream/bpl/bpl_fam_village_proxy_report.txt`: provenance, transformation, and integrity report
- `../../upstream/bpl/bpl_fam_village_proxy_column_audit.csv`: column-by-column mapping and missingness audit

Rules for interpretation:
- Treat this as a proxy for interface compatibility and DAG progression only.
- Do not describe it as an independently reconstructed upstream BPL input.
- Do not use its existence to claim that the raw-build branch is fully independent of the shipped checkpoint.
- If a downstream output uses this file anywhere in its lineage, describe that node as proxy-backed until the original BPL source is recovered.
