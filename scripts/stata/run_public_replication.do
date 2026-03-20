version 14.2

args base shrug

if `"`base'"' == "" {
  di as error "Usage: do run_public_replication.do <base_dir> <shrug_dir>"
  exit 198
}

if `"`shrug'"' == "" {
  di as error "Usage: do run_public_replication.do <base_dir> <shrug_dir>"
  exit 198
}

global base `"`base'"'
global shrug `"`shrug'"'
global pmgsy_code "$base/code"

capture confirm file "$pmgsy_code/settings.do"
if _rc {
  di as error "Could not find the replication code under $pmgsy_code"
  exit 601
}

do "$pmgsy_code/config.do"

clear all
set maxvar 30000
set more off

do "$pmgsy_code/settings.do"

/* Table 1: balance and summary stats */
do "$pmgsy_code/balance.do"

/* Table 2: first stage */
do "$pmgsy_code/first_stage.do"

/* Table 3: indices of major outcomes */
/* also produces Table A14 (spillovers) */
do "$pmgsy_code/family_index.do"

/* Table 4: transportation */
do "$pmgsy_code/transportation.do"

/* Table 5: labor market */
do "$pmgsy_code/labor.do"

/* Table 6: firms */
do "$pmgsy_code/firms.do"

/* Table 7: agriculture */
do "$pmgsy_code/agriculture.do"

/* Table 8: consumption, earnings and assets */
/* do "$pmgsy_code/cons_master_table.do" */

/* Figure 1: timeline (produced manually) */
do "$pmgsy_code/roads_by_year.do"

/* Figure 2: baseline balance */
do "$pmgsy_code/balance_fig.do"

/* Figure 3: running variable */
do "$pmgsy_code/running_var.do"

/* Figure 5: main outcomes reduced form */
do "$pmgsy_code/family_binscatter.do"

/* Figure 6: consumption distributional impacts */
/* do "$pmgsy_code/percentile_plot.do" */

/* Appendix Table 1: NDVI/EVI validation */
do "$pmgsy_code/ndvi_validation_table.do"

/* Appendix Table 2: summary statistics */
do "$pmgsy_code/table_pc01_sumstats.do"

/* Appendix Table 3: sectoral distribution of manual laborers */
/* do "$pmgsy_code/nss_manlab_sect_shares.do" */

/* Appendix Table 4: land distribution */
do "$pmgsy_code/acre_share.do"

/* Appendix Table 5: heterogeneity by land, age, gender */
do "$pmgsy_code/ag_land_gender.do"

/* Appendix Table 6: consumption prediction */
/* do "$pmgsy_code/ihds_impute_coefs.do" */

/* Appendix Table 7: consumption components */
do "$pmgsy_code/cons_disaggregated.do"

/* Appendix Table 8: consumption by education and occupation */
/* do "$pmgsy_code/cons_ed_occ_table.do" */

/* Appendix Table 9: placebo */
do "$pmgsy_code/placebo_index.do"

/* Appendix Table 10: main outcomes by kernel and band */
do "$pmgsy_code/family_index_altspecs.do"

/* Appendix Table 11: population, age, gender */
do "$pmgsy_code/pop_age_gender.do"

/* Appendix Table 12: unemployment */
do "$pmgsy_code/unemp.do"

/* Appendix Table 13: total sanitation campaign */
do "$pmgsy_code/tsc.do"

/* Appendix Figure 1: PMGSY population histogram */
do "$pmgsy_code/hl_pop_hist.do"
