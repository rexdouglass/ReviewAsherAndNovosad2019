bootstrap_pmgsy_config <- function() {
  if (exists("pmgsy_config", inherits = FALSE)) {
    return(invisible())
  }

  current <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  repeat {
    candidate <- file.path(current, "R", "code", "config.R")
    if (file.exists(candidate)) {
      source(candidate, chdir = FALSE, local = FALSE)
      return(invisible())
    }

    parent <- dirname(current)
    if (identical(parent, current)) {
      stop("Could not locate R/code/config.R from the current working directory.", call. = FALSE)
    }
    current <- parent
  }
}
bootstrap_pmgsy_config()
source(file.path(pmgsy_config$r_code, "prep_pmgsy_aer.R"), chdir = FALSE)

library(data.table)
library(haven)

vendor_path <- file.path(pmgsy_config$pmgsy_data, "pmgsy_working_aer.dta")
rebuilt_path <- file.path(pmgsy_config$pmgsy_data, "pmgsy_working_aer_r_rebuilt.dta")

key <- c("pc01_state_id", "pc01_district_id", "pc01_subdistrict_id", "pc01_village_id")
sample_vars <- c(
  "app_pr", "con00", "rd_band_ik", "secc_pop_ratio", "_m_pmgsy",
  "mainsample", "primary_school", "med_center", "elect", "tdist",
  "irr_share", "ln_land", "pc01_lit_share", "pc01_sc_share",
  "bpl_landed_share", "bpl_inc_source_sub_share", "bpl_inc_250plus",
  "nco2d_cultiv_share", "pc11_pca_tot_p", "secc_tot_p",
  "t", "left", "right", "vhg_dist_id", "kernel_tri_ik",
  "secc_nco04_1d_6_share", "secc_jobs_1d_p", "secc_nco04_2d_92_share",
  "secc_jobs_2d_p", "secc_nco04_1d_Y", "secc_nco04_1d_Z"
)
source_vars <- c(
  "pc01_vd_p_sch", "pc01_vd_medi_fac", "pc01_vd_power_all", "pc01_vd_dist_town",
  "pc01_vd_tot_irr", "pc01_vd_un_irr", "pc01_vd_app_pr", "pc01_pca_p_ill",
  "pc01_pca_p_sc", "pc01_pca_tot_p", "secc_tot_p"
)

cat("loading vendor\n")
vendor <- as.data.table(read_dta_robust(
  vendor_path,
  col_select = tidyselect::any_of(unique(c(key, sample_vars, source_vars)))
))
cat("loading rebuilt\n")
rebuilt <- as.data.table(read_dta_robust(
  rebuilt_path,
  col_select = tidyselect::any_of(unique(c(key, sample_vars, source_vars)))
))

harmonized <- harmonize_comparison_keys(vendor, rebuilt, key)
vendor <- harmonized$candidate
rebuilt <- harmonized$reference

setkeyv(vendor, key)
setkeyv(rebuilt, key)
cat("merging\n")
joined <- merge(vendor, rebuilt, by = key, suffixes = c(".vendor", ".rebuilt"))

vendor_main_keys <- unique(vendor[!is.na(mainsample) & mainsample == 1, ..key])
rebuilt_main_keys <- unique(rebuilt[!is.na(mainsample) & mainsample == 1, ..key])
vendor_only_main_keys <- fsetdiff(vendor_main_keys, rebuilt_main_keys)
rebuilt_only_main_keys <- fsetdiff(rebuilt_main_keys, vendor_main_keys)
vendor_main_state_village <- unique(vendor_main_keys[, .(pc01_state_id, pc01_village_id)])
rebuilt_main_state_village <- unique(rebuilt_main_keys[, .(pc01_state_id, pc01_village_id)])
vendor_only_state_village_overlap <- merge(
  unique(vendor_only_main_keys[, .(pc01_state_id, pc01_village_id)]),
  rebuilt_main_state_village,
  by = c("pc01_state_id", "pc01_village_id")
)
pmgsy_master_path <- file.path(pmgsy_config$pmgsytmp, "pmgsy2_pc01_master_village_fm.dta")
pmgsy_master_overlap <- 0L
if (file.exists(pmgsy_master_path) && nrow(vendor_only_main_keys)) {
  pmgsy_master <- as.data.table(read_dta_robust(
    pmgsy_master_path,
    col_select = tidyselect::any_of(c("pc01_state_id", "pc01_village_id"))
  ))
  vendor_only_sv <- unique(vendor_only_main_keys[, .(pc01_state_id, pc01_village_id)])
  harmonized_master <- harmonize_comparison_keys(vendor_only_sv, pmgsy_master, c("pc01_state_id", "pc01_village_id"))
  pmgsy_master_overlap <- nrow(merge(
    harmonized_master$candidate,
    harmonized_master$reference,
    by = c("pc01_state_id", "pc01_village_id")
  ))
}
cat("merged\n")

sample_vendor <- (
  !is.na(joined[["rd_band_ik.vendor"]]) &
    joined[["rd_band_ik.vendor"]] == 1 &
    !is.na(joined[["_m_pmgsy.vendor"]]) &
    joined[["_m_pmgsy.vendor"]] == 3 &
    !is.na(joined[["secc_pop_ratio.vendor"]]) &
    joined[["secc_pop_ratio.vendor"]] >= 0.8 &
    joined[["secc_pop_ratio.vendor"]] <= 1.2 &
    ((joined[["app_pr.vendor"]] == 0) | (joined[["con00.vendor"]] == 0))
)

sample_rebuilt <- (
  !is.na(joined[["rd_band_ik.rebuilt"]]) &
    joined[["rd_band_ik.rebuilt"]] == 1 &
    !is.na(joined[["_m_pmgsy.rebuilt"]]) &
    joined[["_m_pmgsy.rebuilt"]] == 3 &
    !is.na(joined[["secc_pop_ratio.rebuilt"]]) &
    joined[["secc_pop_ratio.rebuilt"]] >= 0.8 &
    joined[["secc_pop_ratio.rebuilt"]] <= 1.2 &
    ((joined[["app_pr.rebuilt"]] == 0) | (joined[["con00.rebuilt"]] == 0))
)

vendor_only <- joined[sample_vendor & !sample_rebuilt, , drop = FALSE]
rebuilt_only <- joined[!sample_vendor & sample_rebuilt, , drop = FALSE]
vendor_mainsample_only <- joined[joined[["mainsample.vendor"]] == 1 & joined[["mainsample.rebuilt"]] != 1, , drop = FALSE]
rebuilt_mainsample_only <- joined[joined[["mainsample.vendor"]] != 1 & joined[["mainsample.rebuilt"]] == 1, , drop = FALSE]

cat("joined rows:", nrow(joined), "\n")
cat("\nsample cross-tab\n")
print(table(sample_vendor, sample_rebuilt, useNA = "ifany"))
cat("\nmainsample cross-tab\n")
print(table(joined[["mainsample.vendor"]], joined[["mainsample.rebuilt"]], useNA = "ifany"))
cat("\ncounts\n")
cat("vendor-only sample rows:", nrow(vendor_only), "\n")
cat("rebuilt-only sample rows:", nrow(rebuilt_only), "\n")
cat("vendor-only mainsample rows:", nrow(vendor_mainsample_only), "\n")
cat("rebuilt-only mainsample rows:", nrow(rebuilt_mainsample_only), "\n")
cat("vendor-only mainsample keys:", nrow(vendor_only_main_keys), "\n")
cat("rebuilt-only mainsample keys:", nrow(rebuilt_only_main_keys), "\n")
cat("vendor-only mainsample state+village overlaps in rebuilt:", nrow(vendor_only_state_village_overlap), "\n")
cat("vendor-only mainsample keys present in rebuilt PMGSY master:", pmgsy_master_overlap, "\n")
if (nrow(vendor_only_main_keys)) {
  cat("\nvendor-only mainsample keys by state\n")
  print(vendor_only_main_keys[, .N, by = .(pc01_state_id)][order(-N)])
}

if (nrow(vendor_only)) {
  checks <- c(
    rd_band_fail = sum(is.na(vendor_only[["rd_band_ik.rebuilt"]]) | vendor_only[["rd_band_ik.rebuilt"]] != 1),
    merge_fail = sum(is.na(vendor_only[["_m_pmgsy.rebuilt"]]) | vendor_only[["_m_pmgsy.rebuilt"]] != 3),
    pop_missing = sum(is.na(vendor_only[["secc_pop_ratio.rebuilt"]])),
    pop_low = sum(!is.na(vendor_only[["secc_pop_ratio.rebuilt"]]) & vendor_only[["secc_pop_ratio.rebuilt"]] < 0.8),
    pop_high = sum(!is.na(vendor_only[["secc_pop_ratio.rebuilt"]]) & vendor_only[["secc_pop_ratio.rebuilt"]] > 1.2),
    noroad_fail = sum(!((vendor_only[["app_pr.rebuilt"]] == 0) | (vendor_only[["con00.rebuilt"]] == 0)), na.rm = TRUE) +
      sum(is.na(vendor_only[["app_pr.rebuilt"]]) & is.na(vendor_only[["con00.rebuilt"]]))
  )

  cat("\nwhy vendor sample rows fail rebuilt sample conditions\n")
  print(checks)

  cat("\nmissing sample vars within vendor-only rows (vendor, rebuilt)\n")
  for (var in c(sample_vars, source_vars)) {
    left <- paste0(var, ".vendor")
    right <- paste0(var, ".rebuilt")
    if (left %in% names(vendor_only) && right %in% names(vendor_only)) {
      cat(var, sum(is.na(vendor_only[[left]])), sum(is.na(vendor_only[[right]])), "\n")
    }
  }

  cat("\nsource diagnostics for vendor-only rows\n")
  diag_vars <- c(
    "secc_pop_ratio.vendor", "secc_pop_ratio.rebuilt",
    "pc11_pca_tot_p.vendor", "pc11_pca_tot_p.rebuilt",
    "secc_tot_p.vendor", "secc_tot_p.rebuilt",
    "nco2d_cultiv_share.vendor", "nco2d_cultiv_share.rebuilt"
  )
  diag_vars <- intersect(diag_vars, names(vendor_only))
  print(summary(as.data.frame(vendor_only[, ..diag_vars])))

  cat("\nvalue comparisons in vendor-only rows\n")
  comparisons <- c(
    secc_tot_equal = mean(vendor_only[["secc_tot_p.vendor"]] == vendor_only[["secc_tot_p.rebuilt"]], na.rm = TRUE),
    pc11_tot_equal = mean(vendor_only[["pc11_pca_tot_p.vendor"]] == vendor_only[["pc11_pca_tot_p.rebuilt"]], na.rm = TRUE),
    ratio_equal = mean(abs(vendor_only[["secc_pop_ratio.vendor"]] - vendor_only[["secc_pop_ratio.rebuilt"]]) < 1e-8, na.rm = TRUE),
    mean_secc_tot_vendor = mean(vendor_only[["secc_tot_p.vendor"]], na.rm = TRUE),
    mean_secc_tot_rebuilt = mean(vendor_only[["secc_tot_p.rebuilt"]], na.rm = TRUE),
    mean_pc11_tot_vendor = mean(vendor_only[["pc11_pca_tot_p.vendor"]], na.rm = TRUE),
    mean_pc11_tot_rebuilt = mean(vendor_only[["pc11_pca_tot_p.rebuilt"]], na.rm = TRUE),
    mean_ratio_vendor = mean(vendor_only[["secc_pop_ratio.vendor"]], na.rm = TRUE),
    mean_ratio_rebuilt = mean(vendor_only[["secc_pop_ratio.rebuilt"]], na.rm = TRUE)
  )
  print(comparisons)
}

if (nrow(rebuilt_only)) {
  checks_rebuilt <- c(
    rd_band_fail_vendor = sum(is.na(rebuilt_only[["rd_band_ik.vendor"]]) | rebuilt_only[["rd_band_ik.vendor"]] != 1),
    merge_fail_vendor = sum(is.na(rebuilt_only[["_m_pmgsy.vendor"]]) | rebuilt_only[["_m_pmgsy.vendor"]] != 3),
    pop_missing_vendor = sum(is.na(rebuilt_only[["secc_pop_ratio.vendor"]])),
    pop_low_vendor = sum(!is.na(rebuilt_only[["secc_pop_ratio.vendor"]]) & rebuilt_only[["secc_pop_ratio.vendor"]] < 0.8),
    pop_high_vendor = sum(!is.na(rebuilt_only[["secc_pop_ratio.vendor"]]) & rebuilt_only[["secc_pop_ratio.vendor"]] > 1.2),
    noroad_fail_vendor = sum(!((rebuilt_only[["app_pr.vendor"]] == 0) | (rebuilt_only[["con00.vendor"]] == 0)), na.rm = TRUE) +
      sum(is.na(rebuilt_only[["app_pr.vendor"]]) & is.na(rebuilt_only[["con00.vendor"]]))
  )

  cat("\nwhy rebuilt sample rows fail vendor sample conditions\n")
  print(checks_rebuilt)

  rebuilt_diag_vars <- c(
    "secc_pop_ratio.vendor", "secc_pop_ratio.rebuilt",
    "secc_tot_p.vendor", "secc_tot_p.rebuilt",
    "pc11_pca_tot_p.vendor", "pc11_pca_tot_p.rebuilt",
    "app_pr.vendor", "app_pr.rebuilt",
    "con00.vendor", "con00.rebuilt"
  )
  rebuilt_diag_vars <- intersect(rebuilt_diag_vars, names(rebuilt_only))

  cat("\nsource diagnostics for rebuilt-only sample rows\n")
  print(summary(as.data.frame(rebuilt_only[, ..rebuilt_diag_vars])))
}

if (nrow(vendor_mainsample_only)) {
  model_vars <- c(
    "nco2d_cultiv_share", "t", "left", "right",
    "primary_school", "med_center", "elect", "tdist", "irr_share",
    "ln_land", "pc01_lit_share", "pc01_sc_share",
    "bpl_landed_share", "bpl_inc_source_sub_share", "bpl_inc_250plus",
    "vhg_dist_id", "kernel_tri_ik"
  )

  cat("\nmissing model vars within vendor-only mainsample rows (vendor, rebuilt)\n")
  for (var in model_vars) {
    left <- paste0(var, ".vendor")
    right <- paste0(var, ".rebuilt")
    if (left %in% names(vendor_mainsample_only) && right %in% names(vendor_mainsample_only)) {
      cat(var, sum(is.na(vendor_mainsample_only[[left]])), sum(is.na(vendor_mainsample_only[[right]])), "\n")
    }
  }
}

if (nrow(rebuilt_mainsample_only)) {
  model_vars <- c(
    "nco2d_cultiv_share", "t", "left", "right",
    "primary_school", "med_center", "elect", "tdist", "irr_share",
    "ln_land", "pc01_lit_share", "pc01_sc_share",
    "bpl_landed_share", "bpl_inc_source_sub_share", "bpl_inc_250plus",
    "vhg_dist_id", "kernel_tri_ik"
  )

  cat("\nmissing model vars within rebuilt-only mainsample rows (vendor, rebuilt)\n")
  for (var in model_vars) {
    left <- paste0(var, ".vendor")
    right <- paste0(var, ".rebuilt")
    if (left %in% names(rebuilt_mainsample_only) && right %in% names(rebuilt_mainsample_only)) {
      cat(var, sum(is.na(rebuilt_mainsample_only[[left]])), sum(is.na(rebuilt_mainsample_only[[right]])), "\n")
    }
  }

  cat("\nweight diagnostics within rebuilt-only mainsample rows\n")
  if (all(c("kernel_tri_ik.vendor", "kernel_tri_ik.rebuilt") %in% names(rebuilt_mainsample_only))) {
    cat("vendor kernel <= 0", sum(rebuilt_mainsample_only[["kernel_tri_ik.vendor"]] <= 0, na.rm = TRUE), "\n")
    cat("rebuilt kernel <= 0", sum(rebuilt_mainsample_only[["kernel_tri_ik.rebuilt"]] <= 0, na.rm = TRUE), "\n")
    print(summary(as.data.frame(rebuilt_mainsample_only[, c("kernel_tri_ik.vendor", "kernel_tri_ik.rebuilt"), with = FALSE])))
  }
}
