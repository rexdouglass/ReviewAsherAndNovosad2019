args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
script_path <- if (length(file_arg)) {
  normalizePath(sub("^--file=", "", file_arg[[1]]), winslash = "/", mustWork = TRUE)
} else {
  NA_character_
}
upstream_dir <- Sys.getenv("UPSTREAM", unset = "")
if (!nzchar(upstream_dir)) {
  if (!is.na(script_path)) {
    upstream_dir <- normalizePath(file.path(dirname(script_path), ".."), winslash = "/", mustWork = TRUE)
  } else if (dir.exists("upstream")) {
    upstream_dir <- normalizePath("upstream", winslash = "/", mustWork = TRUE)
  } else if (basename(getwd()) == "upstream") {
    upstream_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  } else {
    stop("Could not infer UPSTREAM. Set the UPSTREAM environment variable.", call. = FALSE)
  }
}

source(file.path(upstream_dir, "common.R"))
require_pkg("haven")
require_pkg("tidyselect")

repdata_dir <- detect_repdata_dir(upstream_dir)
main_path <- find_main_analysis_path(repdata_dir)
if (is.na(main_path)) {
  warn_missing("Could not locate pmgsy_working_aer.dta for BPL proxy construction.")
  stopless(0L)
}

proxy_dir <- file.path(upstream_dir, "bpl")
external_dir <- file.path(repdata_dir, "external", "bpl")
ensure_dir(proxy_dir)
ensure_dir(external_dir)

required_columns <- c(
  "pc01_state_id",
  "pc01_village_id",
  "bpl_landed_share",
  "bpl_inc_source_sub_share",
  "bpl_inc_250plus",
  "_m_bpl_fam"
)

main_names <- names(haven::read_dta(main_path, n_max = 0))
missing_columns <- setdiff(required_columns, main_names)
if (length(missing_columns)) {
  stop(
    "Cannot build BPL proxy because pmgsy_working_aer.dta is missing required columns: ",
    paste(missing_columns, collapse = ", "),
    call. = FALSE
  )
}

source_data <- as.data.frame(haven::read_dta(
  main_path,
  col_select = tidyselect::all_of(required_columns)
))

source_data <- source_data[
  !is.na(source_data$pc01_state_id) & !is.na(source_data$pc01_village_id),
  ,
  drop = FALSE
]

key_text <- paste(source_data$pc01_state_id, source_data$pc01_village_id, sep = "::")
duplicate_keys <- duplicated(key_text)
if (any(duplicate_keys)) {
  stop(
    "Cannot build BPL proxy because pmgsy_working_aer.dta has duplicate pc01_state_id/pc01_village_id keys in the selected BPL columns.",
    call. = FALSE
  )
}

data <- source_data
data$bpl_inc_source_subsistence_share <- data$bpl_inc_source_sub_share
data <- data[c(
  "pc01_state_id",
  "pc01_village_id",
  "bpl_landed_share",
  "bpl_inc_source_subsistence_share",
  "bpl_inc_250plus"
)]

proxy_dta <- file.path(proxy_dir, "bpl_fam_village.dta")
proxy_csv <- file.path(proxy_dir, "bpl_fam_village.csv")
proxy_report <- file.path(proxy_dir, "bpl_fam_village_proxy_report.txt")
proxy_audit <- file.path(proxy_dir, "bpl_fam_village_proxy_column_audit.csv")
external_dta <- file.path(external_dir, "bpl_fam_village.dta")
external_readme <- file.path(external_dir, "README.md")

haven::write_dta(data, proxy_dta)
utils::write.csv(data, proxy_csv, row.names = FALSE)
invisible(file.copy(proxy_dta, external_dta, overwrite = TRUE))

column_audit <- data.frame(
  output_name = c(
    "pc01_state_id",
    "pc01_village_id",
    "bpl_landed_share",
    "bpl_inc_source_subsistence_share",
    "bpl_inc_250plus"
  ),
  source_name = c(
    "pc01_state_id",
    "pc01_village_id",
    "bpl_landed_share",
    "bpl_inc_source_sub_share",
    "bpl_inc_250plus"
  ),
  transformation = c(
    "copied from shipped checkpoint",
    "copied from shipped checkpoint",
    "copied from shipped checkpoint",
    "renamed back to pre-prep Stata interface name expected by create_pmgsy_aer.do",
    "copied from shipped checkpoint"
  ),
  nonmissing = c(
    sum(!is.na(data$pc01_state_id)),
    sum(!is.na(data$pc01_village_id)),
    sum(!is.na(data$bpl_landed_share)),
    sum(!is.na(data$bpl_inc_source_subsistence_share)),
    sum(!is.na(data$bpl_inc_250plus))
  ),
  missing = c(
    sum(is.na(data$pc01_state_id)),
    sum(is.na(data$pc01_village_id)),
    sum(is.na(data$bpl_landed_share)),
    sum(is.na(data$bpl_inc_source_subsistence_share)),
    sum(is.na(data$bpl_inc_250plus))
  ),
  stringsAsFactors = FALSE
)
utils::write.csv(column_audit, proxy_audit, row.names = FALSE)

merge_flag_table <- sort(table(source_data[["_m_bpl_fam"]], useNA = "ifany"))
merge_flag_lines <- if (length(merge_flag_table)) {
  paste0("- ", names(merge_flag_table), ": ", as.integer(merge_flag_table))
} else {
  "- none"
}

output_hashes <- tools::md5sum(c(proxy_dta, proxy_csv, external_dta))
build_time <- format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")

write_text_report(
  proxy_report,
  c(
    "Synthetic BPL proxy: bpl_fam_village.dta",
    "",
    paste("Build timestamp:", build_time),
    paste("Builder:", file.path(upstream_dir, "bpl", "build_bpl_proxy_from_working.R")),
    "",
    "Original Stata references:",
    "- vendor/icpsr/109703-V2/code/settings.do:28 defines the original $bpl path under data/misc_data/bpl_2002.",
    "- vendor/icpsr/109703-V2/code/create_pmgsy_aer.do:175 merges $bpl/bpl_fam_village by pc01_state_id pc01_village_id and keeps bpl_landed_share, bpl_inc_source_subsistence_share, and bpl_inc_250plus.",
    "- vendor/icpsr/109703-V2/code/prep_pmgsy_aer.do:13 renames bpl_inc_source_subsistence_share to bpl_inc_source_sub_share after the merge.",
    "- vendor/icpsr/109703-V2/code/settings.do:122 includes the three BPL variables in the regression-control global.",
    "",
    paste("Source checkpoint:", main_path),
    paste("Source checkpoint md5:", unname(tools::md5sum(main_path))),
    paste("Proxy DTA:", proxy_dta),
    paste("Proxy DTA md5:", unname(output_hashes[[proxy_dta]])),
    paste("Proxy CSV:", proxy_csv),
    paste("Proxy CSV md5:", unname(output_hashes[[proxy_csv]])),
    paste("External compatibility copy:", external_dta),
    paste("External copy md5:", unname(output_hashes[[external_dta]])),
    paste("Column audit CSV:", proxy_audit),
    "",
    "Purpose:",
    "- Reconstruct the interface of the missing upstream BPL village-collapse file well enough to unblock the R raw-build branch.",
    "",
    "How it was built:",
    "- Read the shipped pmgsy_working_aer.dta checkpoint rather than any original BPL 2002 microdata.",
    "- Selected pc01_state_id and pc01_village_id plus the three BPL controls already embedded in the shipped checkpoint.",
    "- Renamed bpl_inc_source_sub_share back to bpl_inc_source_subsistence_share so the file matches the pre-prep interface expected by create_pmgsy_aer.do.",
    "",
    "Variables written:",
    "- pc01_state_id",
    "- pc01_village_id",
    "- bpl_landed_share",
    "- bpl_inc_source_subsistence_share",
    "- bpl_inc_250plus",
    "",
    "Column mapping and transformation rule:",
    "- pc01_state_id <= pc01_state_id",
    "- pc01_village_id <= pc01_village_id",
    "- bpl_landed_share <= bpl_landed_share",
    "- bpl_inc_source_subsistence_share <= bpl_inc_source_sub_share (renamed back to the pre-prep interface name)",
    "- bpl_inc_250plus <= bpl_inc_250plus",
    "",
    "Integrity checks:",
    paste("- Rows written:", nrow(data)),
    paste("- Unique pc01_state_id/pc01_village_id keys:", length(unique(paste(data$pc01_state_id, data$pc01_village_id, sep = '::')))),
    paste("- Duplicate keys detected:", any(duplicated(paste(data$pc01_state_id, data$pc01_village_id, sep = '::')))),
    paste("- Nonmissing bpl_landed_share:", sum(!is.na(data$bpl_landed_share))),
    paste("- Nonmissing bpl_inc_source_subsistence_share:", sum(!is.na(data$bpl_inc_source_subsistence_share))),
    paste("- Nonmissing bpl_inc_250plus:", sum(!is.na(data$bpl_inc_250plus))),
    "",
    "Source merge flag distribution copied from pmgsy_working_aer.dta:",
    merge_flag_lines,
    "",
    "Interpretation boundary:",
    "- The proxy preserves the interface expected by create_pmgsy_aer.do, not the original data-generating process behind the BPL village collapse.",
    "- Because it is extracted from the already-built working checkpoint, it cannot be used to claim an independent raw rebuild of the BPL branch.",
    "- It is acceptable for DAG traversal, interface testing, and continuing the create_pmgsy_aer R translation.",
    "- It is not acceptable as evidence that the original BPL 2002 microdata or village-collapse logic have been recovered.",
    "",
    "Critical caveat:",
    "- This is a checkpoint-derived stand-in, not an independent reconstruction of the original BPL 2002 village-collapse input.",
    "- It is valid for pipeline unblocking and interface compatibility only.",
    "- Any downstream result that depends on this file should be described as proxy-backed unless and until the original BPL source is obtained."
  )
)

write_text_report(
  external_readme,
  c(
    "# BPL Proxy",
    "",
    "This directory contains a synthetic compatibility file for the missing `bpl_fam_village.dta` input.",
    "",
    "It was built from the shipped `pmgsy_working_aer.dta` checkpoint, not from original BPL 2002 microdata.",
    "",
    "Files:",
    paste0("- `", basename(external_dta), "`: compatibility DTA used by the R raw-build branch"),
    "- `../../upstream/bpl/bpl_fam_village_proxy_report.txt`: provenance, transformation, and integrity report",
    "- `../../upstream/bpl/bpl_fam_village_proxy_column_audit.csv`: column-by-column mapping and missingness audit",
    "",
    "Rules for interpretation:",
    "- Treat this as a proxy for interface compatibility and DAG progression only.",
    "- Do not describe it as an independently reconstructed upstream BPL input.",
    "- Do not use its existence to claim that the raw-build branch is fully independent of the shipped checkpoint.",
    "- If a downstream output uses this file anywhere in its lineage, describe that node as proxy-backed until the original BPL source is recovered."
  )
)

message_line("Created BPL proxy: ", proxy_dta)
message_line("Copied BPL proxy to: ", external_dta)
message_line("Rows: ", nrow(data))
