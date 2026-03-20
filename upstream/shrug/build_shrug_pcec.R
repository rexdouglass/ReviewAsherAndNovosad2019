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

pick_pc_file <- function(name_a, name_b = NULL) {
  first_existing(c(
    file.path(upstream_dir, "shrug", "pc", name_a),
    if (!is.null(name_b)) file.path(upstream_dir, "shrug", "pc", name_b)
  ))
}

pc01_path <- first_existing(c(
  file.path(upstream_dir, "shrug", "pc", "pc01_pca_shrid.dta"),
  file.path(upstream_dir, "shrug", "pc", "pc01_pca_r_shrid.dta"),
  file.path(upstream_dir, "shrug", "pc", "pc01_pca_clean_shrid.dta")
))
pc01_vd_path <- first_existing(c(
  file.path(upstream_dir, "shrug", "pc", "pc01_vd_clean_shrid.dta")
))
pc91_path <- first_existing(c(
  file.path(upstream_dir, "shrug", "pc", "pc91_pca_clean_shrid.dta"),
  file.path(upstream_dir, "shrug", "pc", "pc91_pca_shrid.dta")
))
pc11_path <- first_existing(c(
  file.path(upstream_dir, "shrug", "pc", "pc11_pca_shrid.dta"),
  file.path(upstream_dir, "shrug", "pc", "pc11_pca_r_shrid.dta"),
  file.path(upstream_dir, "shrug", "pc", "pc11_pca_clean_shrid.dta")
))
pc11_vd_path <- first_existing(c(
  file.path(upstream_dir, "shrug", "pc", "pc11_vd_clean_shrid.dta")
))
ec13_path <- first_existing(c(file.path(upstream_dir, "shrug", "ec", "ec13_shrid.dta")))

if (any(is.na(c(pc01_path, pc11_path, ec13_path)))) {
  warn_missing("SHRUG core PC and EC modules are not all present. Download Population Census and Economic Census modules first.")
  stopless(0L)
}

pc01 <- add_shrid_alias(haven::read_dta(pc01_path))
pc01_vd <- if (!is.na(pc01_vd_path)) add_shrid_alias(haven::read_dta(pc01_vd_path)) else NULL
pc91 <- if (!is.na(pc91_path)) add_shrid_alias(haven::read_dta(pc91_path)) else NULL
pc11 <- add_shrid_alias(haven::read_dta(pc11_path))
pc11_vd <- if (!is.na(pc11_vd_path)) add_shrid_alias(haven::read_dta(pc11_vd_path)) else NULL
ec13 <- add_shrid_alias(haven::read_dta(ec13_path))

merge_key <- "shrid"
pcec <- pc01
if (!is.null(pc01_vd)) {
  pcec <- merge(pcec, pc01_vd, by = merge_key, all = TRUE, suffixes = c("", "_vd01"))
}
if (!is.null(pc91)) {
  pcec <- merge(pcec, pc91, by = merge_key, all = TRUE, suffixes = c("", "_pc91"))
}
pcec <- merge(pcec, pc11, by = merge_key, all = TRUE, suffixes = c("", "_pc11"))
if (!is.null(pc11_vd)) {
  pcec <- merge(pcec, pc11_vd, by = merge_key, all = TRUE, suffixes = c("", "_vd11"))
}
pcec <- merge(pcec, ec13, by = merge_key, all = TRUE, suffixes = c("", "_ec13"))

if ("shrid2" %in% names(pcec) && !"shrid" %in% names(pcec)) {
  pcec$shrid <- pcec$shrid2
}
if ("shrid" %in% names(pcec) && !"shrid2" %in% names(pcec)) {
  pcec$shrid2 <- pcec$shrid
}
names(pcec) <- stata_safe_names(names(pcec))

output_path <- file.path(upstream_dir, "shrug", "shrug_pcec.dta")
haven::write_dta(pcec, output_path)

message_line("Created: ", output_path)
message_line("Rows: ", nrow(pcec), " Columns: ", ncol(pcec))
