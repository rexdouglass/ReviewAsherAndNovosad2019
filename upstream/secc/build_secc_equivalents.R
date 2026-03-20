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

merge_with_key <- function(data_path, output_name) {
  if (!file.exists(data_path)) {
    warn_missing(sprintf("Missing source file: %s", data_path))
    return(invisible(FALSE))
  }

  data <- add_shrid_alias(haven::read_dta(data_path))
  key_path <- first_existing(c(
    file.path(upstream_dir, "shrug", "shrug_pc01r_key.dta"),
    file.path(upstream_dir, "shrug", "keys", "pc01r_shrid_key.dta")
  ))

  output_path <- file.path(upstream_dir, "secc", output_name)
  if (is.na(key_path)) {
    haven::write_dta(data, output_path)
    warn_missing(sprintf("No PC01 key found. Wrote SHRID-level output only: %s", output_path))
    return(invisible(TRUE))
  }

  key <- add_shrid_alias(haven::read_dta(key_path))
  merged <- merge(key, data, by = "shrid", all.x = TRUE)
  names(merged) <- stata_safe_names(names(merged))
  haven::write_dta(merged, output_path)
  message_line("Created: ", output_path)
  invisible(TRUE)
}

merge_with_key(
  file.path(upstream_dir, "shrug", "secc_cons", "secc_rural_shrid.dta"),
  "village_collapsed_master_dupsdrop.dta"
)
merge_with_key(
  file.path(upstream_dir, "shrug", "secc_cons", "secc_cons_rural_shrid.dta"),
  "village_consumption_imputed_pc01.dta"
)
