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

main_path <- find_main_analysis_path()
if (is.na(main_path)) {
  warn_missing("Could not locate pmgsy_working_aer.dta in the current replication tree.")
  stopless(0L)
}

main <- haven::read_dta(main_path, n_max = 0)
bpl_vars <- grep("bpl|below_poverty|poverty_line", names(main), value = TRUE, ignore.case = TRUE)
message_line("Main analysis file: ", main_path)
if (!length(bpl_vars)) {
  message_line("No BPL-like variables found in the main analysis file.")
  stopless(0L)
}

message_line("BPL-related variables already present in the main analysis file:")
for (var in bpl_vars) {
  message_line("  ", var)
}
