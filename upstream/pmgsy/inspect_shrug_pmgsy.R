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

pmgsy_path <- first_existing(c(
  file.path(upstream_dir, "shrug", "pmgsy_module", "pmgsy_shrid.dta"),
  file.path(upstream_dir, "shrug", "pmgsy_module", "pmgsy_2015_shrid.dta")
))
if (is.na(pmgsy_path)) {
  warn_missing("No SHRUG PMGSY module found yet.")
  stopless(0L)
}

pmgsy <- haven::read_dta(pmgsy_path)
message_line("Loaded: ", pmgsy_path)
message_line("Rows: ", nrow(pmgsy), " Columns: ", ncol(pmgsy))
message_line("")
message_line("Variables:")
for (name in names(pmgsy)) {
  label <- attr(pmgsy[[name]], "label", exact = TRUE)
  if (is.null(label) || is.na(label)) {
    label <- ""
  }
  message_line("  ", sprintf("%-35s %s", name, label))
}
