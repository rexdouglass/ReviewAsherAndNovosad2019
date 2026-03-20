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
key_path <- first_existing(c(
  file.path(upstream_dir, "shrug", "shrug_pc01r_key.dta"),
  file.path(upstream_dir, "shrug", "keys", "pc01r_shrid_key.dta")
))

if (is.na(pmgsy_path) || is.na(key_path)) {
  warn_missing("Need both a SHRUG PMGSY module and a PC01 rural key to build the village-match proxy.")
  stopless(0L)
}

pmgsy <- add_shrid_alias(haven::read_dta(pmgsy_path))
key <- add_shrid_alias(haven::read_dta(key_path))
match_proxy <- merge(pmgsy, key, by = "shrid")
names(match_proxy) <- stata_safe_names(names(match_proxy))

output_path <- file.path(upstream_dir, "census_match", "pc01_hl_village_match.dta")
haven::write_dta(match_proxy, output_path)
message_line("Created proxy habitation-to-village match: ", output_path)
message_line("NOTE: This is a SHRID-level proxy, not the original habitation-level author match.")
