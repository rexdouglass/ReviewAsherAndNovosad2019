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

copy_key <- function(year) {
  source_candidates <- c(
    file.path(upstream_dir, "shrug", "keys", sprintf("pc%sr_shrid_key.dta", year)),
    file.path(upstream_dir, "shrug", "keys", sprintf("shrug_pc%s_village_key.dta", year))
  )
  src <- first_existing(source_candidates)
  if (is.na(src)) {
    warn_missing(sprintf("No source key found for pc%sr. Expected one of: %s", year, paste(basename(source_candidates), collapse = ", ")))
    return(invisible(FALSE))
  }

  data <- add_shrid_alias(haven::read_dta(src))
  dst <- file.path(upstream_dir, "shrug", sprintf("shrug_pc%sr_key.dta", year))
  haven::write_dta(data, dst)
  message_line("Created: ", dst)
  invisible(TRUE)
}

copy_key("01")
copy_key("11")
