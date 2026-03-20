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

ihds_dir <- file.path(upstream_dir, "ihds")
ihds_files <- list.files(ihds_dir, pattern = "\\.dta$", full.names = TRUE)
if (!length(ihds_files)) {
  warn_missing("No IHDS .dta files found in upstream/ihds. Download ICPSR Study 36151 first.")
  stopless(0L)
}

score_file <- function(path) {
  score <- 0L
  base <- basename(path)
  if (grepl("0001|individual", base, ignore.case = TRUE)) {
    score <- score + 5L
  }
  peek <- tryCatch(haven::read_dta(path, n_max = 20), error = function(...) NULL)
  if (is.null(peek)) {
    return(score)
  }
  vars <- names(peek)
  if (any(grepl("PERSON|PID|IDPERSON|RO3", vars, ignore.case = TRUE))) {
    score <- score + 10L
  }
  if (any(grepl("URBAN|RURAL|SECTOR", vars, ignore.case = TRUE))) {
    score <- score + 3L
  }
  score
}

scores <- vapply(ihds_files, score_file, integer(1))
individual_path <- ihds_files[[which.max(scores)]]
individual <- haven::read_dta(individual_path)
message_line("Using IHDS file: ", basename(individual_path))
message_line("Rows before rural filter: ", nrow(individual))

urban_candidates <- c("URBAN2011", "urban2011", "URBAN", "urban")
rural_candidates <- c("RURAL", "rural")
sector_candidates <- c("SECTOR", "sector")

rural <- individual
if (any(urban_candidates %in% names(individual))) {
  var_name <- urban_candidates[urban_candidates %in% names(individual)][[1]]
  rural <- individual[individual[[var_name]] == 0, , drop = FALSE]
  message_line("Filtered rural rows using ", var_name, " == 0")
} else if (any(rural_candidates %in% names(individual))) {
  var_name <- rural_candidates[rural_candidates %in% names(individual)][[1]]
  rural <- individual[individual[[var_name]] == 1, , drop = FALSE]
  message_line("Filtered rural rows using ", var_name, " == 1")
} else if (any(sector_candidates %in% names(individual))) {
  var_name <- sector_candidates[sector_candidates %in% names(individual)][[1]]
  rural <- individual[individual[[var_name]] == 1, , drop = FALSE]
  message_line("Filtered rural rows using ", var_name, " == 1")
} else {
  warn_missing("Could not identify an urban/rural indicator. Wrote the full file unchanged.")
}

output_path <- file.path(ihds_dir, "2011_household_member_rural.dta")
haven::write_dta(rural, output_path)
message_line("Created: ", output_path)
message_line("Rows after rural filter: ", nrow(rural))
