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

extract_process_pmgsy_csvs <- function() {
  lines <- readLines(file.path(pmgsy_config$vendor_code, "process_pmgsy_data.do"), warn = FALSE)
  matches <- regmatches(
    lines,
    gregexpr("[A-Za-z0-9_]+\\.csv", lines, perl = TRUE)
  )
  unique(unlist(matches))
}

run_process_pmgsy_data <- function() {
  raw_dir <- Sys.getenv(
    "PMGSY_RAW_DIR",
    unset = file.path(pmgsy_config$root, "external", "pmgsy", "new_scrape")
  )
  csvs <- extract_process_pmgsy_csvs()
  required_inputs <- stats::setNames(file.path(raw_dir, csvs), tools::file_path_sans_ext(csvs))

  stop_with_dependency_report(
    name = "process_pmgsy_data",
    required_inputs = required_inputs,
    expected_outputs = c(
      file.path(pmgsy_config$pmgsy_raw, "sanctioned_projects2.dta"),
      file.path(pmgsy_config$pmgsy_raw, "habitation_list2.dta"),
      file.path(pmgsy_config$pmgsy_raw, "progress_roadwise2.dta"),
      file.path(pmgsy_config$pmgsy_raw, "comp_roads_DVW2.dta"),
      file.path(pmgsy_config$pmgsy_raw, "physical_progress2.dta"),
      file.path(pmgsy_config$pmgsy_raw, "districtkey.dta"),
      file.path(pmgsy_config$pmgsy_raw, "statekey.dta")
    ),
    notes = c(
      "Original Stata script ingests the raw PMGSY scrape CSVs and emits cleaned .dta files into the PMGSY raw-data area.",
      "The full row-by-row CSV cleaning translation is not yet complete in R."
    ),
    incomplete_message = "The PMGSY raw-scrape cleaning translation is not yet complete in R."
  )
}
