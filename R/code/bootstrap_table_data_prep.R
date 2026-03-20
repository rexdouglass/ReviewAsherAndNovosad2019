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

run_bootstrap_table_data_prep <- function() {
  required_inputs <- c(
    pmgsy_working_aer_tmp = file.path(pmgsy_config$pmgsytmp, "pmgsy_working_aer_tmp.dta"),
    ihds_dir = file.path(pmgsy_config$root, "external", "ihds"),
    secc_dir = file.path(pmgsy_config$root, "external", "secc")
  )

  stop_with_dependency_report(
    name = "bootstrap_table_data_prep",
    required_inputs = required_inputs,
    expected_outputs = c(
      file.path(pmgsy_config$pmgsy_data, "cons_boot_in.dta"),
      file.path(pmgsy_config$pmgsy_data, "cons_bootstrap_in_cats.dta"),
      file.path(pmgsy_config$pmgsy_data, "percentiles")
    ),
    notes = c(
      "Original Stata script bootstraps the proprietary consumption branch and creates cons_boot_in plus percentile files.",
      "This branch depends on proprietary IHDS and SECC microdata."
    ),
    incomplete_message = "The proprietary consumption-bootstrap pipeline is not yet complete in R."
  )
}
