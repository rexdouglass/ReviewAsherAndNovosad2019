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

run_impute_consumption_expenditure_secc_rural <- function() {
  required_inputs <- c(
    ihds_dir = file.path(pmgsy_config$root, "external", "ihds"),
    secc_dir = file.path(pmgsy_config$root, "external", "secc")
  )

  stop_with_dependency_report(
    name = "impute_consumption_expenditure_secc_rural",
    required_inputs = required_inputs,
    expected_outputs = c(
      file.path(pmgsy_config$tmp, "ihds", "2011_household_member_rural.dta")
    ),
    notes = c(
      "Original Stata script maps IHDS consumption information into the SECC rural household data.",
      "This is a proprietary-data branch and cannot run from the public archive alone."
    ),
    incomplete_message = "The proprietary IHDS-to-SECC imputation pipeline is not yet complete in R."
  )
}
