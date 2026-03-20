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

run_cons_master_table <- function() {
  required_inputs <- c(
    cons_boot_in = file.path(pmgsy_config$pmgsy_data, "cons_boot_in.dta"),
    pmgsy_working_aer_mainsample = file.path(pmgsy_config$pmgsy_data, "pmgsy_working_aer_mainsample.dta")
  )

  stop_with_dependency_report(
    name = "cons_master_table",
    required_inputs = required_inputs,
    expected_outputs = c(
      file.path(pmgsy_config$out, "cons_master_boot.tex")
    ),
    notes = c(
      "Original Stata script combines proprietary bootstrapped consumption estimates with public-use asset and night-light regressions.",
      "The cons_boot helper from pmgsy_include.do has not yet been ported."
    ),
    incomplete_message = "The bootstrapped consumption-results table is not yet complete in R."
  )
}
