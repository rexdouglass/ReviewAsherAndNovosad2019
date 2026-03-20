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

run_cons_ed_occ_table <- function() {
  required_inputs <- c(
    cons_boot_in = file.path(pmgsy_config$pmgsy_data, "cons_boot_in.dta")
  )

  stop_with_dependency_report(
    name = "cons_ed_occ_table",
    required_inputs = required_inputs,
    expected_outputs = c(
      file.path(pmgsy_config$out, "cons_by_ed_occ_boot.tex")
    ),
    notes = c(
      "Original Stata script uses the proprietary cons_boot_in file and the cons_boot helper to build subgroup consumption results by education and occupation.",
      "The bootstrap helper translation has not yet been completed in R."
    ),
    incomplete_message = "The education/occupation consumption table is not yet complete in R."
  )
}
