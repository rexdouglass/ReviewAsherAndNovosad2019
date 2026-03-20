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

run_percentile_plot <- function() {
  percentile_files <- paste0("secc_cons_imputed_p", seq(5, 95, by = 5), ".dta")
  percentile_dir <- file.path(pmgsy_config$pmgsy_data, "percentiles")
  required_inputs <- c(
    cons_boot_in = file.path(pmgsy_config$pmgsy_data, "cons_boot_in.dta"),
    stats::setNames(file.path(percentile_dir, percentile_files), paste0("p", seq(5, 95, by = 5)))
  )

  stop_with_dependency_report(
    name = "percentile_plot",
    required_inputs = required_inputs,
    expected_outputs = c(
      file.path(pmgsy_config$out, "pmgsy_cons_pctiles.pdf")
    ),
    notes = c(
      "Original Stata script loops over percentile-specific proprietary consumption files and calls cons_boot for each percentile.",
      "This is part of the proprietary consumption branch."
    ),
    incomplete_message = "The distributional consumption plot is not yet complete in R."
  )
}
