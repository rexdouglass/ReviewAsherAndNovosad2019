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

run_install_external_programs <- function() {
  stata_packages <- c("tabout", "estout", "binscatter", "coefplot", "reclink", "reghdfe", "semean")
  r_packages <- c("AER", "ggplot2", "haven", "lmtest", "sandwich", "writexl")
  missing_r <- r_packages[
    !vapply(r_packages, requireNamespace, logical(1), quietly = TRUE)
  ]
  report_path <- file.path(pmgsy_config$out, "build_reports", "install_external_programs_report.txt")

  write_text_report(
    report_path,
    c(
      "Original Stata package installs:",
      paste0("- ", stata_packages),
      "",
      "Current R-side package expectations:",
      paste0("- ", r_packages),
      "",
      "Missing R packages on this machine:",
      if (length(missing_r)) paste0("- ", missing_r) else "- none"
    )
  )

  invisible(
    list(
      stata_packages = stata_packages,
      r_packages = r_packages,
      missing_r = missing_r,
      report_path = report_path
    )
  )
}
