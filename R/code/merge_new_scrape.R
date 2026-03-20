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

run_merge_new_scrape <- function() {
  required_inputs <- c(
    sanctioned_projects2 = file.path(pmgsy_config$pmgsy_raw, "sanctioned_projects2.dta"),
    habitation_list2 = file.path(pmgsy_config$pmgsy_raw, "habitation_list2.dta"),
    physical_progress2 = file.path(pmgsy_config$pmgsy_raw, "physical_progress2.dta"),
    progress_roadwise2 = file.path(pmgsy_config$pmgsy_raw, "progress_roadwise2.dta"),
    comp_roads_DVW2 = file.path(pmgsy_config$pmgsy_raw, "comp_roads_DVW2.dta")
  )

  stop_with_dependency_report(
    name = "merge_new_scrape",
    required_inputs = required_inputs,
    expected_outputs = c(
      file.path(pmgsy_config$pmgsytmp, "pmgsy2_master.dta"),
      file.path(pmgsy_config$pmgsytmp, "road2_merge.dta"),
      file.path(pmgsy_config$pmgsytmp, "hab2_merge.dta"),
      file.path(pmgsy_config$pmgsytmp, "pmgsy_2015.dta")
    ),
    notes = c(
      "Original Stata script relies on the custom merge_cycle helper from pmgsy_include.do.",
      "This mirror records the intermediate merge products and raw-file dependencies."
    ),
    incomplete_message = "The PMGSY scrape merge translation is not yet complete in R."
  )
}
