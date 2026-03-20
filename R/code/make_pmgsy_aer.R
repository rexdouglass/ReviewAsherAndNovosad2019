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
for (script in c(
  "gen_night_lights_wide.R",
  "gen_pc11_crops.R",
  "process_pmgsy_data.R",
  "pc01_hab_match_aer.R",
  "merge_new_scrape.R",
  "create_pmgsy_aer.R",
  "paper_results_aer_final.R"
)) {
  source(file.path(pmgsy_config$r_code, script), chdir = FALSE)
}

run_make_pmgsy_aer <- function(
  steps = c(
    "gen_night_lights_wide",
    "gen_pc11_crops",
    "process_pmgsy_data",
    "pc01_hab_match_aer",
    "merge_new_scrape",
    "create_pmgsy_aer",
    "paper_results_aer_final"
  )
) {
  runners <- list(
    gen_night_lights_wide = run_gen_night_lights_wide,
    gen_pc11_crops = run_gen_pc11_crops,
    process_pmgsy_data = run_process_pmgsy_data,
    pc01_hab_match_aer = run_pc01_hab_match_aer,
    merge_new_scrape = run_merge_new_scrape,
    create_pmgsy_aer = run_create_pmgsy_aer,
    paper_results_aer_final = run_paper_results_aer_final
  )

  unknown_steps <- setdiff(steps, names(runners))
  if (length(unknown_steps)) {
    stop("Unknown make_pmgsy_aer step(s): ", paste(unknown_steps, collapse = ", "), call. = FALSE)
  }

  results <- list()
  for (step in steps) {
    results[[step]] <- runners[[step]]()
  }

  invisible(results)
}
