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
if (!exists("get_pmgsy_context", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "settings.R"), chdir = FALSE)
}
if (!exists("run_balance", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "balance.R"), chdir = FALSE)
}
if (!exists("run_first_stage", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "first_stage.R"), chdir = FALSE)
}
if (!exists("run_running_var", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "running_var.R"), chdir = FALSE)
}
if (!exists("run_family_index", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "family_index.R"), chdir = FALSE)
}
if (!exists("run_transportation", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "transportation.R"), chdir = FALSE)
}
if (!exists("run_labor", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "labor.R"), chdir = FALSE)
}
if (!exists("run_firms", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "firms.R"), chdir = FALSE)
}
if (!exists("run_agriculture", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "agriculture.R"), chdir = FALSE)
}
if (!exists("run_balance_fig", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "balance_fig.R"), chdir = FALSE)
}
if (!exists("run_family_binscatter", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "family_binscatter.R"), chdir = FALSE)
}
if (!exists("run_placebo_index", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "placebo_index.R"), chdir = FALSE)
}
if (!exists("run_family_index_altspecs", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "family_index_altspecs.R"), chdir = FALSE)
}
if (!exists("run_pop_age_gender", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "pop_age_gender.R"), chdir = FALSE)
}
if (!exists("run_unemp", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "unemp.R"), chdir = FALSE)
}
if (!exists("run_tsc", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "tsc.R"), chdir = FALSE)
}
if (!exists("run_acre_share", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "acre_share.R"), chdir = FALSE)
}
if (!exists("run_ag_land_gender", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "ag_land_gender.R"), chdir = FALSE)
}
if (!exists("run_hl_pop_hist", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "hl_pop_hist.R"), chdir = FALSE)
}
if (!exists("run_roads_by_year", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "roads_by_year.R"), chdir = FALSE)
}
if (!exists("run_cons_disaggregated", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "cons_disaggregated.R"), chdir = FALSE)
}
if (!exists("run_ndvi_validation_table", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "ndvi_validation_table.R"), chdir = FALSE)
}
if (!exists("run_table_pc01_sumstats", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "table_pc01_sumstats.R"), chdir = FALSE)
}

run_paper_results_aer_final <- function(
  ctx = get_pmgsy_context(),
  steps = c(
    "balance",
    "first_stage",
    "family_index",
    "transportation",
    "labor",
    "firms",
    "agriculture",
    "roads_by_year",
    "balance_fig",
    "running_var",
    "family_binscatter"
  )
) {
  all_steps <- c(
    "balance",
    "first_stage",
    "family_index",
    "transportation",
    "labor",
    "firms",
    "agriculture",
    "roads_by_year",
    "balance_fig",
    "running_var",
    "family_binscatter",
    "ndvi_validation_table",
    "table_pc01_sumstats",
    "acre_share",
    "ag_land_gender",
    "cons_disaggregated",
    "placebo_index",
    "family_index_altspecs",
    "pop_age_gender",
    "unemp",
    "tsc",
    "hl_pop_hist"
  )
  blocked_steps <- c("ndvi_validation_table", "table_pc01_sumstats")
  runners <- list(
    balance = run_balance,
    first_stage = run_first_stage,
    family_index = run_family_index,
    transportation = run_transportation,
    labor = run_labor,
    firms = run_firms,
    agriculture = run_agriculture,
    balance_fig = run_balance_fig,
    placebo_index = run_placebo_index,
    family_index_altspecs = run_family_index_altspecs,
    pop_age_gender = run_pop_age_gender,
    unemp = run_unemp,
    tsc = run_tsc,
    acre_share = run_acre_share,
    ag_land_gender = run_ag_land_gender,
    hl_pop_hist = run_hl_pop_hist,
    roads_by_year = run_roads_by_year,
    cons_disaggregated = run_cons_disaggregated,
    family_binscatter = run_family_binscatter,
    ndvi_validation_table = run_ndvi_validation_table,
    table_pc01_sumstats = run_table_pc01_sumstats,
    running_var = run_running_var
  )
  unknown_steps <- setdiff(steps, names(runners))
  if (length(unknown_steps)) {
    stop("Unknown driver step(s): ", paste(unknown_steps, collapse = ", "), call. = FALSE)
  }

  results <- list()
  for (step in steps) {
    results[[step]] <- runners[[step]](ctx)
  }

  mirrored_not_run <- setdiff(all_steps, c(steps, blocked_steps))

  writeLines(
    c(
      "Executed in R:",
      paste0("- ", steps, ".R"),
      "",
      "Mirrored but not executed in this run:",
      if (length(mirrored_not_run)) paste0("- ", mirrored_not_run, ".R") else "- none",
      "",
      "Mirrored but currently blocked on missing external SHRUG inputs:",
      paste0("- ", blocked_steps, ".R")
    ),
    con = file.path(ctx$config$out, "run_manifest.txt")
  )

  invisible(results)
}
