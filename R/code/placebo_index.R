bootstrap_pmgsy_config <- function() {
  if (exists("pmgsy_config", inherits = FALSE)) return(invisible())
  current <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  repeat {
    candidate <- file.path(current, "R", "code", "config.R")
    if (file.exists(candidate)) {
      source(candidate, chdir = FALSE, local = FALSE)
      return(invisible())
    }
    parent <- dirname(current)
    if (identical(parent, current)) stop("Could not locate R/code/config.R from the current working directory.", call. = FALSE)
    current <- parent
  }
}
bootstrap_pmgsy_config()
if (!exists("get_pmgsy_context", mode = "function")) source(file.path(pmgsy_config$r_code, "settings.R"), chdir = FALSE)

run_placebo_index <- function(ctx = get_pmgsy_context()) {
  data <- read_pmgsy_working_aer()
  results_path <- file.path(ctx$config$pmgsytmp, "placebo_index_data.csv")
  summary_path <- file.path(ctx$config$pmgsytmp, "placebo_index_r.csv")
  table_path <- file.path(ctx$config$out, "placebo_index.tex")
  if (file.exists(results_path)) unlink(results_path)

  rhs_terms <- c("t", "left", "right", ctx$controls, "factor(vhg_dist_id)")
  placebo_states <- c("AP", "AS", "BR", "GJ", "KN", "JH", "UP", "UK", "MH", "OR", "RJ")

  run_ols_store <- function(sample, outcome, name) {
    weight_var <- "kernel_tri_ik"
    model <- fit_weighted_lm(sample, outcome, rhs_terms, weight_var)
    stats <- extract_model_term(model, "t")
    mf <- stats::model.frame(model)
    store_est_tpl(
      using = results_path,
      name = name,
      estimate = stats$estimate,
      std_error = stats$std_error,
      p_value = stats$p_value,
      n = stats$n,
      r2 = stats$r2,
      all = TRUE
    )
    store_val_tpl(
      using = results_path,
      name = paste0(name, "_mean"),
      value = mean(mf[[outcome]][mf$t == 0], na.rm = TRUE),
      format = "%5.2f"
    )
    data.frame(
      outcome = outcome,
      name = name,
      estimate = stats$estimate,
      std_error = stats$std_error,
      p_value = stats$p_value,
      control_mean = mean(mf[[outcome]][mf$t == 0], na.rm = TRUE),
      n = stats$n,
      r2 = stats$r2,
      stringsAsFactors = FALSE
    )
  }

  main_sample <- data[mainsample_mask(data), , drop = FALSE]
  placebo_sample <- data[
    !state_sample_mask(data, ctx) &
      rd_band_mask(data, "ik") &
      no_road_mask(data) &
      nobad_mask(data) &
      data$pmgsy_state_id %in% placebo_states,
    ,
    drop = FALSE
  ]

  summary_rows <- list()
  summary_rows[[length(summary_rows) + 1L]] <- run_ols_store(main_sample, "r2012", "mainr2012")
  summary_rows[[length(summary_rows) + 1L]] <- run_ols_store(placebo_sample, "r2012", "placebor2012")

  for (family in c("transport", "occupation", "firms", "agriculture", "consumption")) {
    summary_rows[[length(summary_rows) + 1L]] <- run_ols_store(main_sample, paste0(family, "_index_andrsn"), paste0("main", family))
    summary_rows[[length(summary_rows) + 1L]] <- run_ols_store(placebo_sample, paste0(family, "_index_andrsn"), paste0("placebo", family))
  }

  summary_data <- do.call(rbind, summary_rows)
  utils::write.csv(summary_data, summary_path, row.names = FALSE)
  table_from_tpl(file.path(ctx$config$table_templates, "placebo_index_tpl.tex"), results_path, table_path, drop_stars = TRUE)
  invisible(list(summary = summary_data, table_path = table_path))
}
