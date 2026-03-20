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

run_firms <- function(ctx = get_pmgsy_context()) {
  data <- read_pmgsy_working_aer_mainsample()
  data <- data[in_range(data$ec13_emp_share, 0, 1), , drop = FALSE]
  results_path <- file.path(ctx$config$pmgsytmp, "firms_data.csv")
  summary_path <- file.path(ctx$config$pmgsytmp, "firms_r.csv")
  table_path <- file.path(ctx$config$out, "firms.tex")
  weight_var <- paste0("kernel_", ctx$kernel, "_", ctx$mainband)
  rhs_terms <- c("left", "right", ctx$controls, "factor(vhg_dist_id)")
  outcomes <- c("all", "ag", "t_noag", "nt", "act2", "act3", "act6", "act12", "act20")

  if (file.exists(results_path)) {
    unlink(results_path)
  }

  summary_rows <- list()

  for (outcome in outcomes) {
    prepared_log <- prepare_fast_iv(
      data = data,
      outcome = paste0("ec13_emp_", outcome, "_ln"),
      endogenous = "r2012",
      instrument = "t",
      rhs_terms = rhs_terms,
      weight_var = weight_var
    )
    fit_log <- fit_fast_iv(prepared_log)
    stats_log <- extract_fast_iv_term(fit_log, "r2012")
    store_est_tpl(
      using = results_path,
      name = outcome,
      estimate = stats_log$estimate,
      std_error = stats_log$std_error,
      p_value = stats_log$p_value,
      n = stats_log$n,
      r2 = stats_log$r2,
      all = TRUE
    )

    prepared_level <- prepare_fast_iv(
      data = data,
      outcome = paste0("ec13_emp_", outcome),
      endogenous = "r2012",
      instrument = "t",
      rhs_terms = rhs_terms,
      weight_var = weight_var
    )
    fit_level <- fit_fast_iv(prepared_level)
    stats_level <- extract_fast_iv_term(fit_level, "r2012")
    store_est_tpl(
      using = results_path,
      name = paste0(outcome, "_lev"),
      estimate = stats_level$estimate,
      std_error = stats_level$std_error,
      p_value = stats_level$p_value,
      n = stats_level$n,
      r2 = stats_level$r2,
      all = TRUE
    )
    store_val_tpl(
      using = results_path,
      name = paste0(outcome, "_lev_mean"),
      value = mean(fit_level$model_data[fit_level$model_data$t == 0, paste0("ec13_emp_", outcome)], na.rm = TRUE),
      format = "%5.1f"
    )

    summary_rows[[length(summary_rows) + 1L]] <- data.frame(
      outcome = paste0("ec13_emp_", outcome, "_ln"),
      estimate = stats_log$estimate,
      std_error = stats_log$std_error,
      p_value = stats_log$p_value,
      control_mean = NA_real_,
      n = stats_log$n,
      r2 = stats_log$r2,
      stringsAsFactors = FALSE
    )
    summary_rows[[length(summary_rows) + 1L]] <- data.frame(
      outcome = paste0("ec13_emp_", outcome),
      estimate = stats_level$estimate,
      std_error = stats_level$std_error,
      p_value = stats_level$p_value,
      control_mean = mean(fit_level$model_data[fit_level$model_data$t == 0, paste0("ec13_emp_", outcome)], na.rm = TRUE),
      n = stats_level$n,
      r2 = stats_level$r2,
      stringsAsFactors = FALSE
    )
  }

  summary_data <- do.call(rbind, summary_rows)
  utils::write.csv(summary_data, summary_path, row.names = FALSE)

  table_from_tpl(
    template = file.path(ctx$config$table_templates, "firms_tpl.tex"),
    replacement = results_path,
    output = table_path,
    drop_stars = TRUE
  )

  invisible(
    list(
      summary = summary_data,
      table_path = table_path
    )
  )
}
