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

run_family_index <- function(ctx = get_pmgsy_context()) {
  data <- read_pmgsy_working_aer_mainsample()
  results_path <- file.path(ctx$config$pmgsytmp, "family_index_data.csv")
  summary_path <- file.path(ctx$config$pmgsytmp, "family_index_r.csv")
  main_table_path <- file.path(ctx$config$out, "family_index.tex")
  spillover_table_path <- file.path(ctx$config$out, "spillovers_index.tex")
  weight_var <- paste0("kernel_", ctx$kernel, "_", ctx$mainband)
  rhs_terms <- c("left", "right", ctx$controls, "factor(vhg_dist_id)")

  if (file.exists(results_path)) {
    unlink(results_path)
  }

  summary_rows <- list()

  for (family in c("transport", "occupation", "firms", "agriculture", "consumption")) {
    prepared_main <- prepare_fast_iv(
      data = data,
      outcome = paste0(family, "_index_andrsn"),
      endogenous = "r2012",
      instrument = "t",
      rhs_terms = rhs_terms,
      weight_var = weight_var
    )
    fit_main <- fit_fast_iv(prepared_main)
    stats_main <- extract_fast_iv_term(fit_main, "r2012")
    store_est_tpl(
      using = results_path,
      name = family,
      estimate = stats_main$estimate,
      std_error = stats_main$std_error,
      p_value = stats_main$p_value,
      n = stats_main$n,
      r2 = stats_main$r2,
      all = TRUE
    )

    prepared_spill <- prepare_fast_iv(
      data = data,
      outcome = paste0(family, "_index_andrsn_5k"),
      endogenous = "r2012",
      instrument = "t",
      rhs_terms = rhs_terms,
      weight_var = weight_var
    )
    fit_spill <- fit_fast_iv(prepared_spill)
    stats_spill <- extract_fast_iv_term(fit_spill, "r2012")
    store_est_tpl(
      using = results_path,
      name = paste0(family, "_5k"),
      estimate = stats_spill$estimate,
      std_error = stats_spill$std_error,
      p_value = stats_spill$p_value,
      n = stats_spill$n,
      r2 = stats_spill$r2,
      all = TRUE
    )

    summary_rows[[length(summary_rows) + 1L]] <- data.frame(
      outcome = paste0(family, "_index_andrsn"),
      estimate = stats_main$estimate,
      std_error = stats_main$std_error,
      p_value = stats_main$p_value,
      n = stats_main$n,
      r2 = stats_main$r2,
      stringsAsFactors = FALSE
    )
    summary_rows[[length(summary_rows) + 1L]] <- data.frame(
      outcome = paste0(family, "_index_andrsn_5k"),
      estimate = stats_spill$estimate,
      std_error = stats_spill$std_error,
      p_value = stats_spill$p_value,
      n = stats_spill$n,
      r2 = stats_spill$r2,
      stringsAsFactors = FALSE
    )
  }

  prepared_unemp <- prepare_fast_iv(
    data = data,
    outcome = "unemp_5k",
    endogenous = "r2012",
    instrument = "t",
    rhs_terms = rhs_terms,
    weight_var = weight_var
  )
  fit_unemp <- fit_fast_iv(prepared_unemp)
  stats_unemp <- extract_fast_iv_term(fit_unemp, "r2012")
  store_est_tpl(
    using = results_path,
    name = "unemp_5k",
    estimate = stats_unemp$estimate,
    std_error = stats_unemp$std_error,
    p_value = stats_unemp$p_value,
    n = stats_unemp$n,
    r2 = stats_unemp$r2,
    all = TRUE
  )

  summary_rows[[length(summary_rows) + 1L]] <- data.frame(
    outcome = "unemp_5k",
    estimate = stats_unemp$estimate,
    std_error = stats_unemp$std_error,
    p_value = stats_unemp$p_value,
    n = stats_unemp$n,
    r2 = stats_unemp$r2,
    stringsAsFactors = FALSE
  )

  summary_data <- do.call(rbind, summary_rows)
  utils::write.csv(summary_data, summary_path, row.names = FALSE)

  table_from_tpl(
    template = file.path(ctx$config$table_templates, "family_index_tpl.tex"),
    replacement = results_path,
    output = main_table_path,
    drop_stars = TRUE
  )
  table_from_tpl(
    template = file.path(ctx$config$table_templates, "family_index_spillovers_tpl.tex"),
    replacement = results_path,
    output = spillover_table_path,
    drop_stars = TRUE
  )

  invisible(
    list(
      summary = summary_data,
      main_table_path = main_table_path,
      spillover_table_path = spillover_table_path
    )
  )
}
