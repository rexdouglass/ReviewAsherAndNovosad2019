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

run_agriculture <- function(ctx = get_pmgsy_context()) {
  data <- read_pmgsy_working_aer_mainsample()
  results_path <- file.path(ctx$config$pmgsytmp, "ag_master_data.csv")
  summary_path <- file.path(ctx$config$pmgsytmp, "agriculture_r.csv")
  table_path <- file.path(ctx$config$out, "ag_master.tex")
  weight_var <- paste0("kernel_", ctx$kernel, "_", ctx$mainband)

  if (file.exists(results_path)) {
    unlink(results_path)
  }

  summary_rows <- list()

  for (suffix in c("delta", "cumul", "max")) {
    for (prefix in c("ndvi", "evi")) {
      outcome <- paste0(prefix, "_", suffix, "_2011_2013_ln")
      lag_control <- paste0(prefix, "_", suffix, "_2000_2002_ln")
      prepared <- prepare_fast_iv(
        data = data,
        outcome = outcome,
        endogenous = "r2012",
        instrument = "t",
        rhs_terms = c(lag_control, "left", "right", ctx$controls, "factor(vhg_dist_id)"),
        weight_var = weight_var
      )
      fit <- fit_fast_iv(prepared)
      stats <- extract_fast_iv_term(fit, "r2012")
      key <- paste0(prefix, "_", suffix)

      store_est_tpl(
        using = results_path,
        name = key,
        estimate = stats$estimate,
        std_error = stats$std_error,
        p_value = stats$p_value,
        n = stats$n,
        r2 = stats$r2,
        all = TRUE
      )
      store_val_tpl(
        using = results_path,
        name = paste0(key, "_mean"),
        value = mean(fit$model_data[fit$model_data$t == 0, outcome], na.rm = TRUE),
        format = "%7.3f"
      )
      store_val_tpl(
        using = results_path,
        name = paste0(key, "_sd"),
        value = stats::sd(fit$model_data[fit$model_data$t == 0, outcome], na.rm = TRUE),
        format = "%5.3f"
      )

      summary_rows[[length(summary_rows) + 1L]] <- data.frame(
        outcome = outcome,
        estimate = stats$estimate,
        std_error = stats$std_error,
        p_value = stats$p_value,
        control_mean = mean(fit$model_data[fit$model_data$t == 0, outcome], na.rm = TRUE),
        control_sd = stats::sd(fit$model_data[fit$model_data$t == 0, outcome], na.rm = TRUE),
        n = stats$n,
        r2 = stats$r2,
        stringsAsFactors = FALSE
      )
    }
  }

  for (suffix in c("mech_farm", "irr_equip", "land_own")) {
    outcome <- paste0("secc_", suffix, "_share")
    prepared <- prepare_fast_iv(
      data = data,
      outcome = outcome,
      endogenous = "r2012",
      instrument = "t",
      rhs_terms = c("left", "right", ctx$controls, "factor(vhg_dist_id)"),
      weight_var = weight_var
    )
    fit <- fit_fast_iv(prepared)
    stats <- extract_fast_iv_term(fit, "r2012")

    store_est_tpl(
      using = results_path,
      name = suffix,
      estimate = stats$estimate,
      std_error = stats$std_error,
      p_value = stats$p_value,
      n = stats$n,
      r2 = stats$r2,
      all = TRUE
    )
    store_val_tpl(
      using = results_path,
      name = paste0(suffix, "_mean"),
      value = mean(fit$model_data[fit$model_data$t == 0, outcome], na.rm = TRUE),
      format = "%5.3f"
    )

    summary_rows[[length(summary_rows) + 1L]] <- data.frame(
      outcome = outcome,
      estimate = stats$estimate,
      std_error = stats$std_error,
      p_value = stats$p_value,
      control_mean = mean(fit$model_data[fit$model_data$t == 0, outcome], na.rm = TRUE),
      control_sd = NA_real_,
      n = stats$n,
      r2 = stats$r2,
      stringsAsFactors = FALSE
    )
  }

  prepared_acre <- prepare_fast_iv(
    data = data[data$pc11_ag_acre_ln > 0, , drop = FALSE],
    outcome = "pc11_ag_acre_ln",
    endogenous = "r2012",
    instrument = "t",
    rhs_terms = c("left", "right", ctx$controls, "factor(vhg_dist_id)"),
    weight_var = weight_var
  )
  fit_acre <- fit_fast_iv(prepared_acre)
  stats_acre <- extract_fast_iv_term(fit_acre, "r2012")
  store_est_tpl(
    using = results_path,
    name = "ag_acre",
    estimate = stats_acre$estimate,
    std_error = stats_acre$std_error,
    p_value = stats_acre$p_value,
    n = stats_acre$n,
    r2 = stats_acre$r2,
    all = TRUE
  )
  store_val_tpl(
    using = results_path,
    name = "ag_acre_mean",
    value = mean(fit_acre$model_data[fit_acre$model_data$t == 0, "pc11_ag_acre_ln"], na.rm = TRUE),
    format = "%5.3f"
  )
  summary_rows[[length(summary_rows) + 1L]] <- data.frame(
    outcome = "pc11_ag_acre_ln",
    estimate = stats_acre$estimate,
    std_error = stats_acre$std_error,
    p_value = stats_acre$p_value,
    control_mean = mean(fit_acre$model_data[fit_acre$model_data$t == 0, "pc11_ag_acre_ln"], na.rm = TRUE),
    control_sd = NA_real_,
    n = stats_acre$n,
    r2 = stats_acre$r2,
    stringsAsFactors = FALSE
  )

  for (outcome in c("any_noncalorie", "any_noncerpul", "any_perish")) {
    prepared <- prepare_fast_iv(
      data = data,
      outcome = outcome,
      endogenous = "r2012",
      instrument = "t",
      rhs_terms = c("left", "right", ctx$controls, "factor(vhg_dist_id)"),
      weight_var = weight_var
    )
    fit <- fit_fast_iv(prepared)
    stats <- extract_fast_iv_term(fit, "r2012")

    store_est_tpl(
      using = results_path,
      name = outcome,
      estimate = stats$estimate,
      std_error = stats$std_error,
      p_value = stats$p_value,
      n = stats$n,
      r2 = stats$r2,
      all = TRUE
    )
    store_val_tpl(
      using = results_path,
      name = paste0(outcome, "_mean"),
      value = mean(fit$model_data[fit$model_data$t == 0, outcome], na.rm = TRUE),
      format = "%5.3f"
    )

    summary_rows[[length(summary_rows) + 1L]] <- data.frame(
      outcome = outcome,
      estimate = stats$estimate,
      std_error = stats$std_error,
      p_value = stats$p_value,
      control_mean = mean(fit$model_data[fit$model_data$t == 0, outcome], na.rm = TRUE),
      control_sd = NA_real_,
      n = stats$n,
      r2 = stats$r2,
      stringsAsFactors = FALSE
    )
  }

  summary_data <- do.call(rbind, summary_rows)
  utils::write.csv(summary_data, summary_path, row.names = FALSE)

  table_from_tpl(
    template = file.path(ctx$config$table_templates, "ag_master_tpl.tex"),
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
