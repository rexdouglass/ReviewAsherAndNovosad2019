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

run_balance <- function(ctx = get_pmgsy_context()) {
  data <- read_pmgsy_working_aer()
  sample <- data[mainsample_mask(data), , drop = FALSE]
  results_path <- file.path(ctx$config$pmgsytmp, "balancedata.csv")
  summary_path <- file.path(ctx$config$pmgsytmp, "balance_r.csv")
  table_path <- file.path(ctx$config$out, "balance.tex")
  weight_var <- paste0("kernel_", ctx$kernel, "_", ctx$mainband)

  if (file.exists(results_path)) {
    unlink(results_path)
  }

  summary_rows <- vector("list", length(ctx$controls))

  for (index in seq_along(ctx$controls)) {
    variable <- ctx$controls[[index]]
    full_sample <- sample[[variable]]
    below_threshold <- sample[sample$t == 0, variable]
    over_threshold <- sample[sample$t == 1, variable]

    full_mean <- mean(full_sample, na.rm = TRUE)
    below_mean <- mean(below_threshold, na.rm = TRUE)
    over_mean <- mean(over_threshold, na.rm = TRUE)
    mean_diff <- over_mean - below_mean
    mean_p_value <- tryCatch(
      stats::t.test(sample[[variable]] ~ sample$t, var.equal = TRUE)$p.value,
      error = function(...) NA_real_
    )

    store_val_tpl(results_path, paste0(variable, "_mean"), full_mean, format = "%5.3f")
    store_val_tpl(results_path, "N_mean", sum(!is.na(full_sample)), format = "%10.0f")
    store_val_tpl(results_path, paste0(variable, "_bt"), below_mean, format = "%5.3f")
    store_val_tpl(results_path, "N_bt", sum(!is.na(below_threshold)), format = "%10.0f")
    store_val_tpl(results_path, paste0(variable, "_ot"), over_mean, format = "%5.3f")
    store_val_tpl(results_path, "N_ot", sum(!is.na(over_threshold)), format = "%10.0f")
    store_val_tpl(results_path, paste0(variable, "_dm"), mean_diff, format = "%5.2f")
    store_val_tpl(results_path, paste0(variable, "_pv"), mean_p_value, format = "%5.2f")

    prepared_iv <- prepare_fast_iv(
      data = sample,
      outcome = variable,
      endogenous = "r2012",
      instrument = "t",
      # The published Table 1 RD column matches the no-extra-controls
      # specification with FE and kernel weights, not the archived
      # balance.do file that partials out the other balance variables.
      rhs_terms = c("left", "right", "factor(vhg_dist_id)"),
      weight_var = weight_var
    )
    iv_fit <- fit_fast_iv(prepared_iv)
    iv_stats <- extract_fast_iv_term(iv_fit, "r2012")

    store_est_tpl(
      using = results_path,
      name = variable,
      estimate = iv_stats$estimate,
      p_value = iv_stats$p_value,
      format = "%5.3f",
      beta = TRUE,
      p = TRUE
    )

    summary_rows[[index]] <- data.frame(
      variable = variable,
      full_mean = full_mean,
      below_mean = below_mean,
      over_mean = over_mean,
      mean_diff = mean_diff,
      mean_p_value = mean_p_value,
      rd_estimate = iv_stats$estimate,
      rd_std_error = iv_stats$std_error,
      rd_p_value = iv_stats$p_value,
      stringsAsFactors = FALSE
    )
  }

  summary_data <- do.call(rbind, summary_rows)
  utils::write.csv(summary_data, summary_path, row.names = FALSE)

  table_from_tpl(
    template = file.path(ctx$config$table_templates, "balance_tpl.tex"),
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
