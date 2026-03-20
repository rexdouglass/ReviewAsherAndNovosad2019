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

run_labor <- function(ctx = get_pmgsy_context()) {
  data <- read_pmgsy_working_aer_mainsample()
  summary_path <- file.path(ctx$config$pmgsytmp, "labor_r.csv")
  table_path <- file.path(ctx$config$out, "labor_shift_rd_final.tex")
  weight_var <- paste0("kernel_", ctx$kernel, "_", ctx$mainband)
  rhs_terms <- c("left", "right", ctx$controls, "factor(vhg_dist_id)")
  outcomes <- list(
    list(variable = "nco2d_cultiv_share", label = "Agriculture", group = "Occupation"),
    list(variable = "nco2d_manlab_share", label = "Manual Labor", group = "Occupation"),
    list(variable = "secc_inc_cultiv_share", label = "Agriculture", group = "Household Income Source"),
    list(variable = "secc_inc_manlab_share", label = "Manual Labor", group = "Household Income Source")
  )

  summary_rows <- vector("list", length(outcomes))

  for (index in seq_along(outcomes)) {
    outcome <- outcomes[[index]]
    prepared <- prepare_fast_iv(
      data = data,
      outcome = outcome$variable,
      endogenous = "r2012",
      instrument = "t",
      rhs_terms = rhs_terms,
      weight_var = weight_var
    )
    fit <- fit_fast_iv(prepared)
    stats <- extract_fast_iv_term(fit, "r2012")
    control_mean <- mean(
      fit$model_data[fit$model_data$t == 0, outcome$variable],
      na.rm = TRUE
    )

    summary_rows[[index]] <- data.frame(
      variable = outcome$variable,
      label = outcome$label,
      group = outcome$group,
      estimate = stats$estimate,
      std_error = stats$std_error,
      p_value = stats$p_value,
      control_mean = control_mean,
      n = stats$n,
      r2 = stats$r2,
      stringsAsFactors = FALSE
    )
  }

  summary_data <- do.call(rbind, summary_rows)
  utils::write.csv(summary_data, summary_path, row.names = FALSE)

  render_estout_table(
    output = table_path,
    column_labels = summary_data$label,
    estimates = sprintf("%6.3f", summary_data$estimate),
    standard_errors = sprintf("%6.3f", summary_data$std_error),
    stats_rows = list(
      list(label = "Control group mean", values = sprintf("%6.3f", summary_data$control_mean)),
      list(label = "N", values = sprintf("%1.0f", summary_data$n)),
      list(label = "R2", values = sprintf("%5.2f", summary_data$r2))
    ),
    mgroups = list(
      list(label = "Occupation", span = 2),
      list(label = "Household Income Source", span = 2)
    )
  )

  invisible(
    list(
      summary = summary_data,
      table_path = table_path
    )
  )
}
