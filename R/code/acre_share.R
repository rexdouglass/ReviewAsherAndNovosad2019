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

run_acre_share <- function(ctx = get_pmgsy_context()) {
  data <- read_pmgsy_working_aer_mainsample()
  summary_path <- file.path(ctx$config$pmgsytmp, "acre_share_r.csv")
  table_path <- file.path(ctx$config$out, "acre_share_rd.tex")
  weight_var <- paste0("kernel_", ctx$kernel, "_", ctx$mainband)
  rhs_terms <- c("left", "right", ctx$controls, "factor(vhg_dist_id)")
  outcomes <- list(
    list(variable = "secc_acre_landless_share", label = "Landless"),
    list(variable = "secc_acre_02_share", label = "0-2 Acres"),
    list(variable = "secc_acre_24_share", label = "2-4 Acres"),
    list(variable = "secc_acre_4p_share", label = "4+ Acres")
  )
  summary_rows <- vector("list", length(outcomes))
  for (i in seq_along(outcomes)) {
    outcome <- outcomes[[i]]
    prepared <- prepare_fast_iv(data, outcome$variable, "r2012", "t", rhs_terms, weight_var)
    fit <- fit_fast_iv(prepared)
    stats <- extract_fast_iv_term(fit, "r2012")
    summary_rows[[i]] <- data.frame(
      variable = outcome$variable, label = outcome$label, estimate = stats$estimate, std_error = stats$std_error,
      p_value = stats$p_value, control_mean = mean(fit$model_data[fit$model_data$t == 0, outcome$variable], na.rm = TRUE),
      n = stats$n, r2 = stats$r2, stringsAsFactors = FALSE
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
    )
  )
  invisible(list(summary = summary_data, table_path = table_path))
}
