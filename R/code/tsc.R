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

run_tsc <- function(ctx = get_pmgsy_context()) {
  data <- read_pmgsy_working_aer_mainsample()
  data <- data[data$v_high_group == 1, , drop = FALSE]
  results_path <- file.path(ctx$config$pmgsytmp, "tsc_data.csv")
  summary_path <- file.path(ctx$config$pmgsytmp, "tsc_r.csv")
  table_path <- file.path(ctx$config$out, "tsc.tex")
  if (file.exists(results_path)) unlink(results_path)
  weight_var <- paste0("kernel_", ctx$kernel, "_", ctx$mainband)
  rhs_terms <- c("left", "right", ctx$controls, "factor(vhg_dist_id)")
  summary_rows <- list()

  for (var in c("pc11r_hl_latrine_oth_open", "pc11r_hl_latrine_inprem", "pc11r_hl_latrine_pit_svi", "pc11r_hl_latrine_pit_sop")) {
    outcome <- paste0(var, "_2")
    data[[outcome]] <- data[[var]] / 100
    prepared <- prepare_fast_iv(data, outcome, "r2011", "t", rhs_terms, weight_var)
    fit <- fit_fast_iv(prepared)
    stats <- extract_fast_iv_term(fit, "r2011")
    store_est_tpl(results_path, var, stats$estimate, stats$std_error, stats$p_value, stats$n, stats$r2, all = TRUE)
    store_val_tpl(results_path, paste0(var, "_mean"), mean(fit$model_data[fit$model_data$t == 0, outcome], na.rm = TRUE), "%5.3f")
    summary_rows[[length(summary_rows) + 1L]] <- data.frame(
      outcome = var, estimate = stats$estimate, std_error = stats$std_error, p_value = stats$p_value,
      control_mean = mean(fit$model_data[fit$model_data$t == 0, outcome], na.rm = TRUE), n = stats$n, r2 = stats$r2,
      stringsAsFactors = FALSE
    )
  }

  summary_data <- do.call(rbind, summary_rows)
  utils::write.csv(summary_data, summary_path, row.names = FALSE)
  table_from_tpl(file.path(ctx$config$table_templates, "tsc_tpl.tex"), results_path, table_path, drop_stars = TRUE)
  invisible(list(summary = summary_data, table_path = table_path))
}
