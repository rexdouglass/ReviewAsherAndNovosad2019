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

run_pop_age_gender <- function(ctx = get_pmgsy_context()) {
  data <- read_pmgsy_working_aer_mainsample()
  results_path <- file.path(ctx$config$pmgsytmp, "pop_age_gender_data.csv")
  summary_path <- file.path(ctx$config$pmgsytmp, "pop_age_gender_r.csv")
  table_path <- file.path(ctx$config$out, "pop_age_gender.tex")
  if (file.exists(results_path)) unlink(results_path)
  weight_var <- paste0("kernel_", ctx$kernel, "_", ctx$mainband)
  base_rhs <- c("left", "right", ctx$controls, "factor(vhg_dist_id)")
  summary_rows <- list()

  for (spec in list(
    list(outcome = "pc11_pca_tot_p", endog = "r2011", name = "lev"),
    list(outcome = "pc11_pop_ln", endog = "r2011", name = "log")
  )) {
    prepared <- prepare_fast_iv(data, spec$outcome, spec$endog, "t", base_rhs, weight_var)
    fit <- fit_fast_iv(prepared)
    stats <- extract_fast_iv_term(fit, spec$endog)
    store_est_tpl(results_path, spec$name, stats$estimate, stats$std_error, stats$p_value, stats$n, stats$r2, all = TRUE)
    store_val_tpl(results_path, paste0(spec$name, "_mean"), mean(fit$model_data[fit$model_data$t == 0, spec$outcome], na.rm = TRUE), "%5.2f")
    summary_rows[[length(summary_rows) + 1L]] <- data.frame(
      outcome = spec$outcome, estimate = stats$estimate, std_error = stats$std_error, p_value = stats$p_value,
      control_mean = mean(fit$model_data[fit$model_data$t == 0, spec$outcome], na.rm = TRUE), n = stats$n, r2 = stats$r2,
      stringsAsFactors = FALSE
    )
  }

  for (gender in c("age", "male")) {
    for (agegroup in c("11_20", "21_30", "31_40", "41_50", "51_60")) {
      outcome <- paste0("secc_", gender, "_share_", agegroup)
      prepared <- prepare_fast_iv(data, outcome, "r2012", "t", base_rhs, weight_var)
      fit <- fit_fast_iv(prepared)
      stats <- extract_fast_iv_term(fit, "r2012")
      key <- paste0(agegroup, gender)
      store_est_tpl(results_path, key, stats$estimate, stats$std_error, stats$p_value, stats$n, stats$r2, all = TRUE)
      store_val_tpl(results_path, paste0(key, "_mean"), mean(fit$model_data[fit$model_data$t == 0, outcome], na.rm = TRUE), "%5.2f")
      summary_rows[[length(summary_rows) + 1L]] <- data.frame(
        outcome = outcome, estimate = stats$estimate, std_error = stats$std_error, p_value = stats$p_value,
        control_mean = mean(fit$model_data[fit$model_data$t == 0, outcome], na.rm = TRUE), n = stats$n, r2 = stats$r2,
        stringsAsFactors = FALSE
      )
    }
  }

  summary_data <- do.call(rbind, summary_rows)
  utils::write.csv(summary_data, summary_path, row.names = FALSE)
  table_from_tpl(file.path(ctx$config$table_templates, "pop_age_gender_tpl.tex"), results_path, table_path, drop_stars = TRUE)
  invisible(list(summary = summary_data, table_path = table_path))
}
