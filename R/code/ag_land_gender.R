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

run_ag_land_gender <- function(ctx = get_pmgsy_context()) {
  data <- read_pmgsy_working_aer_mainsample()
  results_path <- file.path(ctx$config$pmgsytmp, "ag_land_gender_data.csv")
  summary_path <- file.path(ctx$config$pmgsytmp, "ag_land_gender_r.csv")
  table_path <- file.path(ctx$config$out, "ag_land_gender.tex")
  if (file.exists(results_path)) unlink(results_path)
  weight_var <- paste0("kernel_", ctx$kernel, "_", ctx$mainband)
  rhs_terms <- c("left", "right", ctx$controls, "factor(vhg_dist_id)")
  summary_rows <- list()

  for (suffix in c("landless", "02", "24", "4p")) {
    outcome <- paste0("nco_", suffix, "_cult_share")
    key <- paste0("acre", suffix)
    prepared <- prepare_fast_iv(data, outcome, "r2012", "t", rhs_terms, weight_var)
    fit <- fit_fast_iv(prepared)
    stats <- extract_fast_iv_term(fit, "r2012")
    store_est_tpl(results_path, key, stats$estimate, stats$std_error, stats$p_value, stats$n, stats$r2, all = TRUE)
    store_val_tpl(results_path, paste0(key, "_mean"), mean(fit$model_data[fit$model_data$t == 0, outcome], na.rm = TRUE), "%5.3f")
    summary_rows[[length(summary_rows) + 1L]] <- data.frame(
      outcome = outcome, estimate = stats$estimate, std_error = stats$std_error, p_value = stats$p_value,
      control_mean = mean(fit$model_data[fit$model_data$t == 0, outcome], na.rm = TRUE), n = stats$n, r2 = stats$r2,
      stringsAsFactors = FALSE
    )
  }

  for (gender in c("p", "m", "f")) {
    for (agegroup in c("21_40", "41_60")) {
      outcome <- paste0("secc_nco04_cultiv_", gender, "_", agegroup, "_share")
      key <- paste0(gender, agegroup)
      prepared <- prepare_fast_iv(data, outcome, "r2012", "t", rhs_terms, weight_var)
      fit <- fit_fast_iv(prepared)
      stats <- extract_fast_iv_term(fit, "r2012")
      store_est_tpl(results_path, key, stats$estimate, stats$std_error, stats$p_value, stats$n, stats$r2, all = TRUE)
      store_val_tpl(results_path, paste0(key, "_mean"), mean(fit$model_data[fit$model_data$t == 0, outcome], na.rm = TRUE), "%5.3f")
      summary_rows[[length(summary_rows) + 1L]] <- data.frame(
        outcome = outcome, estimate = stats$estimate, std_error = stats$std_error, p_value = stats$p_value,
        control_mean = mean(fit$model_data[fit$model_data$t == 0, outcome], na.rm = TRUE), n = stats$n, r2 = stats$r2,
        stringsAsFactors = FALSE
      )
    }
  }

  summary_data <- do.call(rbind, summary_rows)
  utils::write.csv(summary_data, summary_path, row.names = FALSE)
  table_from_tpl(file.path(ctx$config$table_templates, "ag_land_gender_tpl.tex"), results_path, table_path, drop_stars = TRUE)
  invisible(list(summary = summary_data, table_path = table_path))
}
