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

run_cons_disaggregated <- function(ctx = get_pmgsy_context()) {
  data <- read_pmgsy_working_aer_mainsample()
  results_path <- file.path(ctx$config$pmgsytmp, "cons_disag_data.csv")
  summary_path <- file.path(ctx$config$pmgsytmp, "cons_disag_r.csv")
  table_path <- file.path(ctx$config$out, "cons_disag.tex")
  if (file.exists(results_path)) unlink(results_path)

  data$roof_denom <- rowSums(data[paste0("secc_roof_mat", 1:9)], na.rm = TRUE)
  for (roof in 1:9) {
    data[[paste0("secc_roof_mat", roof, "_share")]] <- data[[paste0("secc_roof_mat", roof)]] / data$roof_denom
  }

  data$wall_denom <- rowSums(data[c("secc_wall_mat1", "secc_wall_mat2", "secc_wall_mat3", "secc_wall_mat4", "secc_wall_mat5", "secc_wall_mat6", "secc_wall_mat7", "secc_wall_mat8", "secc_wall_mat9")], na.rm = TRUE)
  for (wall in 1:9) {
    data[[paste0("secc_wall_mat", wall, "_share")]] <- data[[paste0("secc_wall_mat", wall)]] / data$wall_denom
  }

  data$phone_denom <- rowSums(data[paste0("secc_phone", 1:4)], na.rm = TRUE)
  for (phone in 1:3) {
    data[[paste0("secc_phone", phone, "_share")]] <- data[[paste0("secc_phone", phone)]] / data$phone_denom
  }

  data$house_own_denom <- rowSums(data[paste0("secc_house_own", 1:3)], na.rm = TRUE)
  data$secc_house_own1_share <- data$secc_house_own1 / data$house_own_denom

  data$high_inc_denom <- rowSums(data[paste0("secc_high_inc", 1:3)], na.rm = TRUE)
  data$secc_high_inc2_share <- data$secc_high_inc2 / data$high_inc_denom
  data$secc_high_inc3_share <- data$secc_high_inc3 / data$high_inc_denom

  secc_varlist <- c(
    "secc_land_own_share", "secc_kisan_cc_share", "secc_refrig_share", "secc_num_room_mean",
    paste0("secc_roof_mat", 1:9, "_share"),
    paste0("secc_wall_mat", 1:9, "_share"),
    "secc_veh_four_share", "secc_veh_two_share",
    paste0("secc_phone", 1:3, "_share"),
    "secc_house_own1_share", "secc_high_inc2_share", "secc_high_inc3_share"
  )

  weight_var <- paste0("kernel_", ctx$kernel, "_", ctx$mainband)
  rhs_terms <- c("left", "right", ctx$controls, "factor(vhg_dist_id)")
  summary_rows <- list()

  for (var in secc_varlist) {
    prepared <- prepare_fast_iv(data, var, "r2012", "t", rhs_terms, weight_var)
    fit <- fit_fast_iv(prepared)
    stats <- extract_fast_iv_term(fit, "r2012")
    store_est_tpl(results_path, var, stats$estimate, stats$std_error, stats$p_value, stats$n, stats$r2, all = TRUE)
    summary_rows[[length(summary_rows) + 1L]] <- data.frame(
      outcome = var, estimate = stats$estimate, std_error = stats$std_error, p_value = stats$p_value, n = stats$n, r2 = stats$r2,
      stringsAsFactors = FALSE
    )
  }

  summary_data <- do.call(rbind, summary_rows)
  utils::write.csv(summary_data, summary_path, row.names = FALSE)
  table_from_tpl(file.path(ctx$config$table_templates, "cons_disag_tpl.tex"), results_path, table_path, drop_stars = TRUE)
  invisible(list(summary = summary_data, table_path = table_path))
}
