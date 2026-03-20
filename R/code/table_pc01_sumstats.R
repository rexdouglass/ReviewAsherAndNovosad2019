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

store_summary_stat <- function(data, variable, suffix, using, format) {
  values <- data[[variable]]
  store_val_tpl(
    using = using,
    name = paste0(variable, "_mean", suffix),
    value = mean(values, na.rm = TRUE),
    format = format
  )
  store_val_tpl(
    using = using,
    name = paste0(variable, "_sd", suffix),
    value = stats::sd(values, na.rm = TRUE),
    format = format
  )
}

run_table_pc01_sumstats <- function(ctx = get_pmgsy_context()) {
  shrug_pcec_path <- require_data_file(
    file.path(ctx$config$shrug_data, "shrug_pcec.dta"),
    "SHRUG PCEC village file"
  )
  results_path <- file.path(ctx$config$pmgsytmp, "pc01_sumstats_data.csv")
  table_path <- file.path(ctx$config$out, "pc01_sumstats.tex")

  if (file.exists(results_path)) {
    unlink(results_path)
  }

  data <- as.data.frame(haven::read_dta(shrug_pcec_path))
  data <- data[!is.na(data$pc01_pca_tot_p) & data$pc01_pca_tot_p != 0, , drop = FALSE]

  data$app_pr <- !is.na(data$pc01_vd_app_pr) & data$pc01_vd_app_pr == 1
  data$primary_school <- ifelse(!is.na(data$pc01_vd_p_sch), data$pc01_vd_p_sch > 0, NA)
  data$med_center <- data$pc01_vd_medi_fac
  data$electric <- !is.na(data$pc01_vd_power_all) & data$pc01_vd_power_all == 1
  data$pc01_sc_share <- data$pc01_pca_p_sc / data$pc01_pca_tot_p
  data$pc01_lit_share <- 1 - (data$pc01_pca_p_ill / data$pc01_pca_tot_p)
  data$irr_share <- data$pc01_vd_tot_irr / (data$pc01_vd_un_irr + data$pc01_vd_tot_irr)

  share_vars <- c("primary_school", "med_center", "electric", "irr_share", "pc01_lit_share", "pc01_sc_share")
  level_vars <- c("pc01_vd_dist_town", "pc01_pca_tot_p")

  for (variable in share_vars) {
    store_summary_stat(data[!data$app_pr, , drop = FALSE], variable, "0", results_path, "%7.3f")
    store_summary_stat(data[data$app_pr, , drop = FALSE], variable, "1", results_path, "%7.3f")
    store_summary_stat(data, variable, "", results_path, "%7.3f")
  }

  for (variable in level_vars) {
    store_summary_stat(data[!data$app_pr, , drop = FALSE], variable, "0", results_path, "%7.1f")
    store_summary_stat(data[data$app_pr, , drop = FALSE], variable, "1", results_path, "%7.1f")
    store_summary_stat(data, variable, "", results_path, "%7.1f")
  }

  store_val_tpl(using = results_path, name = "count0", value = sum(!data$app_pr), format = "%7.0f")
  store_val_tpl(using = results_path, name = "count1", value = sum(data$app_pr), format = "%7.0f")
  store_val_tpl(using = results_path, name = "count", value = nrow(data), format = "%7.0f")

  table_from_tpl(
    template = file.path(ctx$config$table_templates, "pc01_sumstats_tpl.tex"),
    replacement = results_path,
    output = table_path
  )

  invisible(
    list(
      table_path = table_path,
      replacement = results_path
    )
  )
}
