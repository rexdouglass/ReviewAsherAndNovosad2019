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

run_robust_lm <- function(data, formula, term) {
  fit <- stats::lm(formula, data = data, na.action = stats::na.omit)
  extract_model_term(fit, term)
}

dta_names <- function(path) {
  names(haven::read_dta(path, n_max = 0))
}

demean_by_group <- function(x, group) {
  x - stats::ave(x, group, FUN = function(values) mean(values, na.rm = TRUE))
}

fit_group_fe_lm <- function(data, outcome, regressors, group_var) {
  regressors <- as.character(regressors)
  required_vars <- unique(c(outcome, regressors, group_var))
  row_id <- which(stats::complete.cases(data[required_vars]))
  model_data <- data[row_id, required_vars, drop = FALSE]

  group <- model_data[[group_var]]
  y <- demean_by_group(model_data[[outcome]], group)
  x <- vapply(
    regressors,
    function(variable) demean_by_group(model_data[[variable]], group),
    numeric(nrow(model_data))
  )
  x <- as.matrix(x)
  if (is.null(dim(x))) {
    x <- matrix(x, ncol = 1)
    colnames(x) <- regressors
  }

  xtx <- crossprod(x)
  coefficients <- as.numeric(solve(xtx, crossprod(x, y)))
  names(coefficients) <- regressors

  residuals <- as.numeric(y - x %*% coefficients)
  meat <- crossprod(x * residuals)
  n <- nrow(x)
  k <- ncol(x)
  vcov <- solve(xtx) %*% meat %*% solve(xtx)
  vcov <- (n / (n - k)) * vcov
  dimnames(vcov) <- list(regressors, regressors)

  total_ss <- sum((y - mean(y)) ^ 2)
  r2 <- if (isTRUE(all.equal(total_ss, 0))) NA_real_ else 1 - sum(residuals ^ 2) / total_ss

  list(
    coefficients = coefficients,
    vcov = vcov,
    n = n,
    r2 = r2,
    row_id = row_id
  )
}

extract_group_fe_term <- function(fit, term) {
  estimate <- unname(fit$coefficients[[term]])
  std_error <- sqrt(unname(fit$vcov[term, term]))
  statistic <- estimate / std_error
  p_value <- 2 * stats::pt(abs(statistic), df = fit$n - length(fit$coefficients), lower.tail = FALSE)

  list(
    estimate = estimate,
    std_error = std_error,
    statistic = statistic,
    p_value = p_value,
    n = fit$n,
    r2 = fit$r2
  )
}

normalize_state_name <- function(x) {
  gsub("\\s+", " ", tolower(trimws(x)))
}

run_ndvi_validation_table <- function(ctx = get_pmgsy_context()) {
  shrug_key_path <- require_data_file(
    file.path(ctx$config$shrug_keys, "shrug_pc01r_key.dta"),
    "SHRUG PC01 key"
  )
  shrug_pcec_path <- require_data_file(
    file.path(ctx$config$shrug_data, "shrug_pcec.dta"),
    "SHRUG PCEC village file"
  )
  ndvi_path <- require_data_file(file.path(ctx$config$ndvi, "ndvi_pc01.dta"))
  evi_path <- require_data_file(file.path(ctx$config$ndvi, "evi_pc01.dta"))
  ddp_path <- require_data_file(file.path(ctx$config$ddp, "ddp_master_nddp_price05_long.dta"))
  district_key_path <- require_data_file(
    file.path(ctx$config$keys, "pc91pc01districtkey_01superdist.dta")
  )

  results_path <- file.path(ctx$config$pmgsytmp, "ndvi_validation_data.csv")
  table_path <- file.path(ctx$config$out, "ndvi_evi_validation.tex")
  stars_table_path <- file.path(ctx$config$out, "ndvi_evi_validation_stars.tex")

  if (file.exists(results_path)) {
    unlink(results_path)
  }

  ndvi_names <- dta_names(ndvi_path)
  evi_names <- dta_names(evi_path)

  ndvi_keep <- unique(c(
    "pc01_state_id",
    "pc01_district_id",
    "pc01_village_id",
    ndvi_names[grepl("delta", ndvi_names)]
  ))
  evi_keep <- unique(c(
    "pc01_state_id",
    "pc01_district_id",
    "pc01_village_id",
    evi_names[grepl("delta", evi_names)]
  ))

  ndvi_data <- as.data.frame(haven::read_dta(
    ndvi_path,
    col_select = tidyselect::all_of(ndvi_keep)
  ))
  evi_data <- as.data.frame(haven::read_dta(
    evi_path,
    col_select = tidyselect::all_of(evi_keep)
  ))
  shrug_key <- as.data.frame(haven::read_dta(
    shrug_key_path,
    col_select = c("pc01_state_id", "pc01_village_id", "shrid")
  ))
  shrug_pcec <- as.data.frame(haven::read_dta(
    shrug_pcec_path,
    col_select = c("shrid", "pc01_vd_area")
  ))
  district_key <- as.data.frame(haven::read_dta(
    district_key_path,
    col_select = c("pc01_state_id", "pc01_district_id", "superdist")
  ))

  merge_keys <- c("pc01_state_id", "pc01_village_id")
  overlapping_nonkeys <- setdiff(intersect(names(ndvi_data), names(evi_data)), merge_keys)
  evi_data <- evi_data[setdiff(names(evi_data), overlapping_nonkeys)]

  merged_satellite <- merge(
    ndvi_data,
    evi_data,
    by = merge_keys
  )
  merged_satellite <- merge(
    merged_satellite,
    shrug_key[c("pc01_state_id", "pc01_village_id", "shrid")],
    by = c("pc01_state_id", "pc01_village_id")
  )

  delta_vars <- names(merged_satellite)[grepl("delta", names(merged_satellite))]
  collapse_vars <- c("shrid", "pc01_state_id", "pc01_district_id", "pc01_village_id", delta_vars)
  merged_satellite <- stats::aggregate(
    merged_satellite[delta_vars],
    by = merged_satellite[c("shrid", "pc01_state_id", "pc01_district_id", "pc01_village_id")],
    FUN = sum,
    na.rm = TRUE
  )
  merged_satellite <- merged_satellite[!duplicated(merged_satellite$shrid), , drop = FALSE]

  merged_satellite <- merge(
    merged_satellite,
    shrug_pcec[c("shrid", "pc01_vd_area")],
    by = "shrid"
  )
  merged_satellite <- merged_satellite[
    !is.na(merged_satellite$pc01_vd_area) & merged_satellite$pc01_vd_area != 0,
    ,
    drop = FALSE
  ]

  district_area <- stats::aggregate(
    pc01_vd_area ~ pc01_state_id + pc01_district_id,
    data = merged_satellite,
    FUN = sum,
    na.rm = TRUE
  )
  names(district_area)[[3]] <- "pc01_vd_area_district"
  merged_satellite <- merge(
    merged_satellite,
    district_area,
    by = c("pc01_state_id", "pc01_district_id")
  )

  sat_weight_vars <- names(merged_satellite)[grepl("^(ndvi|evi).*(delta)", names(merged_satellite))]
  district_weights <- merged_satellite$pc01_vd_area / merged_satellite$pc01_vd_area_district
  merged_satellite[sat_weight_vars] <- lapply(
    merged_satellite[sat_weight_vars],
    function(column) column * district_weights
  )

  district_satellite <- stats::aggregate(
    merged_satellite[c(sat_weight_vars, "pc01_vd_area")],
    by = merged_satellite[c("pc01_state_id", "pc01_district_id")],
    FUN = sum,
    na.rm = TRUE
  )
  district_satellite$state_id <- as.integer(factor(district_satellite$pc01_state_id))

  district_satellite <- merge(
    district_satellite,
    district_key[c("pc01_state_id", "pc01_district_id", "superdist")],
    by = c("pc01_state_id", "pc01_district_id")
  )

  superdist_area <- stats::aggregate(
    pc01_vd_area ~ superdist,
    data = district_satellite,
    FUN = sum,
    na.rm = TRUE
  )
  names(superdist_area)[[2]] <- "pc01_vd_area_superdist"
  district_satellite <- merge(district_satellite, superdist_area, by = "superdist")

  ndvi_weight_vars <- names(district_satellite)[grepl("^ndvi", names(district_satellite))]
  superdist_weights <- district_satellite$pc01_vd_area / district_satellite$pc01_vd_area_superdist
  district_satellite[ndvi_weight_vars] <- lapply(
    district_satellite[ndvi_weight_vars],
    function(column) column * superdist_weights
  )

  keep_vars <- c(
    "superdist",
    paste0("ndvi_delta_k_", 2000:2006),
    paste0("evi_delta_k_", 2000:2006)
  )
  district_satellite <- district_satellite[keep_vars]
  superdist_satellite <- stats::aggregate(
    district_satellite[setdiff(names(district_satellite), "superdist")],
    by = district_satellite["superdist"],
    FUN = sum,
    na.rm = TRUE
  )

  ndvi_long <- reshape(
    superdist_satellite[c("superdist", paste0("ndvi_delta_k_", 2000:2006))],
    direction = "long",
    varying = paste0("ndvi_delta_k_", 2000:2006),
    v.names = "ndvi_delta",
    timevar = "year",
    times = 2000:2006
  )
  evi_long <- reshape(
    superdist_satellite[c("superdist", paste0("evi_delta_k_", 2000:2006))],
    direction = "long",
    varying = paste0("evi_delta_k_", 2000:2006),
    v.names = "evi_delta",
    timevar = "year",
    times = 2000:2006
  )
  ndvi_backbone <- merge(
    ndvi_long[c("superdist", "year", "ndvi_delta")],
    evi_long[c("superdist", "year", "evi_delta")],
    by = c("superdist", "year")
  )
  ndvi_backbone$ndvi_delta <- winsorize_quantile(ndvi_backbone$ndvi_delta)
  ndvi_backbone$evi_delta <- winsorize_quantile(ndvi_backbone$evi_delta)

  ddp_data <- as.data.frame(haven::read_dta(ddp_path))
  ddp_data <- ddp_data[ddp_data$sector == "ag" & !ddp_data$year %in% c(2007, 2008), , drop = FALSE]
  ddp_data <- ddp_data[c("pc01_state_id", "pc01_state_name", "superdist", "year", "ddp")]
  ddp_data <- merge(ddp_data, ndvi_backbone, by = c("superdist", "year"), all.x = TRUE)
  ddp_data$state_id <- as.integer(factor(ddp_data$pc01_state_id))
  ddp_data <- ddp_data[ddp_data$ndvi_delta != 0 & ddp_data$evi_delta != 0, , drop = FALSE]
  ddp_data$ln_ndvi_delta <- log(ddp_data$ndvi_delta + 1)
  ddp_data$ln_evi_delta <- log(ddp_data$evi_delta + 1)
  ddp_data$ln_ddp <- log(ddp_data$ddp + 1)

  working_path <- file.path(ctx$config$pmgsy_data, "pmgsy_working_aer.dta")
  working_names <- dta_names(working_path)
  keep_vars <- c(
    working_names[grepl("delta", working_names)],
    working_names[grepl("^evi", working_names)],
    working_names[grepl("^cropsuit", working_names)],
    "any_irr_acre_share",
    "pc01_state_id",
    "pc01_district_id",
    "pc01_village_id",
    "mainsample",
    "secc_cons_per_cap",
    "cons_pc_win_ln",
    "dist_id",
    "state_id",
    "pc01_state_name"
  )
  keep_vars <- unique(keep_vars[keep_vars %in% working_names])
  working_data <- as.data.frame(haven::read_dta(
    working_path,
    col_select = tidyselect::all_of(keep_vars)
  ))
  working_data$cs_l_ln <- log(working_data$cropsuit_rf_c_low)
  working_data$pc01_state_name_norm <- normalize_state_name(working_data$pc01_state_name)

  ag_states <- c("chhattisgarh", "gujarat", "madhya pradesh", "maharashtra", "orissa", "odisha", "rajasthan")

  for (type in c("ndvi", "evi")) {
    sample_data <- working_data[
      working_data$pc01_state_name_norm %in% ag_states,
      ,
      drop = FALSE
    ]
    outcome <- paste0(type, "_delta_2011_2013_ln")
    all_fit <- fit_group_fe_lm(
      sample_data,
      outcome = outcome,
      regressors = c("cs_l_ln", "any_irr_acre_share", "cons_pc_win_ln"),
      group_var = "dist_id"
    )
    stats_cropsuit_all <- extract_group_fe_term(all_fit, "cs_l_ln")
    stats_irr_all <- extract_group_fe_term(all_fit, "any_irr_acre_share")
    stats_cons_all <- extract_group_fe_term(all_fit, "cons_pc_win_ln")
    store_est_tpl(using = results_path, name = paste0(type, "_cropsuit_all"), all = TRUE,
      estimate = stats_cropsuit_all$estimate, std_error = stats_cropsuit_all$std_error,
      p_value = stats_cropsuit_all$p_value, n = stats_cropsuit_all$n, r2 = stats_cropsuit_all$r2)
    store_est_tpl(using = results_path, name = paste0(type, "_irr_all"), all = TRUE,
      estimate = stats_irr_all$estimate, std_error = stats_irr_all$std_error,
      p_value = stats_irr_all$p_value, n = stats_irr_all$n, r2 = stats_irr_all$r2)
    store_est_tpl(using = results_path, name = paste0(type, "_cons_all"), all = TRUE,
      estimate = stats_cons_all$estimate, std_error = stats_cons_all$std_error,
      p_value = stats_cons_all$p_value, n = stats_cons_all$n, r2 = stats_cons_all$r2)
    all_sample <- sample_data[all_fit$row_id, , drop = FALSE]

    cropsuit_fit <- extract_group_fe_term(
      fit_group_fe_lm(
        all_sample,
        outcome = outcome,
        regressors = "cs_l_ln",
        group_var = "dist_id"
      ),
      "cs_l_ln"
    )
    irr_fit <- extract_group_fe_term(
      fit_group_fe_lm(
        all_sample,
        outcome = outcome,
        regressors = "any_irr_acre_share",
        group_var = "dist_id"
      ),
      "any_irr_acre_share"
    )
    cons_fit <- extract_group_fe_term(
      fit_group_fe_lm(
        all_sample,
        outcome = outcome,
        regressors = "cons_pc_win_ln",
        group_var = "dist_id"
      ),
      "cons_pc_win_ln"
    )

    store_est_tpl(using = results_path, name = paste0(type, "_cropsuit"), all = TRUE,
      estimate = cropsuit_fit$estimate, std_error = cropsuit_fit$std_error,
      p_value = cropsuit_fit$p_value, n = cropsuit_fit$n, r2 = cropsuit_fit$r2)
    store_est_tpl(using = results_path, name = paste0(type, "_irr"), all = TRUE,
      estimate = irr_fit$estimate, std_error = irr_fit$std_error,
      p_value = irr_fit$p_value, n = irr_fit$n, r2 = irr_fit$r2)
    store_est_tpl(using = results_path, name = paste0(type, "_cons"), all = TRUE,
      estimate = cons_fit$estimate, std_error = cons_fit$std_error,
      p_value = cons_fit$p_value, n = cons_fit$n, r2 = cons_fit$r2)
  }

  state_term <- if ("state" %in% names(ddp_data)) "factor(state)" else "factor(state_id)"

  district_specs <- list(
    ndvi_ddp_state = list(formula = stats::as.formula(paste("ln_ndvi_delta ~ ln_ddp +", state_term)), term = "ln_ddp"),
    ndvi_ddp_state_year = list(formula = stats::as.formula("ln_ndvi_delta ~ ln_ddp + factor(state_id) * factor(year)"), term = "ln_ddp"),
    ndvi_ddp_dist = list(formula = stats::as.formula("ln_ndvi_delta ~ ln_ddp + factor(superdist)"), term = "ln_ddp"),
    ndvi_ddp_dist_year = list(formula = stats::as.formula("ln_ndvi_delta ~ ln_ddp + factor(superdist) + factor(year)"), term = "ln_ddp"),
    evi_ddp_state = list(formula = stats::as.formula(paste("ln_evi_delta ~ ln_ddp +", state_term)), term = "ln_ddp"),
    evi_ddp_state_year = list(formula = stats::as.formula("ln_evi_delta ~ ln_ddp + factor(state_id) * factor(year)"), term = "ln_ddp"),
    evi_ddp_dist = list(formula = stats::as.formula("ln_evi_delta ~ ln_ddp + factor(superdist)"), term = "ln_ddp"),
    evi_ddp_dist_year = list(formula = stats::as.formula("ln_evi_delta ~ ln_ddp + factor(superdist) + factor(year)"), term = "ln_ddp")
  )

  for (name in names(district_specs)) {
    spec <- district_specs[[name]]
    model_data <- subset_complete_cases(ddp_data, all.vars(spec$formula))
    stats <- run_robust_lm(model_data, spec$formula, spec$term)
    store_est_tpl(
      using = results_path,
      name = name,
      estimate = stats$estimate,
      std_error = stats$std_error,
      p_value = stats$p_value,
      n = stats$n,
      r2 = stats$r2,
      all = TRUE,
      format = "%4.3f"
    )
  }

  table_from_tpl(
    template = file.path(ctx$config$table_templates, "ndvi_ag_validation_tpl.tex"),
    replacement = results_path,
    output = table_path,
    drop_stars = TRUE
  )
  table_from_tpl(
    template = file.path(ctx$config$table_templates, "ndvi_ag_validation_tpl.tex"),
    replacement = results_path,
    output = stars_table_path,
    add_stars = TRUE
  )

  invisible(
    list(
      table_path = table_path,
      stars_table_path = stars_table_path,
      replacement = results_path
    )
  )
}
