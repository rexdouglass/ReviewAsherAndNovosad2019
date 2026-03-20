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
if (!exists("store_val_tpl", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "stata-tex", "stata-tex.R"), chdir = FALSE)
}
if (!exists("extract_model_term", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "pmgsy_include.R"), chdir = FALSE)
}

run_ihds_impute_coefs <- function() {
  input_path <- file.path(pmgsy_config$tmp, "ihds", "2011_household_member_rural.dta")
  required_inputs <- c(ihds_household_member_rural = input_path)
  report <- write_dependency_report(
    name = "ihds_impute_coefs",
    required_inputs = required_inputs,
    expected_outputs = c(
      file.path(pmgsy_config$pmgsytmp, "ihds_coef_data.csv"),
      file.path(pmgsy_config$out, "ihds_impute_coefs.tex")
    ),
    notes = c(
      "Requires the IHDS-derived temporary file built by impute_consumption_expenditure_secc_rural.",
      "If the input exists, this mirror runs the weighted coefficient table in R."
    )
  )
  if (length(report$missing)) {
    stop("Missing required inputs for ihds_impute_coefs. See: ", report$path, call. = FALSE)
  }

  data <- as.data.frame(haven::read_dta(input_path))
  keep_vars <- c(
    "COTOTAL", "WT", "land_own", "kisan_cc", "refrig", "num_room",
    "wall_mat_grass", "wall_mat_mud", "wall_mat_plastic", "wall_mat_wood",
    "wall_mat_brick", "wall_mat_gi", "wall_mat_stone", "wall_mat_concrete",
    "roof_mat_grass", "roof_mat_tile", "roof_mat_slate", "roof_mat_plastic",
    "roof_mat_gi", "roof_mat_brick", "roof_mat_stone", "roof_mat_concrete",
    "house_own_owned", "vehicle_two", "vehicle_four", "phone_landline_only",
    "phone_mobile_only", "phone_both", "high_inc_5000_10000", "high_inc_more_10000"
  )
  keep_vars <- keep_vars[keep_vars %in% names(data)]
  model_data <- data[stats::complete.cases(data[keep_vars]), keep_vars, drop = FALSE]
  model_data$.__weight__ <- model_data$WT

  regressors <- setdiff(keep_vars, c("COTOTAL", "WT"))
  formula <- stats::as.formula(paste("COTOTAL ~", paste(regressors, collapse = " + ")))
  model <- stats::lm(formula, data = model_data, weights = .__weight__, na.action = stats::na.omit)
  coef_table <- lmtest::coeftest(model, vcov. = sandwich::vcovHC(model, type = "HC1"))

  output_csv <- file.path(pmgsy_config$pmgsytmp, "ihds_coef_data.csv")
  if (file.exists(output_csv)) {
    unlink(output_csv)
  }

  for (variable in regressors) {
    store_val_tpl(using = output_csv, name = paste0(variable, "_beta"), value = coef_table[variable, 1], format = "%12.0f")
    store_val_tpl(using = output_csv, name = paste0(variable, "_se"), value = coef_table[variable, 2], format = "%12.0f")
    store_val_tpl(using = output_csv, name = paste0(variable, "_p"), value = coef_table[variable, 4])
  }

  store_val_tpl(using = output_csv, name = "cons_beta", value = coef_table["(Intercept)", 1], format = "%12.0f")
  store_val_tpl(using = output_csv, name = "cons_se", value = coef_table["(Intercept)", 2], format = "%12.0f")
  store_val_tpl(using = output_csv, name = "cons_p", value = coef_table["(Intercept)", 4])
  store_val_tpl(using = output_csv, name = "r2", value = summary(model)$r.squared, format = "%5.3f")
  store_val_tpl(using = output_csv, name = "n", value = stats::nobs(model), format = "%12.0f")

  output_table <- file.path(pmgsy_config$out, "ihds_impute_coefs.tex")
  table_from_tpl(
    template = file.path(pmgsy_config$table_templates, "cons_table_ihds_tpl.tex"),
    replacement = output_csv,
    output = output_table,
    drop_stars = TRUE
  )

  invisible(list(output_csv = output_csv, output_table = output_table))
}
