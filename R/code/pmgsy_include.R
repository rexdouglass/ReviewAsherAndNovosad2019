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
if (!exists("store_est_tpl", mode = "function")) {
  source(
    file.path(pmgsy_config$r_code, "stata-tex", "stata-tex.R"),
    chdir = FALSE
  )
}

required_packages <- c("AER", "ggplot2", "haven", "lmtest", "sandwich")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages)) {
  stop(
    "Missing required R packages: ",
    paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}

pmgsy_cache <- new.env(parent = emptyenv())

indicator_on <- function(x) {
  !is.na(x) & x != 0
}

in_range <- function(x, lower, upper) {
  !is.na(x) & x >= lower & x <= upper
}

weighted_mean_na <- function(x, w) {
  keep <- !(is.na(x) | is.na(w))
  if (!any(keep)) {
    return(NA_real_)
  }
  stats::weighted.mean(x[keep], w[keep])
}

subset_complete_cases <- function(data, vars) {
  data[stats::complete.cases(data[vars]), , drop = FALSE]
}

model_r2 <- function(model) {
  summary_object <- summary(model)
  if (!is.null(summary_object$r.squared)) {
    return(unname(summary_object$r.squared))
  }
  NA_real_
}

weighted_r2 <- function(y, residuals, weights) {
  keep <- !(is.na(y) | is.na(residuals) | is.na(weights))
  if (!any(keep)) {
    return(NA_real_)
  }

  y <- y[keep]
  residuals <- residuals[keep]
  weights <- weights[keep]

  centered <- y - stats::weighted.mean(y, weights)
  tss <- sum(weights * centered ^ 2)
  rss <- sum(weights * residuals ^ 2)

  if (isTRUE(all.equal(tss, 0))) {
    return(NA_real_)
  }

  1 - rss / tss
}

extract_model_term <- function(model, term, vcov_matrix = NULL) {
  if (is.null(vcov_matrix)) {
    vcov_matrix <- sandwich::vcovHC(model, type = "HC1")
  }

  coef_table <- lmtest::coeftest(model, vcov. = vcov_matrix)
  if (!(term %in% rownames(coef_table))) {
    stop("Model term not found: ", term, call. = FALSE)
  }

  list(
    estimate = unname(coef_table[term, 1]),
    std_error = unname(coef_table[term, 2]),
    statistic = unname(coef_table[term, 3]),
    p_value = unname(coef_table[term, 4]),
    n = stats::nobs(model),
    r2 = model_r2(model)
  )
}

predict_with_ci <- function(model, newdata, level_multiplier = 1.65) {
  prediction <- stats::predict(model, newdata = newdata, se.fit = TRUE)
  data.frame(
    fit = unname(prediction$fit),
    lower = unname(prediction$fit - level_multiplier * prediction$se.fit),
    upper = unname(prediction$fit + level_multiplier * prediction$se.fit)
  )
}

get_var_label <- function(data, variable, default = variable) {
  label <- attr(data[[variable]], "label", exact = TRUE)
  if (is.null(label) || is.na(label) || !nzchar(trimws(label))) {
    return(default)
  }
  label
}

winsorize_quantile <- function(x, lower = 0.01, upper = 0.99) {
  cutoffs <- stats::quantile(
    x,
    probs = c(lower, upper),
    na.rm = TRUE,
    names = FALSE,
    type = 7
  )

  x <- pmax(x, cutoffs[[1]])
  x <- pmin(x, cutoffs[[2]])
  x
}

require_data_file <- function(path, description = basename(path)) {
  if (!file.exists(path)) {
    stop(
      "Missing required data file: ",
      description,
      " (expected at ",
      path,
      ")",
      call. = FALSE
    )
  }
  path
}

build_ols_formula <- function(outcome, rhs_terms) {
  stats::as.formula(paste(outcome, "~", paste(rhs_terms, collapse = " + ")))
}

build_iv_formula <- function(outcome, endogenous, instrument, rhs_terms) {
  lhs <- paste(c(endogenous, rhs_terms), collapse = " + ")
  rhs <- paste(c(instrument, rhs_terms), collapse = " + ")
  stats::as.formula(paste(outcome, "~", lhs, "|", rhs))
}

fit_weighted_lm <- function(data, outcome, rhs_terms, weight_var) {
  formula <- build_ols_formula(outcome, rhs_terms)
  required_vars <- unique(c(all.vars(formula), weight_var))
  model_data <- subset_complete_cases(data, required_vars)
  model_data$.__weight__ <- model_data[[weight_var]]
  stats::lm(
    formula,
    data = model_data,
    weights = .__weight__,
    na.action = stats::na.omit
  )
}

fit_weighted_iv <- function(data, outcome, endogenous, instrument, rhs_terms, weight_var) {
  formula <- build_iv_formula(outcome, endogenous, instrument, rhs_terms)
  required_vars <- unique(c(all.vars(formula), weight_var))
  model_data <- subset_complete_cases(data, required_vars)
  model_data$.__weight__ <- model_data[[weight_var]]
  AER::ivreg(formula, data = model_data, weights = .__weight__)
}

prepare_residualized_series <- function(
  data,
  outcome,
  rhs_terms,
  subset_mask = rep(TRUE, nrow(data)),
  weight_var = NULL
) {
  formula <- build_ols_formula(outcome, rhs_terms)
  required_vars <- unique(c(all.vars(formula), "v_pop", "bins20", weight_var))
  model_data <- data[subset_mask, required_vars, drop = FALSE]
  model_data <- subset_complete_cases(model_data, required_vars)

  if (!is.null(weight_var)) {
    model_data <- model_data[model_data[[weight_var]] > 0, , drop = FALSE]
    model_data$.__weight__ <- model_data[[weight_var]]
    fit <- stats::lm(
      formula,
      data = model_data,
      weights = .__weight__,
      na.action = stats::na.omit
    )
  } else {
    fit <- stats::lm(
      formula,
      data = model_data,
      na.action = stats::na.omit
    )
  }

  model_data$residual <- stats::residuals(fit)
  model_data
}

build_rd_fit_segment <- function(data, outcome_var = "outcome") {
  if (nrow(data) < 3) {
    return(data.frame())
  }

  fit <- stats::lm(
    stats::as.formula(paste(outcome_var, "~ v_pop")),
    data = data
  )
  grid <- data.frame(
    v_pop = seq(min(data$v_pop), max(data$v_pop), length.out = 200)
  )
  cbind(grid, predict_with_ci(fit, grid))
}

build_rd_plot_data <- function(
  data,
  outcome_var = "residual",
  bandwidth,
  bins_var = "bins20"
) {
  plot_data <- data[
    !is.na(data[[outcome_var]]) &
      !is.na(data$v_pop) &
      !is.na(data[[bins_var]]) &
      abs(data$v_pop) <= bandwidth,
    c("v_pop", bins_var, outcome_var),
    drop = FALSE
  ]
  names(plot_data) <- c("v_pop", "bin", "outcome")

  bins <- aggregate(
    cbind(v_pop, outcome) ~ bin,
    data = plot_data,
    FUN = mean
  )
  bins <- bins[order(bins$bin), , drop = FALSE]

  left_fit <- build_rd_fit_segment(
    plot_data[plot_data$v_pop < 0, c("v_pop", "outcome"), drop = FALSE]
  )
  right_fit <- build_rd_fit_segment(
    plot_data[plot_data$v_pop > 0, c("v_pop", "outcome"), drop = FALSE]
  )

  list(
    bins = bins,
    left_fit = left_fit,
    right_fit = right_fit,
    plot_data = plot_data
  )
}

prepare_fast_iv <- function(
  data,
  outcome,
  endogenous,
  instrument,
  rhs_terms,
  weight_var
) {
  rhs_formula <- stats::as.formula(paste("~", paste(rhs_terms, collapse = " + ")))
  required_vars <- unique(c(outcome, endogenous, instrument, weight_var, all.vars(rhs_formula)))
  model_data <- subset_complete_cases(data, required_vars)
  model_data <- model_data[model_data[[weight_var]] > 0, , drop = FALSE]

  exogenous <- stats::model.matrix(rhs_formula, data = model_data)
  sqrt_weights <- sqrt(model_data[[weight_var]])
  raw_x <- cbind(
    setNames(matrix(model_data[[endogenous]], ncol = 1), endogenous),
    exogenous
  )
  raw_z <- cbind(
    setNames(matrix(model_data[[instrument]], ncol = 1), instrument),
    exogenous
  )

  list(
    model_data = model_data,
    outcome = outcome,
    endogenous = endogenous,
    instrument = instrument,
    weight_var = weight_var,
    term_names = c(endogenous, colnames(exogenous)),
    y = model_data[[outcome]] * sqrt_weights,
    x = as.matrix(raw_x * sqrt_weights),
    z = as.matrix(raw_z * sqrt_weights),
    raw_x = as.matrix(raw_x),
    raw_y = model_data[[outcome]],
    raw_weights = model_data[[weight_var]]
  )
}

fit_fast_iv <- function(prepared) {
  qr_z <- qr(prepared$z)
  x_hat <- qr.fitted(qr_z, prepared$x)
  a_matrix <- crossprod(x_hat, prepared$x)
  coefficients <- as.numeric(
    solve(a_matrix, crossprod(x_hat, prepared$y))
  )
  names(coefficients) <- prepared$term_names

  weighted_residuals <- as.numeric(prepared$y - prepared$x %*% coefficients)
  raw_residuals <- as.numeric(prepared$raw_y - prepared$raw_x %*% coefficients)
  meat <- crossprod(x_hat * weighted_residuals)
  n <- nrow(prepared$x)
  k <- ncol(prepared$x)
  a_inv <- solve(a_matrix)
  vcov <- a_inv %*% meat %*% a_inv
  vcov <- (n / (n - k)) * vcov
  dimnames(vcov) <- list(prepared$term_names, prepared$term_names)

  list(
    coefficients = coefficients,
    vcov = vcov,
    weighted_residuals = weighted_residuals,
    residuals = raw_residuals,
    n = n,
    r2 = weighted_r2(prepared$raw_y, raw_residuals, prepared$raw_weights),
    model_data = prepared$model_data
  )
}

extract_fast_iv_term <- function(fit, term) {
  if (!(term %in% names(fit$coefficients))) {
    stop("Model term not found: ", term, call. = FALSE)
  }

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

read_pmgsy_working_aer <- function(refresh = FALSE) {
  cache_key <- "pmgsy_working_aer"

  if (!exists(cache_key, envir = pmgsy_cache, inherits = FALSE) || isTRUE(refresh)) {
    dataset <- haven::read_dta(file.path(pmgsy_config$pmgsy_data, "pmgsy_working_aer.dta"))
    assign(cache_key, as.data.frame(dataset), envir = pmgsy_cache)
  }

  get(cache_key, envir = pmgsy_cache, inherits = FALSE)
}

read_pmgsy_working_aer_mainsample <- function(refresh = FALSE) {
  cache_key <- "pmgsy_working_aer_mainsample"

  if (!exists(cache_key, envir = pmgsy_cache, inherits = FALSE) || isTRUE(refresh)) {
    dataset <- haven::read_dta(file.path(pmgsy_config$pmgsy_data, "pmgsy_working_aer_mainsample.dta"))
    assign(cache_key, as.data.frame(dataset), envir = pmgsy_cache)
  }

  get(cache_key, envir = pmgsy_cache, inherits = FALSE)
}

read_pmgsy_2015 <- function(refresh = FALSE) {
  cache_key <- "pmgsy_2015"

  if (!exists(cache_key, envir = pmgsy_cache, inherits = FALSE) || isTRUE(refresh)) {
    dataset <- haven::read_dta(file.path(pmgsy_config$pmgsy_data, "pmgsy_2015.dta"))
    assign(cache_key, as.data.frame(dataset), envir = pmgsy_cache)
  }

  get(cache_key, envir = pmgsy_cache, inherits = FALSE)
}

state_sample_mask <- function(data, ctx) {
  Reduce(`|`, lapply(ctx$states, function(variable) indicator_on(data[[variable]])))
}

no_road_mask <- function(data) {
  (!is.na(data$app_pr) & data$app_pr == 0) |
    (!is.na(data$con00) & data$con00 == 0)
}

nobad_mask <- function(data) {
  in_range(data$secc_pop_ratio, 0.8, 1.2)
}

rd_band_mask <- function(data, band) {
  indicator_on(data[[paste0("rd_band_", band)]])
}

mainsample_mask <- function(data) {
  indicator_on(data$mainsample)
}

save_plot_files <- function(plot, stem, width = 7, height = 5, dpi = 300) {
  ggplot2::ggsave(
    filename = paste0(stem, ".png"),
    plot = plot,
    width = width,
    height = height,
    dpi = dpi
  )
  ggplot2::ggsave(
    filename = paste0(stem, ".pdf"),
    plot = plot,
    width = width,
    height = height
  )
  invisible(stem)
}

render_estout_table <- function(
  output,
  column_labels,
  estimates,
  standard_errors,
  stats_rows,
  mgroups = NULL,
  tablenote = "\\tablenote"
) {
  n_columns <- length(column_labels)
  column_spec <- paste(c("l", rep("c", n_columns)), collapse = " ")

  lines <- c(
    "\\setlength{\\linewidth}{.1cm} \\begin{center}",
    sprintf("\\newcommand{\\contents}{\\begin{tabular}{%s}", column_spec),
    "\\hline\\hline"
  )

  if (!is.null(mgroups)) {
    top_row <- paste(
      c("", vapply(mgroups, function(group) {
        sprintf("\\multicolumn{%d}{c}{%s}", group$span, group$label)
      }, character(1))),
      collapse = " & "
    )
    rule_parts <- character()
    position <- 2
    for (group in mgroups) {
      rule_parts <- c(rule_parts, sprintf("\\cmidrule(lr){%d-%d}", position, position + group$span - 1))
      position <- position + group$span
    }
    lines <- c(lines, paste0(top_row, " \\\\"), paste(rule_parts, collapse = " "))
  }

  lines <- c(
    lines,
    paste(c("", column_labels), collapse = " & "),
    "\\\\",
    "\\hline",
    paste(c("New road", estimates), collapse = " & "),
    "\\\\",
    paste(c("", paste0("(", standard_errors, ")")), collapse = " & "),
    "\\\\",
    "\\hline"
  )

  for (row in stats_rows) {
    lines <- c(lines, paste(c(row$label, row$values), collapse = " & "), "\\\\")
  }

  lines <- c(
    lines,
    "\\hline",
    sprintf("\\multicolumn{%d}{p{\\linewidth}}{\\footnotesize %s}", n_columns + 1, tablenote),
    "\\\\",
    "\\end{tabular} }",
    "\\setbox0=\\hbox{\\contents}",
    "\\setlength{\\linewidth}{\\wd0-2\\tabcolsep-.25em} \\contents \\end{center}"
  )

  writeLines(lines, con = output, useBytes = TRUE)
  invisible(output)
}
