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

run_family_index_altspecs <- function(ctx = get_pmgsy_context()) {
  data <- read_pmgsy_working_aer()
  results_path <- file.path(ctx$config$pmgsytmp, "family_index_altspecs_data.csv")
  summary_path <- file.path(ctx$config$pmgsytmp, "family_index_altspecs_r.csv")
  table_path <- file.path(ctx$config$out, "family_index_altspecs.tex")
  if (file.exists(results_path)) unlink(results_path)

  summary_rows <- list()

  for (family in c("transport", "occupation", "firms", "agriculture", "consumption")) {
    for (band in c(60, 80, 100)) {
      for (kernel in c("tri", "rec")) {
        sample <- data[
          state_sample_mask(data, ctx) &
            no_road_mask(data) &
            nobad_mask(data) &
            rd_band_mask(data, band),
          ,
          drop = FALSE
        ]
        prepared <- prepare_fast_iv(
          data = sample,
          outcome = paste0(family, "_index_andrsn"),
          endogenous = "r2012",
          instrument = "t",
          rhs_terms = c("left", "right", ctx$controls, "factor(vhg_dist_id)"),
          weight_var = paste0("kernel_", kernel, "_", band)
        )
        fit <- fit_fast_iv(prepared)
        stats <- extract_fast_iv_term(fit, "r2012")
        name <- paste(family, kernel, band, sep = "_")
        store_est_tpl(
          using = results_path,
          name = name,
          estimate = stats$estimate,
          std_error = stats$std_error,
          p_value = stats$p_value,
          n = stats$n,
          r2 = stats$r2,
          all = TRUE
        )
        summary_rows[[length(summary_rows) + 1L]] <- data.frame(
          outcome = paste0(family, "_index_andrsn"),
          kernel = kernel,
          band = band,
          estimate = stats$estimate,
          std_error = stats$std_error,
          p_value = stats$p_value,
          n = stats$n,
          r2 = stats$r2,
          stringsAsFactors = FALSE
        )
      }
    }
  }

  summary_data <- do.call(rbind, summary_rows)
  utils::write.csv(summary_data, summary_path, row.names = FALSE)
  table_from_tpl(file.path(ctx$config$table_templates, "family_index_altspecs_tpl.tex"), results_path, table_path, drop_stars = TRUE)
  invisible(list(summary = summary_data, table_path = table_path))
}
