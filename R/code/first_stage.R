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

build_first_stage_fit <- function(data) {
  if (nrow(data) < 3) {
    return(data.frame())
  }

  fit <- stats::lm(r2012 ~ v_pop, data = data)
  grid <- data.frame(
    v_pop = seq(min(data$v_pop), max(data$v_pop), length.out = 200)
  )
  cbind(grid, predict_with_ci(fit, grid))
}

run_first_stage <- function(ctx = get_pmgsy_context()) {
  data <- read_pmgsy_working_aer()
  results_path <- file.path(ctx$config$pmgsytmp, "fs_by_band_data.csv")
  summary_path <- file.path(ctx$config$pmgsytmp, "first_stage_by_band_r.csv")
  table_path <- file.path(ctx$config$out, "fs_by_band.tex")
  plot_stem <- file.path(ctx$config$out, "bin_r2012_leftright_bandik_nocontrols_ci")
  plot_bins_path <- file.path(ctx$config$pmgsytmp, "bin_r2012_leftright_bandik_nocontrols_ci_bins.csv")

  if (file.exists(results_path)) {
    unlink(results_path)
  }

  summary_rows <- vector("list", length(ctx$rdbands))

  for (index in seq_along(ctx$rdbands)) {
    band <- ctx$rdbands[[index]]
    weight_var <- paste0("kernel_", ctx$kernel, "_", band)
    sample <- data[
      state_sample_mask(data, ctx) &
        rd_band_mask(data, band) &
        no_road_mask(data) &
        nobad_mask(data),
      ,
      drop = FALSE
    ]

    model <- fit_weighted_lm(
      data = sample,
      outcome = "r2012",
      rhs_terms = c("t", "left", "right", ctx$controls, "factor(vhg_dist_id)"),
      weight_var = weight_var
    )
    stats <- extract_model_term(model, "t")
    f_stat <- stats$statistic ^ 2

    store_est_tpl(
      using = results_path,
      name = paste0("t", band),
      estimate = stats$estimate,
      std_error = stats$std_error,
      p_value = stats$p_value,
      n = stats$n,
      r2 = stats$r2,
      all = TRUE
    )
    store_val_tpl(
      using = results_path,
      name = paste0("t", band, "_f"),
      value = f_stat,
      format = "%7.1f"
    )

    summary_rows[[index]] <- data.frame(
      band = band,
      estimate = stats$estimate,
      std_error = stats$std_error,
      p_value = stats$p_value,
      f_stat = f_stat,
      n = stats$n,
      r2 = stats$r2
    )
  }

  summary_data <- do.call(rbind, summary_rows)
  utils::write.csv(summary_data, summary_path, row.names = FALSE)

  table_from_tpl(
    template = file.path(ctx$config$table_templates, "fs_by_band_tpl.tex"),
    replacement = results_path,
    output = table_path,
    drop_stars = TRUE
  )

  plot_sample <- data[
    mainsample_mask(data) &
      in_range(data$v_pop, -ctx$ik_band, ctx$ik_band) &
      !is.na(data$r2012),
    c("bins20", "v_pop", "r2012"),
    drop = FALSE
  ]
  bins <- aggregate(
    cbind(v_pop, r2012) ~ bins20,
    data = plot_sample,
    FUN = mean
  )
  bins <- bins[order(bins$bins20), ]
  utils::write.csv(bins, plot_bins_path, row.names = FALSE)

  left_fit <- build_first_stage_fit(plot_sample[plot_sample$v_pop < 0, c("v_pop", "r2012"), drop = FALSE])
  right_fit <- build_first_stage_fit(plot_sample[plot_sample$v_pop > 0, c("v_pop", "r2012"), drop = FALSE])

  plot <- ggplot2::ggplot() +
    ggplot2::geom_ribbon(
      data = left_fit,
      ggplot2::aes(x = v_pop, ymin = lower, ymax = upper),
      fill = "grey85",
      alpha = 0.7
    ) +
    ggplot2::geom_ribbon(
      data = right_fit,
      ggplot2::aes(x = v_pop, ymin = lower, ymax = upper),
      fill = "grey85",
      alpha = 0.7
    ) +
    ggplot2::geom_line(
      data = left_fit,
      ggplot2::aes(x = v_pop, y = fit),
      linewidth = 0.7
    ) +
    ggplot2::geom_line(
      data = right_fit,
      ggplot2::aes(x = v_pop, y = fit),
      linewidth = 0.7
    ) +
    ggplot2::geom_point(
      data = bins,
      ggplot2::aes(x = v_pop, y = r2012),
      size = 1.7
    ) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "grey40") +
    ggplot2::labs(
      x = "Normalized population",
      y = "New road by 2012"
    ) +
    ggplot2::coord_cartesian(xlim = c(-ctx$ik_band, ctx$ik_band)) +
    ggplot2::theme_minimal(base_size = 11)

  save_plot_files(plot, plot_stem)

  invisible(
    list(
      summary = summary_data,
      table_path = table_path,
      plot_stem = plot_stem
    )
  )
}
