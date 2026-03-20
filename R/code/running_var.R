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

run_running_var <- function(ctx = get_pmgsy_context()) {
  data <- read_pmgsy_working_aer()
  hist_stem <- file.path(ctx$config$out, "hist_pc01pop")
  density_stem <- file.path(ctx$config$out, "mccrary_leftright_pooled")
  density_path <- file.path(ctx$config$pmgsytmp, "mccrary_leftright_pooled_density.csv")
  note_path <- file.path(ctx$config$out, "mccrary_leftright_pooled_note.txt")

  histogram_data <- data[
    !is.na(data$pc01_pca_tot_p) & data$pc01_pca_tot_p < 1500,
    "pc01_pca_tot_p",
    drop = FALSE
  ]

  histogram_plot <- ggplot2::ggplot(
    histogram_data,
    ggplot2::aes(x = pc01_pca_tot_p)
  ) +
    ggplot2::geom_histogram(
      binwidth = 25,
      boundary = 0,
      fill = "grey75",
      color = "white"
    ) +
    ggplot2::geom_vline(
      xintercept = c(500, 1000),
      color = "grey40"
    ) +
    ggplot2::labs(
      title = "Histogram of Village Population",
      subtitle = "2001 Population Census Data",
      x = "Population",
      y = "Frequency"
    ) +
    ggplot2::theme_minimal(base_size = 11)

  save_plot_files(histogram_plot, hist_stem)

  pooled_sample <- data[
    state_sample_mask(data, ctx) &
      (in_range(data$pc01_pca_tot_p, 400, 599) | in_range(data$pc01_pca_tot_p, 900, 1099)) &
      no_road_mask(data) &
      nobad_mask(data) &
      !is.na(data$v_pop),
    "v_pop",
    drop = FALSE
  ]
  if (requireNamespace("rddensity", quietly = TRUE)) {
    density_fit <- rddensity::rddensity(pooled_sample$v_pop, c = 0)
    density_plot <- rddensity::rdplotdensity(
      density_fit,
      pooled_sample$v_pop,
      noPlot = TRUE,
      hist = FALSE,
      title = "",
      xlabel = "Normalized Population",
      ylabel = "Estimated density",
      legendTitle = NULL
    )$Estplot +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(legend.position = "top")

    density_data <- data.frame(
      side = c("left", "right", "difference"),
      density = c(
        density_fit$hat$left,
        density_fit$hat$right,
        density_fit$hat$diff
      ),
      bandwidth = c(
        density_fit$h$left,
        density_fit$h$right,
        NA_real_
      ),
      test_statistic = c(NA_real_, NA_real_, density_fit$test$t_jk),
      p_value = c(NA_real_, NA_real_, density_fit$test$p_jk),
      sample_n = c(density_fit$N$left, density_fit$N$right, density_fit$N$full)
    )
    utils::write.csv(density_data, density_path, row.names = FALSE)
    ggplot2::ggsave(
      filename = paste0(density_stem, ".png"),
      plot = density_plot,
      width = 7,
      height = 5,
      dpi = 300
    )
    unlink(paste0(density_stem, ".pdf"))

    writeLines(
      c(
        "This file records the formal R density-discontinuity replacement for the old proxy plot.",
        sprintf("Estimator: rddensity::rddensity with jackknife test p-value %.3f.", density_fit$test$p_jk),
        sprintf("Estimated cutoff densities: left %.6f, right %.6f.", density_fit$hat$left, density_fit$hat$right),
        sprintf("Bandwidths: left %.3f, right %.3f.", density_fit$h$left, density_fit$h$right),
        sprintf("Sample sizes: left %s, right %s.", density_fit$N$left, density_fit$N$right)
      ),
      con = note_path
    )
  } else {
    left_density <- stats::density(
      pooled_sample$v_pop[pooled_sample$v_pop < 0],
      bw = 1,
      n = 512,
      from = min(pooled_sample$v_pop, na.rm = TRUE),
      to = 0
    )
    right_density <- stats::density(
      pooled_sample$v_pop[pooled_sample$v_pop > 0],
      bw = 1,
      n = 512,
      from = 0,
      to = max(pooled_sample$v_pop, na.rm = TRUE)
    )

    density_data <- rbind(
      data.frame(v_pop = left_density$x, density = left_density$y, side = "Below threshold"),
      data.frame(v_pop = right_density$x, density = right_density$y, side = "Above threshold")
    )
    utils::write.csv(density_data, density_path, row.names = FALSE)

    density_plot <- ggplot2::ggplot(
      density_data,
      ggplot2::aes(x = v_pop, y = density, color = side)
    ) +
      ggplot2::geom_line(linewidth = 0.8) +
      ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "grey40") +
      ggplot2::labs(
        x = "Normalized Population",
        y = "Density",
        color = NULL
      ) +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(legend.position = "top")

    save_plot_files(density_plot, density_stem)

    writeLines(
      c(
        "This file is an R-side proxy for the original McCrary density figure.",
        "The formal Stata command dc_density is not yet ported and no R McCrary package is installed locally.",
        "Current output uses one-sided kernel densities with bandwidth 1 on the original analysis sample."
      ),
      con = note_path
    )
  }

  invisible(
    list(
      histogram_stem = hist_stem,
      density_stem = density_stem
    )
  )
}
