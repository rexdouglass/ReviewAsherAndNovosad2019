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

family_binscatter_title <- function(family) {
  switch(
    family,
    occupation = "Ag occupation index",
    agriculture = "Ag production index",
    paste0(tools::toTitleCase(family), " index")
  )
}

build_family_plot <- function(bins, fits, title_text) {
  ggplot2::ggplot() +
    ggplot2::geom_ribbon(
      data = fits,
      ggplot2::aes(x = v_pop, ymin = lower, ymax = upper, group = side),
      fill = "grey85",
      alpha = 0.7,
      inherit.aes = FALSE
    ) +
    ggplot2::geom_line(
      data = fits,
      ggplot2::aes(x = v_pop, y = fit, group = side),
      linewidth = 0.7,
      inherit.aes = FALSE
    ) +
    ggplot2::geom_point(
      data = bins,
      ggplot2::aes(x = v_pop, y = outcome),
      size = 1.5,
      inherit.aes = FALSE
    ) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "grey40") +
    ggplot2::labs(
      title = title_text,
      x = "Normalized population",
      y = title_text
    ) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(size = 10),
      panel.grid.minor = ggplot2::element_blank()
    )
}

run_family_binscatter <- function(ctx = get_pmgsy_context()) {
  data <- read_pmgsy_working_aer_mainsample()
  rhs_terms <- c(ctx$controls, "factor(vhg_dist_id)")
  families <- c("transport", "occupation", "firms", "agriculture", "consumption")
  bins_list <- list()
  fits_list <- list()

  for (family in families) {
    residual_data <- prepare_residualized_series(
      data = data,
      outcome = paste0(family, "_index_andrsn"),
      rhs_terms = rhs_terms,
      subset_mask = mainsample_mask(data)
    )
    panel_data <- build_rd_plot_data(
      data = residual_data,
      outcome_var = "residual",
      bandwidth = ctx$ik_band
    )
    panel_label <- family_binscatter_title(family)
    bins <- panel_data$bins
    bins$panel <- family
    bins$panel_label <- panel_label
    fits <- rbind(
      transform(panel_data$left_fit, side = "left"),
      transform(panel_data$right_fit, side = "right")
    )
    fits$panel <- family
    fits$panel_label <- panel_label

    bins_list[[family]] <- bins
    fits_list[[family]] <- fits

    plot <- build_family_plot(
      bins = bins,
      fits = fits,
      title_text = panel_label
    )
    save_plot_files(
      plot,
      file.path(ctx$config$out, paste0("bin_", family, "_controls")),
      width = 4,
      height = 3
    )
  }

  combined_bins <- do.call(rbind, bins_list)
  combined_fits <- do.call(rbind, fits_list)
  combined_bins$panel_label <- factor(
    combined_bins$panel_label,
    levels = vapply(bins_list, function(x) x$panel_label[[1]], character(1))
  )
  combined_fits$panel_label <- factor(
    combined_fits$panel_label,
    levels = levels(combined_bins$panel_label)
  )

  combined_plot <- ggplot2::ggplot() +
    ggplot2::geom_ribbon(
      data = combined_fits,
      ggplot2::aes(x = v_pop, ymin = lower, ymax = upper, group = side),
      fill = "grey85",
      alpha = 0.7,
      inherit.aes = FALSE
    ) +
    ggplot2::geom_line(
      data = combined_fits,
      ggplot2::aes(x = v_pop, y = fit, group = side),
      linewidth = 0.7,
      inherit.aes = FALSE
    ) +
    ggplot2::geom_point(
      data = combined_bins,
      ggplot2::aes(x = v_pop, y = outcome),
      size = 1.2,
      inherit.aes = FALSE
    ) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "grey40") +
    ggplot2::facet_wrap(~panel_label, nrow = 1, scales = "fixed") +
    ggplot2::labs(
      x = "Normalized population",
      y = "Residualized index"
    ) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      strip.text = ggplot2::element_text(size = 9),
      panel.grid.minor = ggplot2::element_blank()
    )

  save_plot_files(
    combined_plot,
    file.path(ctx$config$out, "bin_family_indices_controls"),
    width = 15,
    height = 3.5
  )

  invisible(
    list(
      combined_plot = file.path(ctx$config$out, "bin_family_indices_controls"),
      panels = families
    )
  )
}
