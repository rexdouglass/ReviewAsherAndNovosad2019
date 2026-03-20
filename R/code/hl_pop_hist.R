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
if (!exists("read_pmgsy_2015", mode = "function")) source(file.path(pmgsy_config$r_code, "pmgsy_include.R"), chdir = FALSE)

run_hl_pop_hist <- function(ctx = get_pmgsy_context()) {
  data <- read_pmgsy_2015()
  plot_stem <- file.path(ctx$config$out, "hl_pop_hist")
  plot <- ggplot2::ggplot(
    data[!is.na(data$hl2_hab_pop) & data$hl2_hab_pop < 2000, , drop = FALSE],
    ggplot2::aes(x = hl2_hab_pop)
  ) +
    ggplot2::geom_histogram(binwidth = 25, boundary = 0, fill = "grey75", color = "white") +
    ggplot2::geom_vline(xintercept = c(500, 1000), color = "grey40") +
    ggplot2::labs(x = "Population", y = "Frequency") +
    ggplot2::theme_minimal(base_size = 11)
  save_plot_files(plot, plot_stem, width = 7, height = 5)
  invisible(list(plot_stem = plot_stem))
}
