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

run_roads_by_year <- function(ctx = get_pmgsy_context()) {
  if (!requireNamespace("writexl", quietly = TRUE)) {
    stop("Package writexl is required for roads_by_year.R", call. = FALSE)
  }

  data <- haven::read_dta(file.path(ctx$config$pmgsy_raw, "comp_roads_DVW2.dta"))
  data$year <- as.integer(format(data$dvw2_date_completion, "%Y"))
  data <- data[!is.na(data$year) & data$year >= 2000 & data$year <= 2014, , drop = FALSE]

  summary_data <- aggregate(list(roads_completed = rep(1L, nrow(data))), by = list(year = data$year), FUN = sum)
  summary_data <- summary_data[order(summary_data$year), , drop = FALSE]

  csv_path <- file.path(ctx$config$out, "road_comp_by_year.csv")
  xlsx_path <- file.path(ctx$config$out, "road_comp_by_year.xlsx")
  utils::write.csv(summary_data, csv_path, row.names = FALSE)
  writexl::write_xlsx(summary_data, xlsx_path)

  invisible(list(summary = summary_data, csv_path = csv_path, xlsx_path = xlsx_path))
}
