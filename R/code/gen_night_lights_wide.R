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

run_gen_night_lights_wide <- function() {
  if (!requireNamespace("haven", quietly = TRUE) || !requireNamespace("tidyr", quietly = TRUE)) {
    stop("Missing required R packages: haven and tidyr", call. = FALSE)
  }

  input_path <- require_data_file(
    file.path(pmgsy_config$night_lights, "village_poly_nl_annual.dta")
  )
  output_dta <- file.path(pmgsy_config$pmgsytmp, "pc11_poly_nl_wide_pc01.dta")
  output_csv <- file.path(pmgsy_config$pmgsytmp, "pc11_poly_nl_wide_pc01.csv")

  data <- as.data.frame(haven::read_dta(input_path))
  data$year <- as.integer(data$year)
  wide <- tidyr::pivot_wider(
    data = data,
    id_cols = c(
      pc01_state_id,
      pc01_village_id,
      pc11_state_id,
      pc11_district_id,
      pc11_subdistrict_id,
      pc11_village_id
    ),
    names_from = year,
    values_from = c(total_light, max_light, avg_light, num_cells),
    names_glue = "{.value}{year}"
  )

  haven::write_dta(wide, output_dta)
  utils::write.csv(wide, output_csv, row.names = FALSE)

  invisible(
    list(
      n_rows = nrow(wide),
      output_dta = output_dta,
      output_csv = output_csv
    )
  )
}
