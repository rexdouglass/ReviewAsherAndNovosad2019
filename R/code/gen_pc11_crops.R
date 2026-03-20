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

compute_any_match <- function(data, columns, values) {
  matrix <- sapply(columns, function(column) !is.na(data[[column]]) & data[[column]] %in% values)
  if (is.null(dim(matrix))) {
    return(as.logical(matrix))
  }
  rowSums(matrix) > 0
}

run_gen_pc11_crops <- function() {
  if (!requireNamespace("haven", quietly = TRUE)) {
    stop("Missing required R package: haven", call. = FALSE)
  }

  required_inputs <- c(
    pc11_vd_ag_comm_key = file.path(pmgsy_config$pc11_ag, "pc11_vd_ag_comm_key.dta"),
    shrug_pc11r_key = file.path(pmgsy_config$shrug_keys, "shrug_pc11r_key.dta")
  )
  report <- write_dependency_report(
    name = "gen_pc11_crops",
    required_inputs = required_inputs,
    expected_outputs = c(
      file.path(pmgsy_config$pmgsytmp, "pc11_crops_shrid.dta"),
      file.path(pmgsy_config$pmgsytmp, "pc11_crops_shrid.csv")
    ),
    notes = c(
      "Uses shipped village crop categories plus external SHRUG PC11 village keys.",
      "Output is written to intermediate/tmp rather than vendor/data."
    )
  )
  if (length(report$missing)) {
    stop("Missing required inputs for gen_pc11_crops. See: ", report$path, call. = FALSE)
  }

  data <- as.data.frame(read_dta_robust(required_inputs[["pc11_vd_ag_comm_key"]]))
  key <- as.data.frame(read_dta_robust(required_inputs[["shrug_pc11r_key"]]))

  data <- data[
    !(is.na(data$crop1) & is.na(data$crop2) & is.na(data$crop3)),
    ,
    drop = FALSE
  ]
  data$any_noncalorie <- compute_any_match(data, c("cat1", "cat2", "cat3"), c("non-foodgrain", "spices"))
  data$any_perish <- compute_any_match(data, c("sub_cat1", "sub_cat2", "sub_cat3"), c("fruitvegetable", "meatdairy"))
  data$any_noncerpul <- compute_any_match(data, c("cat1", "cat2", "cat3"), c("non-foodgrain", "spices", "foodgrain"))
  data$num_crop <- rowSums(!is.na(data[c("crop1", "crop2", "crop3")]))

  merged <- merge(
    data,
    key,
    by = c("pc11_state_id", "pc11_district_id", "pc11_subdistrict_id", "pc11_village_id")
  )
  keep_columns <- grep("^(shrid|only|any_|num_crop$)", names(merged), value = TRUE)
  merged <- merged[keep_columns]
  merged <- merged[!duplicated(merged$shrid), , drop = FALSE]

  output_dta <- file.path(pmgsy_config$pmgsytmp, "pc11_crops_shrid.dta")
  output_csv <- file.path(pmgsy_config$pmgsytmp, "pc11_crops_shrid.csv")
  haven::write_dta(merged, output_dta)
  utils::write.csv(merged, output_csv, row.names = FALSE)

  invisible(
    list(
      n_rows = nrow(merged),
      output_dta = output_dta,
      output_csv = output_csv
    )
  )
}
