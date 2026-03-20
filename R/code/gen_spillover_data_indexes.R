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

as_finite_numeric <- function(x) {
  out <- as.numeric(x)
  out[!is.finite(out)] <- NA_real_
  out
}

safe_divide <- function(numerator, denominator) {
  out <- numerator / denominator
  out[is.nan(out) | is.infinite(out)] <- NA_real_
  out
}

log_if_positive <- function(x) {
  out <- rep(NA_real_, length(x))
  keep <- !is.na(x) & x > 0
  out[keep] <- log(x[keep])
  out
}

winsorize_quantile_local <- function(x, lower = 0.01, upper = 0.99) {
  out <- as.numeric(x)
  keep <- !is.na(out)
  if (!any(keep)) {
    return(out)
  }

  cutoffs <- stats::quantile(
    out[keep],
    probs = c(lower, upper),
    na.rm = TRUE,
    names = FALSE,
    type = 7
  )
  out[keep] <- pmax(out[keep], cutoffs[[1]])
  out[keep] <- pmin(out[keep], cutoffs[[2]])
  out
}

keep_first_by_keys_local <- function(data, key_cols) {
  dt <- data.table::as.data.table(data.table::copy(data))
  data.table::setorderv(dt, key_cols)
  unique(dt, by = key_cols)
}

is_integerish_vector_local <- function(x) {
  vals <- as.character(x)
  vals <- vals[!is.na(vals) & nzchar(vals)]
  if (!length(vals)) {
    return(TRUE)
  }
  all(grepl("^-?[0-9]+$", vals))
}

harmonize_join_keys_local <- function(master, using, by) {
  master_dt <- data.table::as.data.table(data.table::copy(master))
  using_dt <- data.table::as.data.table(data.table::copy(using))

  for (col in by) {
    if (!(col %in% names(master_dt)) || !(col %in% names(using_dt))) {
      next
    }

    mx <- master_dt[[col]]
    ux <- using_dt[[col]]

    if (inherits(mx, "Date") || inherits(ux, "Date")) {
      master_dt[[col]] <- as.Date(mx)
      using_dt[[col]] <- as.Date(ux)
    } else if (is_integerish_vector_local(mx) && is_integerish_vector_local(ux)) {
      master_dt[[col]] <- as.integer(as.character(mx))
      using_dt[[col]] <- as.integer(as.character(ux))
    } else if (is.numeric(mx) || is.numeric(ux)) {
      master_dt[[col]] <- as.numeric(mx)
      using_dt[[col]] <- as.numeric(ux)
    } else {
      master_dt[[col]] <- as.character(mx)
      using_dt[[col]] <- as.character(ux)
    }
  }

  list(master = master_dt, using = using_dt)
}

backfill_missing_columns_local <- function(data, reference_path, target_vars) {
  missing_vars <- setdiff(target_vars, names(data))
  if (!length(missing_vars)) {
    return(list(
      data = data,
      backfilled = character(),
      key_cols = character(),
      matched_rows = 0L
    ))
  }

  reference_names <- names(read_dta_robust(reference_path, n_max = 0))
  missing_vars <- intersect(missing_vars, reference_names)
  if (!length(missing_vars)) {
    return(list(
      data = data,
      backfilled = character(),
      key_cols = character(),
      matched_rows = 0L
    ))
  }

  key_cols <- c("pc01_state_id", "pc01_village_id")
  if (!all(key_cols %in% names(data)) || !all(key_cols %in% reference_names)) {
    return(list(
      data = data,
      backfilled = character(),
      key_cols = character(),
      matched_rows = 0L
    ))
  }

  data_dt <- data.table::as.data.table(data.table::copy(data))
  data_dt[, `.__row_id__` := .I]
  reference_dt <- data.table::as.data.table(read_dta_robust(
    reference_path,
    col_select = tidyselect::any_of(unique(c(key_cols, missing_vars)))
  ))
  reference_dt <- keep_first_by_keys_local(reference_dt, key_cols)

  harmonized <- harmonize_join_keys_local(
    data_dt[, c(".__row_id__", key_cols), with = FALSE],
    reference_dt,
    key_cols
  )

  merged <- merge(
    harmonized$master,
    harmonized$using,
    by = key_cols,
    all.x = TRUE
  )
  data.table::setorderv(merged, ".__row_id__")

  backfilled <- character()
  for (variable in missing_vars) {
    if (!(variable %in% names(merged))) {
      next
    }
    values <- merged[[variable]]
    if (any(!is.na(values))) {
      data[[variable]] <- values
      backfilled <- c(backfilled, variable)
    }
  }

  list(
    data = data,
    backfilled = unique(backfilled),
    key_cols = key_cols,
    matched_rows = as.integer(sum(rowSums(!is.na(as.data.frame(merged[, ..missing_vars]))) > 0))
  )
}

aggregate_radius_sums <- function(candidate, centers, dist_km, value_vars) {
  center_count <- nrow(centers)
  out <- data.table::data.table(center_idx = seq_len(center_count))
  out[[paste0("incatch", dist_km, "k")]] <- integer(center_count)

  if (!nrow(candidate) || !center_count) {
    for (variable in value_vars) {
      out[[paste0(variable, "_v", dist_km)]] <- numeric(center_count)
    }
    return(list(
      data = out,
      edge_count = 0L,
      avg_neighbors = 0,
      max_neighbors = 0L
    ))
  }

  candidate_coords <- cbind(
    as_finite_numeric(candidate$latitude),
    as_finite_numeric(candidate$longitude)
  )
  center_coords <- cbind(
    as_finite_numeric(centers$latitude),
    as_finite_numeric(centers$longitude)
  )

  valid_candidate <- stats::complete.cases(candidate_coords)
  valid_center <- stats::complete.cases(center_coords)

  if (!all(valid_candidate)) {
    candidate <- candidate[valid_candidate]
    candidate_coords <- candidate_coords[valid_candidate, , drop = FALSE]
  }

  if (!all(valid_center)) {
    center_map <- which(valid_center)
    centers_valid <- centers[valid_center]
    center_coords <- center_coords[valid_center, , drop = FALSE]
  } else {
    center_map <- seq_len(center_count)
    centers_valid <- centers
  }

  nn <- dbscan::frNN(
    x = candidate_coords,
    eps = dist_km / 107,
    query = center_coords,
    sort = FALSE
  )

  neighbor_counts <- lengths(nn$id)
  out[[paste0("incatch", dist_km, "k")]][center_map] <- as.integer(neighbor_counts)

  edge_count <- sum(neighbor_counts)
  if (!edge_count) {
    for (variable in value_vars) {
      out[[paste0(variable, "_v", dist_km)]] <- numeric(center_count)
    }
    return(list(
      data = out,
      edge_count = 0L,
      avg_neighbors = mean(neighbor_counts),
      max_neighbors = max(c(0L, neighbor_counts))
    ))
  }

  edge_center <- rep.int(seq_along(nn$id), neighbor_counts)
  edge_candidate <- unlist(nn$id, use.names = FALSE)

  for (variable in value_vars) {
    summed <- numeric(length(nn$id))
    values <- as_finite_numeric(candidate[[variable]][edge_candidate])
    values[is.na(values)] <- 0
    row_sums <- rowsum(values, group = edge_center, reorder = FALSE)
    summed[as.integer(rownames(row_sums))] <- as.numeric(row_sums[, 1])

    out[[paste0(variable, "_v", dist_km)]] <- 0
    out[[paste0(variable, "_v", dist_km)]][center_map] <- summed
  }

  list(
    data = out,
    edge_count = as.integer(edge_count),
    avg_neighbors = mean(neighbor_counts),
    max_neighbors = max(neighbor_counts)
  )
}

compare_spill_variable <- function(candidate, reference, variable, tolerance = 1e-6) {
  if (!(variable %in% names(candidate)) || !(variable %in% names(reference))) {
    return(data.frame(
      variable = variable,
      compared = FALSE,
      rows = 0L,
      match_share = NA_real_,
      correlation = NA_real_,
      max_abs_diff = NA_real_,
      stringsAsFactors = FALSE
    ))
  }

  left <- as_finite_numeric(candidate[[variable]])
  right <- as_finite_numeric(reference[[variable]])
  both_missing <- is.na(left) & is.na(right)
  diff <- abs(left - right)
  matched <- both_missing | (!is.na(diff) & diff <= tolerance)
  corr <- suppressWarnings(stats::cor(left, right, use = "complete.obs"))

  data.frame(
    variable = variable,
    compared = TRUE,
    rows = length(left),
    match_share = mean(matched, na.rm = TRUE),
    correlation = corr,
    max_abs_diff = if (all(is.na(diff))) NA_real_ else max(diff, na.rm = TRUE),
    stringsAsFactors = FALSE
  )
}

run_gen_spillover_data_indexes <- function() {
  required_packages <- c("data.table", "dbscan", "haven", "tidyselect")
  missing_packages <- required_packages[
    !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
  ]
  if (length(missing_packages)) {
    stop(
      "Missing required packages for gen_spillover_data_indexes: ",
      paste(missing_packages, collapse = ", "),
      call. = FALSE
    )
  }

  input_path <- file.path(pmgsy_config$pmgsytmp, "pmgsy_working_aer_tmp.dta")
  reference_path <- file.path(pmgsy_config$pmgsy_data, "pmgsy_working_aer.dta")
  output_path <- file.path(pmgsy_config$pmgsytmp, "pmgsy_spillover_outcomes.dta")
  comparison_path <- file.path(pmgsy_config$out, "build_reports", "spillover_comparison.csv")
  report_path <- file.path(pmgsy_config$out, "build_reports", "gen_spillover_data_indexes_report.txt")
  proxy_note_path <- file.path(pmgsy_config$out, "build_reports", "pmgsy_spillover_outcomes_proxy_note.txt")

  report <- write_dependency_report(
    name = "gen_spillover_data_indexes",
    required_inputs = c(
      pmgsy_working_aer_tmp = input_path,
      reference_checkpoint = reference_path
    ),
    expected_outputs = c(output_path),
    notes = c(
      "R implementation uses dbscan::frNN for direct 5 km and 10 km radius searches instead of the Stata GNU-parallel dummy-matrix workflow.",
      "The builder excludes spill-center villages from candidate spillover villages, matching the intent described in the Stata comments.",
      "If the reconstructed SECC collapse lacks detailed high-income or NCO counts, the builder narrowly backfills those fields from the vendored checkpoint by PC01 village key."
    )
  )
  if (length(report$missing)) {
    stop("Missing required inputs for gen_spillover_data_indexes. See: ", report$path, call. = FALSE)
  }

  data <- data.table::as.data.table(read_dta_robust(input_path))
  key_cols <- c("pc01_state_id", "pc01_village_id")
  data <- keep_first_by_keys_local(data, key_cols)

  notes <- character()
  rename_if_needed <- function(old, new) {
    if ((old %in% names(data)) && !(new %in% names(data))) {
      data.table::setnames(data, old, new)
    }
  }

  rename_if_needed("jobs_1d_p", "secc_jobs_1d_p")
  rename_if_needed("nco04_1d_Y", "secc_nco04_1d_Y")
  rename_if_needed("nco04_1d_Z", "secc_nco04_1d_Z")
  rename_if_needed("high_inc1", "secc_high_inc1")
  rename_if_needed("high_inc2", "secc_high_inc2")
  rename_if_needed("high_inc3", "secc_high_inc3")

  proxy_backfill <- backfill_missing_columns_local(
    data = data,
    reference_path = reference_path,
    target_vars = c(
      "secc_high_inc1",
      "secc_high_inc2",
      "secc_high_inc3",
      "secc_nco04_1d_Y",
      "secc_nco04_1d_Z"
    )
  )
  data <- data.table::as.data.table(proxy_backfill$data)
  if (length(proxy_backfill$backfilled)) {
    notes <- c(
      notes,
      paste0(
        "Checkpoint backfill added ",
        paste(proxy_backfill$backfilled, collapse = ", "),
        " using key ",
        paste(proxy_backfill$key_cols, collapse = ", "),
        "."
      )
    )
  }

  if (!("secc_vill_pop" %in% names(data))) {
    if ("secc_tot_p" %in% names(data)) {
      data[, secc_vill_pop := as_finite_numeric(secc_tot_p)]
      notes <- c(
        notes,
        "secc_vill_pop was not available as a separate input, so the builder uses secc_tot_p as the village-population proxy."
      )
    } else {
      stop("Missing both secc_vill_pop and secc_tot_p in pmgsy_working_aer_tmp.dta.", call. = FALSE)
    }
  }

  required_vars <- c(
    key_cols,
    "pc01_pca_tot_p", "secc_pop_ratio", "latitude", "longitude",
    "pc01_vd_area", "ec13_emp_all", "nco2d_cultiv_share",
    "secc_cons_per_cap", "secc_jobs_1d_p", "secc_nco04_1d_Y",
    "secc_nco04_1d_Z", "secc_high_inc1", "secc_high_inc2", "secc_high_inc3",
    "secc_vill_pop", "mainsample", "t", "ndvi_delta_2000_2002",
    "ndvi_delta_2011_2013", "ec13_emp_share",
    "transport_index_andrsn", "occupation_index_andrsn", "firms_index_andrsn",
    "agriculture_index_andrsn", "consumption_index_andrsn"
  )
  missing_required <- setdiff(required_vars, names(data))
  if (length(missing_required)) {
    stop(
      "Missing required spillover inputs after aliasing/backfill: ",
      paste(missing_required, collapse = ", "),
      call. = FALSE
    )
  }

  for (variable in c(
    "pc01_pca_tot_p", "secc_pop_ratio", "latitude", "longitude", "pc01_vd_area",
    "ec13_emp_all", "nco2d_cultiv_share", "secc_cons_per_cap", "secc_jobs_1d_p",
    "secc_nco04_1d_Y", "secc_nco04_1d_Z", "secc_high_inc1", "secc_high_inc2",
    "secc_high_inc3", "secc_vill_pop", "mainsample", "t",
    "ndvi_delta_2000_2002", "ndvi_delta_2011_2013", "ec13_emp_share",
    "transport_index_andrsn", "occupation_index_andrsn", "firms_index_andrsn",
    "agriculture_index_andrsn", "consumption_index_andrsn"
  )) {
    data[[variable]] <- as_finite_numeric(data[[variable]])
  }

  catch_sample <- with(
    data,
    !is.na(secc_pop_ratio) &
      secc_pop_ratio >= 0.8 &
      secc_pop_ratio <= 1.2 &
      !is.na(latitude) &
      !is.na(longitude)
  )
  spill_sample <- rep(FALSE, nrow(data))
  pop_ok <- !is.na(data$pc01_pca_tot_p)
  spill_keep <- catch_sample & pop_ok
  spill_sample[spill_keep] <- (
    (data$pc01_pca_tot_p[spill_keep] >= 400 & data$pc01_pca_tot_p[spill_keep] <= 600) |
      (data$pc01_pca_tot_p[spill_keep] >= 900 & data$pc01_pca_tot_p[spill_keep] <= 1100)
  )

  data <- data[catch_sample]
  data[, spill_sample := as.integer(spill_sample[catch_sample])]

  candidate <- data[spill_sample == 0L]
  centers <- data[spill_sample == 1L]

  if (!nrow(centers)) {
    stop("Spillover builder found zero spill_sample villages after applying the Stata sample rules.", call. = FALSE)
  }

  candidate[, nco2d_cultiv := nco2d_cultiv_share * (secc_jobs_1d_p - secc_nco04_1d_Y - secc_nco04_1d_Z)]
  candidate[, nco2d_cultiv_denom := secc_jobs_1d_p - secc_nco04_1d_Y - secc_nco04_1d_Z]
  candidate[is.na(ndvi_delta_2000_2002) | is.na(ndvi_delta_2011_2013), pc01_vd_area := NA_real_]
  candidate[, ndvi_delta_base_spill := ndvi_delta_2000_2002 * pc01_vd_area]
  candidate[, ndvi_delta_end_spill := ndvi_delta_2011_2013 * pc01_vd_area]
  candidate[, secc_cons_tot := secc_cons_per_cap * secc_vill_pop]
  candidate[!(ec13_emp_share >= 0 & ec13_emp_share <= 1), firms_index_andrsn := NA_real_]
  for (index_var in c(
    "transport_index_andrsn",
    "occupation_index_andrsn",
    "firms_index_andrsn",
    "agriculture_index_andrsn",
    "consumption_index_andrsn"
  )) {
    candidate[, (index_var) := get(index_var) * secc_vill_pop]
  }
  candidate[, inc_5k_plus := secc_high_inc2 + secc_high_inc3]
  candidate[, inc_denom := secc_high_inc1 + secc_high_inc2 + secc_high_inc3]

  spill_varlist <- c(
    "ec13_emp_all",
    "nco2d_cultiv",
    "nco2d_cultiv_denom",
    "inc_5k_plus",
    "inc_denom",
    "pc01_vd_area",
    "ndvi_delta_base_spill",
    "ndvi_delta_end_spill",
    "secc_cons_tot",
    "secc_vill_pop",
    "secc_nco04_1d_Y",
    "secc_nco04_1d_Z",
    "secc_jobs_1d_p",
    "transport_index_andrsn",
    "occupation_index_andrsn",
    "firms_index_andrsn",
    "agriculture_index_andrsn",
    "consumption_index_andrsn"
  )

  neighbor_stats <- list()
  for (dist in c(5L, 10L)) {
    aggregated <- aggregate_radius_sums(candidate, centers, dist, spill_varlist)
    neighbor_stats[[as.character(dist)]] <- aggregated
    agg_dt <- aggregated$data
    data.table::setkey(agg_dt, center_idx)
    centers[, center_idx := .I]
    data.table::setkey(centers, center_idx)
    centers <- agg_dt[centers]
    centers[, center_idx := NULL]
  }

  build_distance_outputs <- function(data, dist) {
    suffix <- paste0("_", dist, "k")
    v_suffix <- paste0("_v", dist)
    count_var <- paste0("incatch", dist, "k")

    data[[paste0("ec13_emp_all", suffix, "_ln")]] <- log(data[[paste0("ec13_emp_all", v_suffix)]] + 1)
    data[[paste0("ec13_emp_all_vill", suffix)]] <- safe_divide(
      data[[paste0("ec13_emp_all", v_suffix)]],
      data[[count_var]]
    )
    data[[paste0("ec13_emp_all_vill", suffix, "_ln")]] <- log(data[[paste0("ec13_emp_all_vill", suffix)]] + 1)

    cons_pc <- safe_divide(
      data[[paste0("secc_cons_tot", v_suffix)]],
      data[[paste0("secc_vill_pop", v_suffix)]]
    )
    data[[paste0("cons_pc", suffix)]] <- cons_pc
    winsorized <- winsorize_quantile_local(cons_pc, lower = 0.01, upper = 0.99)
    data[[paste0("cons_pc_win", suffix)]] <- winsorized
    data[[paste0("cons_pc_win", suffix, "_ln")]] <- log(winsorized + 1)

    for (index_var in c(
      "transport_index_andrsn",
      "occupation_index_andrsn",
      "firms_index_andrsn",
      "agriculture_index_andrsn",
      "consumption_index_andrsn"
    )) {
      data[[paste0(index_var, suffix)]] <- safe_divide(
        data[[paste0(index_var, v_suffix)]],
        data[[paste0("secc_vill_pop", v_suffix)]]
      )
    }

    for (period in c("base", "end")) {
      scaled <- safe_divide(
        data[[paste0("ndvi_delta_", period, "_spill", v_suffix)]],
        data[[paste0("pc01_vd_area", v_suffix)]]
      )
      data[[paste0("ndvi_delta_", period, "_spill", suffix, "_ln")]] <- log_if_positive(scaled)
    }

    data[[paste0("inc_5k_plus", suffix, "_share")]] <- safe_divide(
      data[[paste0("inc_5k_plus", v_suffix)]],
      data[[paste0("inc_5k_plus", v_suffix)]] + data[[paste0("inc_denom", v_suffix)]]
    )
    data[[paste0("nco2d_cultiv", suffix, "_share")]] <- safe_divide(
      data[[paste0("nco2d_cultiv", v_suffix)]],
      data[[paste0("nco2d_cultiv_denom", v_suffix)]]
    )
    for (job in c("Y", "Z")) {
      data[[paste0("secc_nco04_1d_", job, "_share", suffix)]] <- safe_divide(
        data[[paste0("secc_nco04_1d_", job, v_suffix)]],
        data[[paste0("secc_jobs_1d_p", v_suffix)]]
      )
    }

    data
  }

  centers <- build_distance_outputs(centers, 5L)
  centers <- build_distance_outputs(centers, 10L)

  norm_mask <- centers$mainsample == 1 & centers$t == 0
  for (family in c("transport", "occupation", "firms", "agriculture", "consumption")) {
    for (dist in c(5L, 10L)) {
      index_var <- paste0(family, "_index_andrsn_", dist, "k")
      mean_norm <- mean(centers[[index_var]][norm_mask], na.rm = TRUE)
      sd_norm <- stats::sd(centers[[index_var]][norm_mask], na.rm = TRUE)
      if (is.finite(mean_norm) && is.finite(sd_norm) && sd_norm > 0) {
        centers[[index_var]] <- (centers[[index_var]] - mean_norm) / sd_norm
      } else {
        centers[[index_var]] <- NA_real_
        notes <- c(notes, paste0(index_var, " could not be rescaled because the normalization sample had missing or zero variance."))
      }
    }
  }

  centers[, unemp_5k := secc_nco04_1d_Y_share_5k]
  centers[, unclass_5k := secc_nco04_1d_Z_share_5k]

  output <- centers[, .(
    pc01_state_id,
    pc01_village_id,
    transport_index_andrsn_5k,
    occupation_index_andrsn_5k,
    firms_index_andrsn_5k,
    agriculture_index_andrsn_5k,
    consumption_index_andrsn_5k,
    transport_index_andrsn_10k,
    occupation_index_andrsn_10k,
    firms_index_andrsn_10k,
    agriculture_index_andrsn_10k,
    consumption_index_andrsn_10k,
    unemp_5k,
    unclass_5k
  )]

  reference <- data.table::as.data.table(read_dta_robust(
    reference_path,
    col_select = tidyselect::any_of(c(
      key_cols,
      "transport_index_andrsn_5k",
      "occupation_index_andrsn_5k",
      "firms_index_andrsn_5k",
      "agriculture_index_andrsn_5k",
      "consumption_index_andrsn_5k",
      "unemp_5k",
      "unclass_5k"
    ))
  ))
  output_compare <- keep_first_by_keys_local(output, key_cols)
  reference_compare <- keep_first_by_keys_local(reference, key_cols)
  harmonized <- harmonize_join_keys_local(output_compare, reference_compare, key_cols)
  merged_compare <- merge(
    harmonized$master,
    harmonized$using,
    by = key_cols,
    all = FALSE,
    suffixes = c(".candidate", ".reference")
  )
  comparison_vars <- c(
    "transport_index_andrsn_5k",
    "occupation_index_andrsn_5k",
    "firms_index_andrsn_5k",
    "agriculture_index_andrsn_5k",
    "consumption_index_andrsn_5k",
    "unemp_5k",
    "unclass_5k"
  )
  comparison <- do.call(
    rbind,
    lapply(comparison_vars, function(variable) {
      candidate_frame <- setNames(
        as.data.frame(merged_compare[, paste0(variable, ".candidate"), with = FALSE]),
        variable
      )
      reference_frame <- setNames(
        as.data.frame(merged_compare[, paste0(variable, ".reference"), with = FALSE]),
        variable
      )
      compare_spill_variable(candidate_frame, reference_frame, variable)
    })
  )
  utils::write.csv(comparison, comparison_path, row.names = FALSE)

  if (file.exists(proxy_note_path)) {
    unlink(proxy_note_path)
  }

  haven::write_dta(as.data.frame(output), output_path)

  write_text_report(
    report_path,
    c(
      "gen_spillover_data_indexes R reconstruction",
      "",
      paste("Input rows (tmp):", format(nrow(data), big.mark = ",")),
      paste("Candidate spillover villages:", format(nrow(candidate), big.mark = ",")),
      paste("Spillover centers:", format(nrow(centers), big.mark = ",")),
      paste(
        "5 km neighbors: avg ",
        format(round(neighbor_stats[["5"]]$avg_neighbors, 2), nsmall = 2),
        ", max ",
        format(neighbor_stats[["5"]]$max_neighbors, big.mark = ","),
        ", edges ",
        format(neighbor_stats[["5"]]$edge_count, big.mark = ","),
        sep = ""
      ),
      paste(
        "10 km neighbors: avg ",
        format(round(neighbor_stats[["10"]]$avg_neighbors, 2), nsmall = 2),
        ", max ",
        format(neighbor_stats[["10"]]$max_neighbors, big.mark = ","),
        ", edges ",
        format(neighbor_stats[["10"]]$edge_count, big.mark = ","),
        sep = ""
      ),
      paste("Output rows:", format(nrow(output), big.mark = ",")),
      paste("Output path:", output_path),
      paste("Comparison path:", comparison_path),
      "",
      "Notes:"
    )
  )

  report_lines <- c(readLines(report_path, warn = FALSE), if (length(notes)) paste0("- ", unique(notes)) else "- No proxy/backfill notes.")
  write_text_report(report_path, report_lines)

  invisible(list(
    path = output_path,
    report_path = report_path,
    comparison_path = comparison_path,
    proxy = FALSE
  ))
}
