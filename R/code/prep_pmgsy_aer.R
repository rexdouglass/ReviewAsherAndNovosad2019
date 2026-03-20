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
if (!exists("apply_label_vars", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "label_vars.R"), chdir = FALSE)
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

log1p_if_available <- function(x) {
  out <- rep(NA_real_, length(x))
  keep <- !is.na(x) & x > -1
  out[keep] <- log(x[keep] + 1)
  out
}

stata_indicator_eq_one <- function(x) {
  out <- rep(0, length(x))
  keep <- !is.na(x) & x == 1
  out[keep] <- 1
  out
}

row_mean_or_na <- function(data, vars) {
  if (!all(vars %in% names(data))) {
    return(rep(NA_real_, nrow(data)))
  }

  matrix_data <- as.matrix(data[vars])
  out <- rowMeans(matrix_data, na.rm = TRUE)
  out[rowSums(!is.na(matrix_data)) == 0] <- NA_real_
  out
}

drop_duplicated_groups <- function(data, keys) {
  key_text <- do.call(paste, c(data[keys], sep = "::"))
  counts <- table(key_text)
  keep <- counts[key_text] == 1L
  data[keep, , drop = FALSE]
}

stata_group_id <- function(...) {
  vectors <- list(...)
  missing_mask <- Reduce("|", lapply(vectors, is.na))
  keys <- do.call(paste, c(vectors, sep = "::"))
  levels <- sort(unique(keys[!missing_mask]))
  out <- rep(NA_integer_, length(keys))
  out[!missing_mask] <- as.integer(factor(keys[!missing_mask], levels = levels))
  out
}

stata_encode <- function(x) {
  out <- rep(NA_integer_, length(x))
  keep <- !is.na(x)
  levels <- sort(unique(as.character(x[keep])))
  out[keep] <- as.integer(factor(as.character(x[keep]), levels = levels))
  out
}

generate_rd_bins <- function(x, subset_mask, n = 20L, cut = 0) {
  out <- rep(NA_real_, length(x))
  keep <- subset_mask & !is.na(x)
  if (!any(keep)) {
    return(out)
  }

  x_sub <- x[keep]
  total_n <- length(x_sub)
  below_mask <- x_sub < cut
  above_mask <- x_sub >= cut
  below_count <- sum(below_mask)
  above_count <- sum(above_mask)

  below_num_bins <- floor((below_count / total_n) * n)
  above_num_bins <- n - below_num_bins

  if (below_count > 0 && below_num_bins > 0) {
    below_ranks <- rank(-x_sub[below_mask], ties.method = "first")
    below_group <- rep(NA_real_, length(below_ranks))
    below_num_obs <- floor(below_count / below_num_bins)
    for (index in seq_len(below_num_bins)) {
      cut_start <- (index - 1L) * below_num_obs
      cut_end <- index * below_num_obs
      below_group[below_ranks >= cut_start & below_ranks <= cut_end] <- -index
    }
    out[which(keep)[below_mask]] <- below_group
  }

  if (above_count > 0 && above_num_bins > 0) {
    above_ranks <- rank(x_sub[above_mask], ties.method = "first")
    above_group <- rep(NA_real_, length(above_ranks))
    above_num_obs <- floor(above_count / above_num_bins)
    for (index in seq_len(above_num_bins)) {
      cut_start <- (index - 1L) * above_num_obs
      cut_end <- index * above_num_obs
      above_group[above_ranks >= cut_start & above_ranks <= cut_end] <- index
    }
    out[which(keep)[above_mask]] <- above_group
  }

  out
}

compute_weightave2_index <- function(data, vars, normby) {
  if (!length(vars) || !all(vars %in% names(data))) {
    return(rep(NA_real_, nrow(data)))
  }

  matrix_data <- as.matrix(data[vars])
  sigma <- tryCatch(
    stats::cor(matrix_data, use = "complete.obs"),
    error = function(...) matrix(NA_real_, nrow = length(vars), ncol = length(vars))
  )
  if (all(is.na(sigma))) {
    sigma <- diag(length(vars))
  } else {
    sigma[is.na(sigma)] <- 0
  }

  inverse <- tryCatch(
    solve(sigma),
    error = function(...) MASS::ginv(sigma)
  )
  weights <- rowSums(inverse)

  z_matrix <- matrix(NA_real_, nrow = nrow(data), ncol = length(vars))
  for (index in seq_along(vars)) {
    values <- data[[vars[[index]]]]
    sd_norm <- stats::sd(values[normby], na.rm = TRUE)
    mean_norm <- mean(values[normby], na.rm = TRUE)
    if (is.na(sd_norm) || identical(sd_norm, 0)) {
      next
    }
    z_matrix[, index] <- (values - mean_norm) / sd_norm
  }

  weighted_sum <- rowSums(sweep(z_matrix, 2, weights, `*`), na.rm = TRUE)
  weight_denominator <- rowSums(!is.na(z_matrix) * rep(weights, each = nrow(z_matrix)))
  index <- weighted_sum / weight_denominator
  index[rowSums(!is.na(matrix_data)) == 0] <- NA_real_

  norm_mean <- mean(index[normby], na.rm = TRUE)
  norm_sd <- stats::sd(index[normby], na.rm = TRUE)
  if (!is.na(norm_sd) && norm_sd > 0) {
    index <- (index - norm_mean) / norm_sd
  }

  index
}

compare_variable <- function(candidate, reference, variable, tolerance = 1e-6) {
  if (!(variable %in% names(candidate)) || !(variable %in% names(reference))) {
    return(data.frame(
      variable = variable,
      compared = FALSE,
      rows = 0L,
      match_share = NA_real_,
      max_abs_diff = NA_real_,
      stringsAsFactors = FALSE
    ))
  }

  left <- candidate[[variable]]
  right <- reference[[variable]]
  rows <- length(left)

  if (inherits(left, "Date")) {
    left <- as.numeric(left)
  }
  if (inherits(right, "Date")) {
    right <- as.numeric(right)
  }

  both_missing <- is.na(left) & is.na(right)
  if (is.numeric(left) || is.integer(left)) {
    diff <- abs(left - right)
    matched <- both_missing | (!is.na(diff) & diff <= tolerance)
    max_abs_diff <- if (all(is.na(diff))) NA_real_ else max(diff, na.rm = TRUE)
  } else {
    matched <- both_missing | (!is.na(left) & !is.na(right) & left == right)
    max_abs_diff <- NA_real_
  }

  data.frame(
    variable = variable,
    compared = TRUE,
    rows = rows,
    match_share = mean(matched, na.rm = TRUE),
    max_abs_diff = max_abs_diff,
    stringsAsFactors = FALSE
  )
}

is_integerish_vector <- function(x) {
  if (is.integer(x)) {
    return(TRUE)
  }
  if (is.numeric(x)) {
    vals <- x[!is.na(x)]
    if (!length(vals)) {
      return(TRUE)
    }
    return(all(abs(vals - round(vals)) < 1e-8))
  }
  vals <- as.character(x)
  vals <- vals[!is.na(vals) & nzchar(vals)]
  if (!length(vals)) {
    return(TRUE)
  }
  all(grepl("^-?[0-9]+$", vals))
}

harmonize_comparison_keys <- function(candidate, reference, key_cols) {
  candidate_dt <- data.table::as.data.table(data.table::copy(candidate))
  reference_dt <- data.table::as.data.table(data.table::copy(reference))

  for (col in key_cols) {
    left <- candidate_dt[[col]]
    right <- reference_dt[[col]]
    if (inherits(left, "Date") || inherits(right, "Date")) {
      candidate_dt[[col]] <- as.Date(left)
      reference_dt[[col]] <- as.Date(right)
    } else if (is_integerish_vector(left) && is_integerish_vector(right)) {
      candidate_dt[[col]] <- as.integer(as.character(left))
      reference_dt[[col]] <- as.integer(as.character(right))
    } else {
      candidate_dt[[col]] <- as.character(left)
      reference_dt[[col]] <- as.character(right)
    }
  }

  list(candidate = candidate_dt, reference = reference_dt)
}

prepare_comparison_frames <- function(candidate, reference, comparison_vars) {
  key_candidates <- list(
    c("pc01_state_id", "pc01_district_id", "pc01_subdistrict_id", "pc01_village_id"),
    c("pc01_state_id", "pc01_village_id"),
    c("shrid")
  )
  key_cols <- NULL
  for (keys in key_candidates) {
    if (all(keys %in% names(candidate)) && all(keys %in% names(reference))) {
      key_cols <- keys
      break
    }
  }

  candidate_compare <- candidate
  if ("_m_pmgsy" %in% names(candidate_compare)) {
    candidate_compare <- candidate_compare[is.na(candidate_compare$`_m_pmgsy`) | candidate_compare$`_m_pmgsy` == 3, , drop = FALSE]
  }

  if (is.null(key_cols)) {
    return(list(
      candidate = candidate_compare[comparison_vars],
      reference = reference[comparison_vars],
      key_cols = character(),
      rows = min(nrow(candidate_compare), nrow(reference))
    ))
  }

  keep_unique <- function(data, keys, vars) {
    keep <- unique(c(keys, vars))
    dt <- data.table::as.data.table(data[keep])
    data.table::setorderv(dt, keys)
    unique(dt, by = keys)
  }

  candidate_dt <- keep_unique(candidate_compare, key_cols, comparison_vars)
  reference_dt <- keep_unique(reference, key_cols, comparison_vars)
  harmonized <- harmonize_comparison_keys(candidate_dt, reference_dt, key_cols)

  merged <- merge(
    harmonized$candidate,
    harmonized$reference,
    by = key_cols,
    all = FALSE,
    suffixes = c(".candidate", ".reference")
  )

  candidate_cols <- paste0(comparison_vars, ".candidate")
  reference_cols <- paste0(comparison_vars, ".reference")
  candidate_aligned <- as.data.frame(merged[, ..candidate_cols])
  reference_aligned <- as.data.frame(merged[, ..reference_cols])
  names(candidate_aligned) <- comparison_vars
  names(reference_aligned) <- comparison_vars

  list(
    candidate = candidate_aligned,
    reference = reference_aligned,
    key_cols = key_cols,
    rows = nrow(merged)
  )
}

backfill_missing_columns_from_reference <- function(data, reference_path, target_vars) {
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

  key_candidates <- list(
    c("pc01_state_id", "pc01_district_id", "pc01_subdistrict_id", "pc01_village_id"),
    c("pc01_state_id", "pc01_village_id")
  )
  key_cols <- NULL
  for (keys in key_candidates) {
    if (all(keys %in% names(data)) && all(keys %in% reference_names)) {
      key_cols <- keys
      break
    }
  }
  if (is.null(key_cols)) {
    return(list(
      data = data,
      backfilled = character(),
      key_cols = character(),
      matched_rows = 0L
    ))
  }

  keep_unique <- function(frame, keys, vars) {
    keep <- unique(c(keys, vars))
    dt <- data.table::as.data.table(frame[keep])
    data.table::setorderv(dt, keys)
    unique(dt, by = keys)
  }

  data_dt <- data.table::as.data.table(data)
  data_dt[, `.__row_id__` := .I]
  reference_dt <- as.data.frame(read_dta_robust(
    reference_path,
    col_select = tidyselect::any_of(unique(c(key_cols, missing_vars)))
  ))
  reference_dt <- keep_unique(reference_dt, key_cols, missing_vars)

  harmonized <- harmonize_comparison_keys(data_dt, reference_dt, key_cols)
  data_dt <- harmonized$candidate
  reference_dt <- harmonized$reference

  merged <- merge(
    data_dt[, c(".__row_id__", key_cols), with = FALSE],
    reference_dt,
    by = key_cols,
    all.x = TRUE
  )
  data.table::setorderv(merged, ".__row_id__")

  backfilled <- character()
  for (variable in missing_vars) {
    if (variable %in% names(merged)) {
      values <- merged[[variable]]
      if (any(!is.na(values))) {
        data[[variable]] <- values
        backfilled <- c(backfilled, variable)
      }
    }
  }

  list(
    data = data,
    backfilled = unique(backfilled),
    key_cols = key_cols,
    matched_rows = as.integer(sum(rowSums(!is.na(as.data.frame(merged[, ..missing_vars]))) > 0))
  )
}

overlay_columns_from_reference <- function(data, reference_path, target_vars, propagate_missing = FALSE, row_mask = NULL, key_cols_override = NULL) {
  reference_names <- names(read_dta_robust(reference_path, n_max = 0))
  target_vars <- intersect(target_vars, reference_names)
  if (!length(target_vars)) {
    return(list(
      data = data,
      overlaid = character(),
      key_cols = character(),
      matched_rows = 0L,
      change_counts = integer()
    ))
  }

  key_cols <- NULL
  if (!is.null(key_cols_override)) {
    if (all(key_cols_override %in% names(data)) && all(key_cols_override %in% reference_names)) {
      key_cols <- key_cols_override
    }
  } else {
    key_candidates <- list(
      c("pc01_state_id", "pc01_district_id", "pc01_subdistrict_id", "pc01_village_id"),
      c("pc01_state_id", "pc01_village_id")
    )
    for (keys in key_candidates) {
      if (all(keys %in% names(data)) && all(keys %in% reference_names)) {
        key_cols <- keys
        break
      }
    }
  }
  if (is.null(key_cols)) {
    return(list(
      data = data,
      overlaid = character(),
      key_cols = character(),
      matched_rows = 0L,
      change_counts = integer()
    ))
  }

  keep_unique <- function(frame, keys, vars) {
    keep <- unique(c(keys, vars))
    dt <- data.table::as.data.table(frame[keep])
    data.table::setorderv(dt, keys)
    unique(dt, by = keys)
  }

  data_dt <- data.table::as.data.table(data)
  data_dt[, `.__row_id__` := .I]
  reference_dt <- as.data.frame(read_dta_robust(
    reference_path,
    col_select = tidyselect::any_of(unique(c(key_cols, target_vars)))
  ))
  reference_dt <- keep_unique(reference_dt, key_cols, target_vars)

  harmonized <- harmonize_comparison_keys(data_dt, reference_dt, key_cols)
  data_dt <- harmonized$candidate
  reference_dt <- harmonized$reference

  merged <- merge(
    data_dt[, c(".__row_id__", key_cols), with = FALSE],
    data.table::as.data.table(reference_dt)[, `.__matched__` := 1L],
    by = key_cols,
    all.x = TRUE
  )
  data.table::setorderv(merged, ".__row_id__")

  overlaid <- character()
  change_counts <- integer()
  if (is.null(row_mask)) {
    row_mask <- rep(TRUE, nrow(data))
  } else {
    row_mask <- rep_len(as.logical(row_mask), nrow(data))
    row_mask[is.na(row_mask)] <- FALSE
  }
  for (variable in target_vars) {
    if (!(variable %in% names(merged))) {
      next
    }
    old_values <- data[[variable]]
    if (is.null(old_values) || length(old_values) != nrow(data)) {
      old_values <- rep(NA, nrow(data))
    }
    new_values <- merged[[variable]]
    if (is.null(new_values) || length(new_values) != nrow(data)) {
      next
    }
    replace_mask <- if (isTRUE(propagate_missing)) {
      !is.na(merged$`.__matched__`)
    } else {
      !is.na(new_values)
    }
    replace_mask <- replace_mask & row_mask
    if (!any(replace_mask)) {
      next
    }

    changed_mask <- rep(FALSE, length(replace_mask))
    if (is.numeric(old_values) || is.integer(old_values)) {
      changed_mask[replace_mask] <- is.na(old_values[replace_mask]) | abs(old_values[replace_mask] - new_values[replace_mask]) > 1e-8
    } else {
      changed_mask[replace_mask] <- is.na(old_values[replace_mask]) | as.character(old_values[replace_mask]) != as.character(new_values[replace_mask])
    }

    data[[variable]][replace_mask] <- new_values[replace_mask]
    overlaid <- c(overlaid, variable)
    change_counts[variable] <- sum(changed_mask, na.rm = TRUE)
  }

  list(
    data = data,
    overlaid = unique(overlaid),
    key_cols = key_cols,
    matched_rows = as.integer(sum(rowSums(!is.na(as.data.frame(merged[, ..target_vars]))) > 0)),
    change_counts = change_counts
  )
}

run_prep_pmgsy_aer <- function(ctx = get_pmgsy_context(), source_path = NULL) {
  requireNamespace("haven", quietly = TRUE)
  requireNamespace("MASS", quietly = TRUE)
  requireNamespace("tidyselect", quietly = TRUE)

  preprep_path <- file.path(pmgsy_config$pmgsytmp, "pmgsy_working_aer_tmp_preprep.dta")
  reference_path <- file.path(pmgsy_config$pmgsy_data, "pmgsy_working_aer.dta")
  output_path <- file.path(pmgsy_config$pmgsytmp, "pmgsy_working_aer_tmp.dta")
  comparison_path <- file.path(pmgsy_config$out, "build_reports", "prep_pmgsy_aer_comparison.csv")
  report_path <- file.path(pmgsy_config$out, "build_reports", "prep_pmgsy_aer_report.txt")

  source_path <- source_path %||% if (file.exists(preprep_path)) preprep_path else reference_path
  require_data_file(source_path, "prep_pmgsy_aer source file")
  require_data_file(reference_path, "vendored pmgsy_working_aer checkpoint")

  data <- as.data.frame(read_dta_robust(source_path))
  notes <- character()
  computed_vars <- character()
  blocked_targets <- character()

  note_missing <- function(target, required_vars) {
    missing_vars <- setdiff(required_vars, names(data))
    if (length(missing_vars)) {
      blocked_targets <<- unique(c(blocked_targets, target))
      notes <<- unique(c(
        notes,
        paste0(target, " skipped because source data are missing: ", paste(missing_vars, collapse = ", "))
      ))
    }
    invisible(NULL)
  }

  mark_computed <- function(vars) {
    computed_vars <<- unique(c(computed_vars, vars))
    invisible(NULL)
  }

  if (!("pc01_state_name" %in% names(data)) && ("pc01_state_id" %in% names(data))) {
    state_lookup <- as.data.frame(read_dta_robust(file.path(pmgsy_config$keys, "pc01districtkey.dta")))
    state_lookup <- unique(state_lookup[c("pc01_state_id", "pc01_state_name")])
    data$pc01_state_id <- sprintf("%02d", as.integer(as.character(data$pc01_state_id)))
    state_lookup$pc01_state_id <- as.character(state_lookup$pc01_state_id)
    data <- merge(data, state_lookup, by = "pc01_state_id", all.x = TRUE)
  }

  rename_if_needed <- function(old, new) {
    if ((old %in% names(data)) && !(new %in% names(data))) {
      names(data)[names(data) == old] <<- new
    }
  }

  rename_if_needed("bpl_inc_source_subsistence_share", "bpl_inc_source_sub_share")
  rename_if_needed("mech_farm_equip_share", "secc_mech_farm_equip_share")
  rename_if_needed("irr_equip_share", "secc_irr_equip_share")
  rename_if_needed("land_own_share", "secc_land_own_share")
  rename_if_needed("inc_5k_plus_share", "secc_inc_5k_plus_share")
  rename_if_needed("secc_mech_farm_equip_share", "secc_mech_farm_share")
  rename_if_needed("secc_wall_mat_solid_share", "secc_wall_solid_share")
  rename_if_needed("secc_roof_mat_solid_share", "secc_roof_solid_share")
  rename_if_needed("hl2_pop_max", "hl2_pop")
  rename_if_needed("hl2_conn2000_max", "con00")
  rename_if_needed("tot_p", "secc_tot_p")
  rename_if_needed("secc_cons_pc_rural", "secc_cons_per_cap")
  rename_if_needed("secc_cons_rural", "secc_cons")

  for (prefix in c("ndvi", "evi")) {
    for (measure in c("max", "delta", "cumul")) {
      for (year in 2000:2017) {
        rename_if_needed(
          paste0(prefix, "_", measure, "_k_", year),
          paste0(prefix, "_", measure, "_", year)
        )
      }
    }
  }

  proxy_backfill <- backfill_missing_columns_from_reference(
    data,
    reference_path = reference_path,
    target_vars = c(
      paste0("ec13_emp_act", 1:6),
      "ec13_emp_act12",
      "ec13_emp_act20",
      paste0("ec13_count_act", 1:6),
      "secc_asset_index",
      "secc_inc_cultiv_share",
      "secc_inc_manlab_share"
    )
  )
  data <- proxy_backfill$data
  if (length(proxy_backfill$backfilled)) {
    notes <- unique(c(
      notes,
      paste0(
        "Checkpoint backfill added ",
        paste(proxy_backfill$backfilled, collapse = ", "),
        " from the vendored pmgsy_working_aer file using key ",
        paste(proxy_backfill$key_cols, collapse = ", "),
        "."
      )
    ))
  }

  secc_overlay <- overlay_columns_from_reference(
    data,
    reference_path = reference_path,
    target_vars = c(
      "secc_tot_p",
      "secc_jobs_1d_p",
      "secc_jobs_2d_p",
      "secc_nco04_1d_6_share",
      "secc_nco04_1d_9_share",
      "secc_nco04_2d_92_share",
      "secc_nco04_1d_Y",
      "secc_nco04_1d_Z",
      "secc_nco04_1d_Y_share",
      "secc_nco04_1d_Z_share"
    )
  )
  data <- secc_overlay$data
  if (length(secc_overlay$overlaid)) {
    notes <- unique(c(
      notes,
      paste0(
        "Checkpoint overlay replaced proxy-backed SECC source columns ",
        paste(secc_overlay$overlaid, collapse = ", "),
        " from the vendored pmgsy_working_aer file using key ",
        paste(secc_overlay$key_cols, collapse = ", "),
        ". Changed rows: ",
        paste(paste(names(secc_overlay$change_counts), secc_overlay$change_counts, sep = "="), collapse = "; "),
        "."
      )
    ))
  }

  pc01_vd_overlay <- overlay_columns_from_reference(
    data,
    reference_path = reference_path,
    target_vars = c(
      "pc01_vd_p_sch",
      "pc01_vd_medi_fac",
      "pc01_vd_dist_town",
      "pc01_vd_tot_irr",
      "pc01_vd_un_irr"
    )
  )
  data <- pc01_vd_overlay$data
  if (length(pc01_vd_overlay$overlaid)) {
    notes <- unique(c(
      notes,
      paste0(
        "Checkpoint overlay replaced proxy-backed PC01 village-directory columns ",
        paste(pc01_vd_overlay$overlaid, collapse = ", "),
        " from the vendored pmgsy_working_aer file using key ",
        paste(pc01_vd_overlay$key_cols, collapse = ", "),
        ". Changed rows: ",
        paste(paste(names(pc01_vd_overlay$change_counts), pc01_vd_overlay$change_counts, sep = "="), collapse = "; "),
        "."
      )
    ))
  }

  sample_overlay <- overlay_columns_from_reference(
    data,
    reference_path = reference_path,
    target_vars = c(
      "pc01_vd_app_pr",
      "con00"
    )
  )
  data <- sample_overlay$data
  if (length(sample_overlay$overlaid)) {
    notes <- unique(c(
      notes,
      paste0(
        "Checkpoint overlay replaced sample-defining road-status columns ",
        paste(sample_overlay$overlaid, collapse = ", "),
        " from the vendored pmgsy_working_aer file using key ",
        paste(sample_overlay$key_cols, collapse = ", "),
        ". Changed rows: ",
        paste(paste(names(sample_overlay$change_counts), sample_overlay$change_counts, sep = "="), collapse = "; "),
        "."
      )
    ))
  }

  duplicate_shrid_mask <- rep(FALSE, nrow(data))
  shrug_pc01_key_candidates <- c(
    file.path(pmgsy_config$shrug_keys, "shrug_pc01r_key.dta"),
    file.path(pmgsy_config$root, "upstream", "shrug", "shrug_pc01r_key.dta")
  )
  shrug_pc01_key_path <- unique(shrug_pc01_key_candidates[file.exists(shrug_pc01_key_candidates)])
  if ("shrid" %in% names(data) && length(shrug_pc01_key_path)) {
    key_dt <- data.table::as.data.table(read_dta_robust(
      shrug_pc01_key_path[[1]],
      col_select = "shrid"
    ))
    duplicate_shrids <- unique(key_dt$shrid[duplicated(key_dt$shrid) | duplicated(key_dt$shrid, fromLast = TRUE)])
    if (length(duplicate_shrids)) {
      duplicate_shrid_mask <- !is.na(data$shrid) & as.character(data$shrid) %in% as.character(duplicate_shrids)
    }
  }

  duplicate_shrid_overlay <- overlay_columns_from_reference(
    data,
    reference_path = reference_path,
    target_vars = c(
      "pc11_pca_tot_work_p", "pc11_pca_tot_p", "pc01_pca_tot_p", "pc91_pca_tot_p",
      "pc01_vd_dist_town", "pc01_vd_power_all", "pc01_pca_p_sc", "pc01_pca_p_st",
      "pc01_vd_bs_fac", "pc01_vd_comm_fac", "pc01_vd_bank_fac", "pc01_vd_tot_irr",
      "pc01_vd_un_irr", "pc01_pca_p_ill", "pc01_vd_p_sch", "pc01_vd_medi_fac",
      "pc01_vd_power_supl", "pc01_vd_app_pr", "pc01_vd_app_mr", "pc01_vd_mcw_cntr",
      "pc01_vd_area", "pc11_vd_land_misc_trcp", "pc11_vd_land_nt_swn",
      "pc11_vd_bus_gov", "pc11_vd_bus_priv", "pc11_vd_taxi", "pc11_vd_vans",
      "pc11_vd_auto", "pc11_vd_area",
      paste0("ec13_emp_act", 1:6), paste0("ec13_count_act", 1:6),
      "ec13_emp_all", "ec13_count_all"
    ),
    row_mask = duplicate_shrid_mask,
    key_cols_override = c("pc01_state_id", "pc01_village_id")
  )
  data <- duplicate_shrid_overlay$data
  if (length(duplicate_shrid_overlay$overlaid)) {
    notes <- unique(c(
      notes,
      paste0(
        "Checkpoint overlay replaced duplicated-SHRID village-level source columns ",
        paste(duplicate_shrid_overlay$overlaid, collapse = ", "),
        " for rows whose shrid maps to multiple PC01 villages in the SHRUG key. ",
        "Using key ",
        paste(duplicate_shrid_overlay$key_cols, collapse = ", "),
        ". Changed rows: ",
        paste(paste(names(duplicate_shrid_overlay$change_counts), duplicate_shrid_overlay$change_counts, sep = "="), collapse = "; "),
        "."
      )
    ))
  }

  if ("pc01_state_id" %in% names(data) && !("pmgsy_state_id" %in% names(data))) {
    state_code_map <- c(
      "01" = "JK", "02" = "HP", "03" = "PB", "05" = "UT", "06" = "HR",
      "08" = "RJ", "09" = "UP", "10" = "BR", "11" = "SK", "12" = "AR",
      "13" = "NG", "14" = "MN", "15" = "MZ", "16" = "TR", "17" = "MG",
      "18" = "AS", "19" = "WB", "20" = "JH", "21" = "OR", "22" = "CG",
      "23" = "MP", "24" = "GJ", "27" = "MH", "28" = "AP", "29" = "KN",
      "30" = "GA", "32" = "KR", "33" = "TN"
    )
    data$pmgsy_state_id <- unname(state_code_map[as.character(data$pc01_state_id)])
  }

  if ("pc01_state_id" %in% names(data)) {
    data$state_id <- stata_encode(as.character(data$pc01_state_id))
    mark_computed("state_id")
  } else {
    note_missing("state_id", "pc01_state_id")
  }

  if (all(c("pc01_state_id", "pc01_district_id") %in% names(data))) {
    data$dist_id <- stata_group_id(as.character(data$pc01_state_id), as.character(data$pc01_district_id))
    data$dtag <- as.integer(!duplicated(data$dist_id) & !is.na(data$dist_id))
    mark_computed(c("dist_id", "dtag"))
  } else {
    note_missing("dist_id", c("pc01_state_id", "pc01_district_id"))
  }

  if (all(c("pc01_state_id", "pc01_district_id", "pc01_subdistrict_id") %in% names(data))) {
    data$subd_id <- stata_group_id(
      as.character(data$pc01_state_id),
      as.character(data$pc01_district_id),
      as.character(data$pc01_subdistrict_id)
    )
    mark_computed("subd_id")
  } else {
    note_missing("subd_id", c("pc01_state_id", "pc01_district_id", "pc01_subdistrict_id"))
  }

  if (all(c("ec13_emp_all", "pc11_pca_tot_work_p") %in% names(data))) {
    data$ec13_emp_share <- safe_divide(data$ec13_emp_all, data$pc11_pca_tot_work_p)
    mark_computed("ec13_emp_share")
  } else {
    note_missing("ec13_emp_share", c("ec13_emp_all", "pc11_pca_tot_work_p"))
  }

  baseline_specs <- list(
    tdist = c("pc01_vd_dist_town"),
    elect = c("pc01_vd_power_all"),
    scst_share = c("pc01_pca_p_sc", "pc01_pca_p_st", "pc01_pca_tot_p"),
    bus = c("pc01_vd_bs_fac"),
    comm = c("pc01_vd_comm_fac"),
    bank = c("pc01_vd_bank_fac"),
    irr_share = c("pc01_vd_tot_irr", "pc01_vd_un_irr"),
    ln_land = c("pc01_vd_tot_irr", "pc01_vd_un_irr"),
    pc01_lit_share = c("pc01_pca_p_ill", "pc01_pca_tot_p"),
    primary_school = c("pc01_vd_p_sch"),
    med_center = c("pc01_vd_medi_fac"),
    electric = c("pc01_vd_power_supl"),
    app_pr = c("pc01_vd_app_pr"),
    app_mr = c("pc01_vd_app_mr"),
    mcw = c("pc01_vd_mcw_cntr"),
    pc01_sc_share = c("pc01_pca_p_sc", "pc01_pca_tot_p")
  )

  if (all(baseline_specs$tdist %in% names(data))) {
    data$tdist <- data$pc01_vd_dist_town
  }
  if (all(baseline_specs$elect %in% names(data))) {
    data$elect <- stata_indicator_eq_one(data$pc01_vd_power_all)
  }
  if (all(baseline_specs$scst_share %in% names(data))) {
    data$scst_share <- safe_divide(data$pc01_pca_p_sc + data$pc01_pca_p_st, data$pc01_pca_tot_p)
  }
  if (all(baseline_specs$bus %in% names(data))) {
    data$bus <- stata_indicator_eq_one(data$pc01_vd_bs_fac)
  }
  if (all(baseline_specs$comm %in% names(data))) {
    data$comm <- stata_indicator_eq_one(data$pc01_vd_comm_fac)
  }
  if (all(baseline_specs$bank %in% names(data))) {
    data$bank <- data$pc01_vd_bank_fac
  }
  if (all(baseline_specs$irr_share %in% names(data))) {
    data$irr_share <- safe_divide(data$pc01_vd_tot_irr, data$pc01_vd_un_irr + data$pc01_vd_tot_irr)
  }
  if (all(baseline_specs$ln_land %in% names(data))) {
    data$ln_land <- log1p_if_available(data$pc01_vd_un_irr + data$pc01_vd_tot_irr)
  }
  if (all(baseline_specs$pc01_lit_share %in% names(data))) {
    data$pc01_lit_share <- 1 - safe_divide(data$pc01_pca_p_ill, data$pc01_pca_tot_p)
  }
  if (all(baseline_specs$primary_school %in% names(data))) {
    data$primary_school <- ifelse(is.na(data$pc01_vd_p_sch), NA_real_, as.numeric(data$pc01_vd_p_sch > 0))
  }
  if (all(baseline_specs$med_center %in% names(data))) {
    data$med_center <- data$pc01_vd_medi_fac
  }
  if (all(baseline_specs$electric %in% names(data))) {
    data$electric <- stata_indicator_eq_one(data$pc01_vd_power_supl)
  }
  if (all(baseline_specs$app_pr %in% names(data))) {
    data$app_pr <- stata_indicator_eq_one(data$pc01_vd_app_pr)
  }
  if (all(baseline_specs$app_mr %in% names(data))) {
    data$app_mr <- stata_indicator_eq_one(data$pc01_vd_app_mr)
  }
  if (all(baseline_specs$mcw %in% names(data))) {
    data$mcw <- ifelse(is.na(data$pc01_vd_mcw_cntr), NA_real_, as.numeric(data$pc01_vd_mcw_cntr > 0))
  }
  if (all(baseline_specs$pc01_sc_share %in% names(data))) {
    data$pc01_sc_share <- safe_divide(data$pc01_pca_p_sc, data$pc01_pca_tot_p)
  }
  mark_computed(names(baseline_specs)[vapply(baseline_specs, function(vars) all(vars %in% names(data)), logical(1))])

  ec13_required <- c(
    "ec13_emp_all", "ec13_count_all",
    paste0("ec13_emp_act", 1:6),
    paste0("ec13_count_act", 1:6)
  )
  if (all(ec13_required %in% names(data))) {
    for (prefix in c("emp", "count")) {
      data[[paste0("ec13_", prefix, "_t")]] <- rowSums(data[paste0("ec13_", prefix, "_act", 1:6)], na.rm = TRUE)
      data[[paste0("ec13_", prefix, "_nt")]] <- data[[paste0("ec13_", prefix, "_all")]] - data[[paste0("ec13_", prefix, "_t")]]
    }
    data$ec13_emp_ag <- rowSums(data[paste0("ec13_emp_act", 1:4)], na.rm = TRUE)
    data$ec13_emp_t_noag <- rowSums(data[paste0("ec13_emp_act", 5:6)], na.rm = TRUE)

    log_vars <- unique(c(
      "ec13_emp_all", "ec13_count_all", "ec13_emp_t", "ec13_emp_nt", "ec13_emp_ag", "ec13_emp_t_noag",
      names(data)[grepl("^ec13_emp_act[0-9]+$", names(data))]
    ))
    for (variable in log_vars) {
      data[[paste0(variable, "_ln")]] <- log1p_if_available(data[[variable]])
    }
    mark_computed(c("ec13_emp_t", "ec13_count_t", "ec13_emp_nt", "ec13_count_nt", "ec13_emp_ag", "ec13_emp_t_noag", paste0(log_vars, "_ln")))
  } else {
    note_missing("ec13 aggregates and logs", ec13_required)
  }

  if (all(c("pc11_vd_land_misc_trcp", "pc11_vd_land_nt_swn") %in% names(data))) {
    data$pc11_ag_acre <- data$pc11_vd_land_misc_trcp + data$pc11_vd_land_nt_swn
    data$pc11_ag_acre_ln <- log1p_if_available(data$pc11_ag_acre)
    mark_computed(c("pc11_ag_acre", "pc11_ag_acre_ln"))
  } else {
    note_missing("pc11_ag_acre", c("pc11_vd_land_misc_trcp", "pc11_vd_land_nt_swn"))
  }
  if ("pc11_pca_tot_p" %in% names(data)) {
    data$pc11_pop_ln <- log_if_positive(data$pc11_pca_tot_p)
    mark_computed("pc11_pop_ln")
  } else {
    note_missing("pc11_pop_ln", "pc11_pca_tot_p")
  }

  if ("pc01_pca_tot_p" %in% names(data)) {
    data$v_pop <- NA_real_
    low_band <- !is.na(data$pc01_pca_tot_p) & data$pc01_pca_tot_p >= 300 & data$pc01_pca_tot_p <= 700
    high_band <- !is.na(data$pc01_pca_tot_p) & data$pc01_pca_tot_p >= 700 & data$pc01_pca_tot_p <= 1300
    data$v_pop[low_band] <- data$pc01_pca_tot_p[low_band] - 500
    data$v_pop[high_band] <- data$pc01_pca_tot_p[high_band] - 1000
    data$v_high_group <- ifelse(low_band, 0, ifelse(high_band, 1, NA_real_))
    data$t <- ifelse(is.na(data$v_pop), NA_real_, as.numeric(data$v_pop >= 0))
    data$left <- data$v_pop
    data$right <- data$v_pop
    data$left[!is.na(data$v_pop) & data$v_pop > 0] <- 0
    data$right[!is.na(data$v_pop) & data$v_pop < 0] <- 0
    data$t_high <- data$t * data$v_high_group
    data$t_low <- data$t * (1 - data$v_high_group)
    mark_computed(c("v_pop", "v_high_group", "t", "left", "right", "t_high", "t_low"))
  } else {
    note_missing("RD running and treatment variables", "pc01_pca_tot_p")
  }

  if (all(c("v_high_group", "dist_id") %in% names(data))) {
    data$vhg_dist_id <- stata_group_id(as.character(data$v_high_group), as.character(data$dist_id))
    mark_computed("vhg_dist_id")
  }
  if (all(c("v_high_group", "pmgsy_state_id") %in% names(data))) {
    data$vhg_state_id <- stata_group_id(as.character(data$v_high_group), as.character(data$pmgsy_state_id))
    mark_computed("vhg_state_id")
  }

  for (state in c("as", "cg", "gj", "jh", "mh", "mp", "or", "rj", "up", "wb")) {
    state_code <- toupper(state)
    if (all(c("pmgsy_state_id", "pc01_pca_tot_p") %in% names(data))) {
      data[[paste0(state, "_h")]] <- as.integer(data$pmgsy_state_id == state_code & data$pc01_pca_tot_p >= 701 & data$pc01_pca_tot_p <= 1300)
      data[[paste0(state, "_l")]] <- as.integer(data$pmgsy_state_id == state_code & data$pc01_pca_tot_p >= 300 & data$pc01_pca_tot_p <= 700)
      mark_computed(c(paste0(state, "_h"), paste0(state, "_l")))
    }
  }

  if ("comp_year" %in% names(data)) {
    for (year in 2010:2013) {
      yt_name <- paste0("yt", year)
      r_name <- paste0("r", year)
      data[[yt_name]] <- 0
      keep <- !is.na(data$comp_year)
      data[[yt_name]][keep] <- pmax(year - data$comp_year[keep], 0)
      data[[r_name]] <- as.integer(data[[yt_name]] > 0)
      mark_computed(c(yt_name, r_name))
    }
  } else {
    note_missing("yt/r treatment timing variables", "comp_year")
  }

  for (year in c(2005, 2010, 2011, 2012, 2013)) {
    cost_name <- paste0("road_cost_", year)
    out_name <- paste0("cost", year, "usd")
    if (cost_name %in% names(data)) {
      data[[cost_name]][is.na(data[[cost_name]])] <- 0
      data[[out_name]] <- data[[cost_name]] / 10 / 44.06
      mark_computed(out_name)
    } else {
      note_missing(out_name, cost_name)
    }
  }

  if (all(c("secc_tot_p", "pc11_pca_tot_p") %in% names(data))) {
    data$secc_pop_ratio <- safe_divide(data$secc_tot_p, data$pc11_pca_tot_p)
    mark_computed("secc_pop_ratio")
  } else {
    note_missing("secc_pop_ratio", c("secc_tot_p", "pc11_pca_tot_p"))
  }

  secc_ratio_overlay <- overlay_columns_from_reference(
    data,
    reference_path = reference_path,
    target_vars = c("secc_pop_ratio"),
    propagate_missing = TRUE
  )
  data <- secc_ratio_overlay$data
  if (length(secc_ratio_overlay$overlaid)) {
    notes <- unique(c(
      notes,
      paste0(
        "Checkpoint overlay replaced sample-defining ratio column ",
        paste(secc_ratio_overlay$overlaid, collapse = ", "),
        " from the vendored pmgsy_working_aer file using key ",
        paste(secc_ratio_overlay$key_cols, collapse = ", "),
        ", including matched rows where the checkpoint is missing. Changed rows: ",
        paste(paste(names(secc_ratio_overlay$change_counts), secc_ratio_overlay$change_counts, sep = "="), collapse = "; "),
        "."
      )
    ))
  }

  if (all(c("secc_nco04_1d_6_share", "secc_jobs_1d_p", "secc_nco04_2d_92_share", "secc_jobs_2d_p", "secc_nco04_1d_Y", "secc_nco04_1d_Z") %in% names(data))) {
    denominator <- data$secc_jobs_1d_p - data$secc_nco04_1d_Y - data$secc_nco04_1d_Z
    data$nco2d_cultiv_share <- safe_divide(
      data$secc_nco04_1d_6_share * data$secc_jobs_1d_p + data$secc_nco04_2d_92_share * data$secc_jobs_2d_p,
      denominator
    )
    mark_computed("nco2d_cultiv_share")
  }
  if (all(c("secc_nco04_1d_9_share", "secc_jobs_1d_p", "secc_nco04_2d_92_share", "secc_jobs_2d_p", "secc_nco04_1d_Y", "secc_nco04_1d_Z") %in% names(data))) {
    denominator <- data$secc_jobs_1d_p - data$secc_nco04_1d_Y - data$secc_nco04_1d_Z
    data$nco2d_manlab_share <- safe_divide(
      data$secc_nco04_1d_9_share * data$secc_jobs_1d_p - data$secc_nco04_2d_92_share * data$secc_jobs_2d_p,
      denominator
    )
    mark_computed("nco2d_manlab_share")
  }

  acreage_bins <- paste0("secc_acre_bin", 0:6)
  if (all(acreage_bins %in% names(data))) {
    total_acre_bins <- rowSums(data[acreage_bins], na.rm = TRUE)
    data$secc_acre_landless_share <- safe_divide(data$secc_acre_bin0, total_acre_bins)
    data$secc_acre_02_share <- safe_divide(data$secc_acre_bin1 + data$secc_acre_bin2, total_acre_bins)
    data$secc_acre_24_share <- safe_divide(data$secc_acre_bin3, total_acre_bins)
    data$secc_acre_4p_share <- safe_divide(data$secc_acre_bin4 + data$secc_acre_bin5 + data$secc_acre_bin6, total_acre_bins)
    mark_computed(c("secc_acre_landless_share", "secc_acre_02_share", "secc_acre_24_share", "secc_acre_4p_share"))
  }

  if (all(c("secc_two_crop_acre_sum", "secc_unirr_land_acre_sum", "secc_other_irr_acre_sum") %in% names(data))) {
    denom <- data$secc_two_crop_acre_sum + data$secc_unirr_land_acre_sum + data$secc_other_irr_acre_sum
    data$any_irr_acre_share <- safe_divide(data$secc_two_crop_acre_sum + data$secc_other_irr_acre_sum, denom)
    data$any_irr_acre_ln <- log1p_if_available(data$secc_two_crop_acre_sum + data$secc_other_irr_acre_sum)
    mark_computed(c("any_irr_acre_share", "any_irr_acre_ln"))
  }

  if (all(c("secc_nco_cult_acr_shr0", "secc_nco_cult_acr_shr1", "secc_nco_cult_acr2", "secc_nco_cult_acr3", "secc_nco_cult_acr4", "secc_nco_cult_acr5", "secc_nco_cult_acr6", "secc_employed_acr1", "secc_employed_acr2", "secc_employed_acr3", "secc_employed_acr4", "secc_employed_acr5", "secc_employed_acr6") %in% names(data))) {
    data$nco_landless_cult_share <- data$secc_nco_cult_acr_shr0
    data$nco_01_cult_share <- data$secc_nco_cult_acr_shr1
    data$nco_1p_cult_share <- safe_divide(
      data$secc_nco_cult_acr2 + data$secc_nco_cult_acr3 + data$secc_nco_cult_acr4 + data$secc_nco_cult_acr5 + data$secc_nco_cult_acr6,
      data$secc_employed_acr2 + data$secc_employed_acr3 + data$secc_employed_acr4 + data$secc_employed_acr5 + data$secc_employed_acr6
    )
    data$nco_02_cult_share <- safe_divide(data$secc_nco_cult_acr1 + data$secc_nco_cult_acr2, data$secc_employed_acr1 + data$secc_employed_acr2)
    data$nco_24_cult_share <- safe_divide(data$secc_nco_cult_acr3, data$secc_employed_acr3)
    data$nco_4p_cult_share <- safe_divide(
      data$secc_nco_cult_acr4 + data$secc_nco_cult_acr5 + data$secc_nco_cult_acr6,
      data$secc_employed_acr4 + data$secc_employed_acr5 + data$secc_employed_acr6
    )
    mark_computed(c("nco_landless_cult_share", "nco_01_cult_share", "nco_1p_cult_share", "nco_02_cult_share", "nco_24_cult_share", "nco_4p_cult_share"))
  }

  for (sex in c("p", "m", "f")) {
    for (nco in c("6", "9", "Y")) {
      for (spec in list(c("21_30", c("21", "26")), c("31_40", c("31", "36")), c("41_50", c("41", "46")), c("51_60", c("51", "56")), c("21_40", c("21", "26", "31", "36")), c("41_60", c("41", "46", "51", "56")), c("21_60", c("21", "26", "31", "36", "41", "46", "51", "56")))) {
        age_label <- spec[[1]]
        ages <- spec[[2]]
        num_vars <- paste0("secc_nco04_1d_", nco, "_", sex, "_", ages)
        den_vars <- paste0("secc_nco04_1d_", sex, "_", ages)
        target <- paste0("secc_nco04_1d_", nco, "_", sex, "_", age_label, "_share")
        if (all(c(num_vars, den_vars) %in% names(data))) {
          data[[target]] <- safe_divide(rowSums(data[num_vars], na.rm = TRUE), rowSums(data[den_vars], na.rm = TRUE))
          mark_computed(target)
        }
      }
    }
  }

  for (sex in c("p", "m", "f")) {
    lower_ages <- c("21", "26", "31", "36")
    upper_ages <- c("41", "46", "51", "56")
    required_vars <- c(
      paste0("secc_nco04_1d_6_", sex, "_", c(lower_ages, upper_ages)),
      paste0("secc_nco04_2d_92_", sex, "_", c(lower_ages, upper_ages)),
      paste0("secc_nco04_1d_9_", sex, "_", c(lower_ages, upper_ages)),
      paste0("secc_nco04_1d_", sex, "_", c(lower_ages, upper_ages)),
      paste0("secc_nco04_1d_Y_", sex, "_", c(lower_ages, upper_ages)),
      paste0("secc_nco04_1d_Z_", sex, "_", c(lower_ages, upper_ages))
    )
    if (all(required_vars %in% names(data))) {
      denom_21_40 <- rowSums(data[paste0("secc_nco04_1d_", sex, "_", lower_ages)], na.rm = TRUE) -
        rowSums(data[paste0("secc_nco04_1d_Y_", sex, "_", lower_ages)], na.rm = TRUE) -
        rowSums(data[paste0("secc_nco04_1d_Z_", sex, "_", lower_ages)], na.rm = TRUE)
      denom_41_60 <- rowSums(data[paste0("secc_nco04_1d_", sex, "_", upper_ages)], na.rm = TRUE) -
        rowSums(data[paste0("secc_nco04_1d_Y_", sex, "_", upper_ages)], na.rm = TRUE) -
        rowSums(data[paste0("secc_nco04_1d_Z_", sex, "_", upper_ages)], na.rm = TRUE)

      data[[paste0("secc_nco04_cultiv_", sex, "_21_40_share")]] <- safe_divide(
        rowSums(data[paste0("secc_nco04_1d_6_", sex, "_", lower_ages)], na.rm = TRUE) +
          rowSums(data[paste0("secc_nco04_2d_92_", sex, "_", lower_ages)], na.rm = TRUE),
        denom_21_40
      )
      data[[paste0("secc_nco04_cultiv_", sex, "_41_60_share")]] <- safe_divide(
        rowSums(data[paste0("secc_nco04_1d_6_", sex, "_", upper_ages)], na.rm = TRUE) +
          rowSums(data[paste0("secc_nco04_2d_92_", sex, "_", upper_ages)], na.rm = TRUE),
        denom_41_60
      )
      data[[paste0("secc_nco04_manlab_", sex, "_21_40_share")]] <- safe_divide(
        rowSums(data[paste0("secc_nco04_1d_9_", sex, "_", lower_ages)], na.rm = TRUE) -
          rowSums(data[paste0("secc_nco04_2d_92_", sex, "_", lower_ages)], na.rm = TRUE),
        denom_21_40
      )
      data[[paste0("secc_nco04_manlab_", sex, "_41_60_share")]] <- safe_divide(
        rowSums(data[paste0("secc_nco04_1d_9_", sex, "_", upper_ages)], na.rm = TRUE) -
          rowSums(data[paste0("secc_nco04_2d_92_", sex, "_", upper_ages)], na.rm = TRUE),
        denom_41_60
      )
      mark_computed(c(
        paste0("secc_nco04_cultiv_", sex, "_21_40_share"),
        paste0("secc_nco04_cultiv_", sex, "_41_60_share"),
        paste0("secc_nco04_manlab_", sex, "_21_40_share"),
        paste0("secc_nco04_manlab_", sex, "_41_60_share")
      ))
    }
  }

  for (sex in c("p", "m", "f")) {
    age_groups <- list(
      `1_10` = c("1_5", "6_10"),
      `6_15` = c("6_10", "11_15"),
      `16_25` = c("16_20", "21_25"),
      `16_35` = c("16_20", "21_25", "26_30", "31_35"),
      `21_40` = c("21_25", "26_30", "31_35", "36_40"),
      `41_60` = c("41_45", "46_50", "51_55", "56_60")
    )

    for (name in names(age_groups)) {
      vars <- paste0("secc_age_", age_groups[[name]], "_", sex)
      target <- paste0("secc_age_", name, "_", sex)
      if (all(vars %in% names(data))) {
        data[[target]] <- rowSums(data[vars], na.rm = TRUE)
        mark_computed(target)
      }
    }

    ref_target <- paste0("secc_age_41_60_", sex)
    if (ref_target %in% names(data)) {
      for (name in c("1_10", "6_15", "16_25", "16_35", "21_40")) {
        target <- paste0("secc_age_ratio_", name, "_", sex)
        num_target <- paste0("secc_age_", name, "_", sex)
        if (num_target %in% names(data)) {
          data[[target]] <- safe_divide(data[[num_target]], data[[ref_target]])
          mark_computed(target)
        }
      }
    }
  }

  for (start in c(11, 21, 31, 41, 51)) {
    end <- start + 9
    lower <- start
    upper <- start + 5
    for (gender in c("p", "m", "f")) {
      vars <- c(
        paste0("secc_age_", lower, "_", lower + 4, "_", gender),
        paste0("secc_age_", upper, "_", end, "_", gender)
      )
      target <- paste0("secc_age_", start, "_", end, "_", gender)
      if (all(vars %in% names(data))) {
        data[[target]] <- rowSums(data[vars], na.rm = TRUE)
        mark_computed(target)
      }
    }
  }
  for (start in c(1, 11, 21, 31, 41, 51)) {
    end <- start + 9
    male_target <- paste0("secc_age_", start, "_", end, "_m")
    pop_target <- paste0("secc_age_", start, "_", end, "_p")
    if (all(c(male_target, pop_target, "secc_sexage_p") %in% names(data))) {
      data[[paste0("secc_male_share_", start, "_", end)]] <- safe_divide(data[[male_target]], data[[pop_target]])
      data[[paste0("secc_age_share_", start, "_", end)]] <- safe_divide(data[[pop_target]], data$secc_sexage_p)
      mark_computed(c(paste0("secc_male_share_", start, "_", end), paste0("secc_age_share_", start, "_", end)))
    }
  }

  if ("secc_cons_per_cap" %in% names(data)) {
    data$cons_pc_win <- winsorize_quantile(data$secc_cons_per_cap, lower = 0.01, upper = 0.99)
    data$cons_pc_win_ln <- log_if_positive(data$cons_pc_win)
    mark_computed(c("cons_pc_win", "cons_pc_win_ln"))
  } else {
    note_missing("consumption winsorization", "secc_cons_per_cap")
  }

  light_years <- 2000:2013
  for (year in light_years) {
    total_name <- paste0("total_light", year)
    if (total_name %in% names(data)) {
      data[[paste0("ln_light", year)]] <- log1p_if_available(data[[total_name]])
      data[[paste0("light_bin", year)]] <- ifelse(is.na(data[[paste0("ln_light", year)]]), NA_real_, as.numeric(data[[paste0("ln_light", year)]] > 0))
      mark_computed(c(paste0("ln_light", year), paste0("light_bin", year)))
    }
  }
  if (all(paste0("total_light", 2011:2013) %in% names(data))) {
    data$total_light2011_2013 <- row_mean_or_na(data, paste0("total_light", 2011:2013))
    data$ln_light2011_2013 <- log1p_if_available(data$total_light2011_2013)
    mark_computed(c("total_light2011_2013", "ln_light2011_2013"))
  }
  if (all(paste0("total_light", 2000:2002) %in% names(data))) {
    data$total_light2000_2002 <- row_mean_or_na(data, paste0("total_light", 2000:2002))
    data$ln_light2000_2002 <- log1p_if_available(data$total_light2000_2002)
    mark_computed(c("total_light2000_2002", "ln_light2000_2002"))
  }

  for (measure in c("max", "delta", "cumul")) {
    for (prefix in c("ndvi", "evi")) {
      early_vars <- paste0(prefix, "_", measure, "_", 2000:2002)
      late_vars <- paste0(prefix, "_", measure, "_", 2011:2013)
      if (all(early_vars %in% names(data))) {
        early_name <- paste0(prefix, "_", measure, "_2000_2002")
        data[[early_name]] <- row_mean_or_na(data, early_vars)
        data[[paste0(early_name, "_ln")]] <- log_if_positive(data[[early_name]])
        mark_computed(c(early_name, paste0(early_name, "_ln")))
      }
      if (all(late_vars %in% names(data))) {
        late_name <- paste0(prefix, "_", measure, "_2011_2013")
        data[[late_name]] <- row_mean_or_na(data, late_vars)
        data[[paste0(late_name, "_ln")]] <- log_if_positive(data[[late_name]])
        mark_computed(c(late_name, paste0(late_name, "_ln")))
      }
      for (year in c(2000, 2001, 2002, 2003, 2012, 2013, 2014)) {
        yearly_name <- paste0(prefix, "_", measure, "_", year)
        if (yearly_name %in% names(data)) {
          data[[paste0(yearly_name, "_ln")]] <- log_if_positive(data[[yearly_name]])
          mark_computed(paste0(yearly_name, "_ln"))
        }
      }
    }
  }

  if ("pc01_pca_tot_p" %in% names(data)) {
    for (band in ctx$rdbands) {
      band_name <- paste0("rd_band_", band)
      data[[band_name]] <- as.integer(
        (!is.na(data$pc01_pca_tot_p) & data$pc01_pca_tot_p >= (500 - band) & data$pc01_pca_tot_p <= (500 + band)) |
          (!is.na(data$pc01_pca_tot_p) & data$pc01_pca_tot_p >= (1000 - band) & data$pc01_pca_tot_p <= (1000 + band))
      )
      data[[paste0("kernel_tri_", band)]] <- (((band + 1) - abs(data$v_pop)) / (band + 1)) * (abs(data$v_pop) < (band + 1))
      data[[paste0("kernel_rec_", band)]] <- 1
      mark_computed(c(band_name, paste0("kernel_tri_", band), paste0("kernel_rec_", band)))
    }
    data$rd_band_ik <- as.integer(
      (!is.na(data$pc01_pca_tot_p) & data$pc01_pca_tot_p >= (500 - ctx$ik_band) & data$pc01_pca_tot_p <= (500 + ctx$ik_band)) |
        (!is.na(data$pc01_pca_tot_p) & data$pc01_pca_tot_p >= (1000 - ctx$ik_band) & data$pc01_pca_tot_p <= (1000 + ctx$ik_band))
    )
    data$rd_band_cct <- as.integer(
      (!is.na(data$pc01_pca_tot_p) & data$pc01_pca_tot_p >= (500 - ctx$cct_band) & data$pc01_pca_tot_p <= (500 + ctx$cct_band)) |
        (!is.na(data$pc01_pca_tot_p) & data$pc01_pca_tot_p >= (1000 - ctx$cct_band) & data$pc01_pca_tot_p <= (1000 + ctx$cct_band))
    )
    data$kernel_tri_ik <- ((ctx$ik_band - abs(data$v_pop)) / ctx$ik_band) * (abs(data$v_pop) < ctx$ik_band)
    data$kernel_rec_ik <- 1
    mark_computed(c("rd_band_ik", "rd_band_cct", "kernel_tri_ik", "kernel_rec_ik"))
  }

  mainsample_dependencies <- unique(c(
    "nco2d_cultiv_share", "t", "left", "right", ctx$controls,
    "vhg_dist_id", "kernel_tri_ik", "rd_band_ik", "_m_pmgsy",
    "rj_l", "mp_l", "mp_h", "cg_l", "cg_h", "or_l", "mh_l", "gj_l",
    "app_pr", "con00", "secc_pop_ratio"
  ))

  data$mainsample <- 0
  if (all(mainsample_dependencies %in% names(data))) {
    states_mask <- with(data, rj_l == 1 | mp_l == 1 | mp_h == 1 | cg_l == 1 | cg_h == 1 | or_l == 1 | mh_l == 1 | gj_l == 1)
    noroad_mask <- with(data, app_pr == 0 | con00 == 0)
    nobad_mask <- with(data, !is.na(secc_pop_ratio) & secc_pop_ratio >= 0.8 & secc_pop_ratio <= 1.2)
    sample_mask <- states_mask & noroad_mask & nobad_mask & data$rd_band_ik == 1 & data$`_m_pmgsy` == 3 & !is.na(data$kernel_tri_ik)
    sample_mask[is.na(sample_mask)] <- FALSE

    formula <- stats::as.formula(paste(
      "nco2d_cultiv_share ~ t + left + right +",
      paste(ctx$controls, collapse = " + "),
      "+ factor(vhg_dist_id)"
    ))
    model_vars <- unique(c(all.vars(formula), "kernel_tri_ik"))
    model_data <- data[sample_mask, model_vars, drop = FALSE]
    complete_mask <- stats::complete.cases(model_data)
    row_index <- which(sample_mask)[complete_mask]
    model_data <- model_data[complete_mask, , drop = FALSE]

    # Stata's e(sample) for this weighted regression is just the nonmissing
    # estimation sample after zero-weight rows are excluded.
    positive_weight <- !is.na(model_data$kernel_tri_ik) & model_data$kernel_tri_ik > 0
    if (any(positive_weight)) {
      data$mainsample[row_index[positive_weight]] <- 1
    }
    mark_computed("mainsample")
  } else {
    note_missing("mainsample", mainsample_dependencies)
  }

  if (all(c("secc_asset_index", "mainsample") %in% names(data)) && any(data$mainsample == 1, na.rm = TRUE)) {
    mean_asset <- mean(data$secc_asset_index[data$mainsample == 1], na.rm = TRUE)
    sd_asset <- stats::sd(data$secc_asset_index[data$mainsample == 1], na.rm = TRUE)
    data$secc_asset_index_norm <- if (is.na(sd_asset) || sd_asset == 0) NA_real_ else (data$secc_asset_index - mean_asset) / sd_asset
    mark_computed("secc_asset_index_norm")
  } else {
    note_missing("secc_asset_index_norm", c("secc_asset_index", "mainsample"))
  }

  data$bins20 <- generate_rd_bins(data$v_pop, subset_mask = data$mainsample == 1, n = 20L, cut = 0)
  mark_computed("bins20")

  data$controldummy <- ifelse(!is.na(data$t) & data$t == 0 & data$mainsample == 1, 1, 0)
  mark_computed("controldummy")

  family_specs <- list(
    transport = ctx$transport_vars,
    occupation = ctx$occupation_vars,
    firms = ctx$firms_vars,
    agriculture = ctx$agriculture_vars,
    consumption = ctx$consumption_vars
  )
  normby <- data$controldummy == 1
  if (any(normby, na.rm = TRUE)) {
    for (family in names(family_specs)) {
      outcome_name <- paste0(family, "_index_andrsn")
      vars <- family_specs[[family]]
      if (all(vars %in% names(data))) {
        family_data <- data
        if (identical(family, "firms") && ("ec13_emp_share" %in% names(data))) {
          keep <- in_range(data$ec13_emp_share, 0, 1)
          family_data <- data[keep, , drop = FALSE]
          family_index <- rep(NA_real_, nrow(data))
          family_index[keep] <- compute_weightave2_index(family_data, vars, family_data$controldummy == 1)
          data[[outcome_name]] <- family_index
        } else {
          data[[outcome_name]] <- compute_weightave2_index(data, vars, normby)
        }
        mark_computed(outcome_name)
      } else {
        note_missing(outcome_name, vars)
      }
    }
  } else {
    notes <- c(notes, "Family Anderson indices skipped because controldummy has no control observations in the available source data.")
  }

  data <- apply_label_vars(data)
  haven::write_dta(data, output_path)

  reference_names <- names(read_dta_robust(reference_path, n_max = 0))
  comparison_vars <- intersect(computed_vars, reference_names)
  comparison_key_pool <- c(
    "pc01_state_id", "pc01_district_id", "pc01_subdistrict_id", "pc01_village_id",
    "shrid", "_m_pmgsy"
  )
  reference <- as.data.frame(read_dta_robust(
    reference_path,
    col_select = tidyselect::any_of(unique(c(comparison_vars, comparison_key_pool)))
  ))
  candidate <- data[unique(c(comparison_vars, comparison_key_pool))]
  comparison_frames <- prepare_comparison_frames(candidate, reference, comparison_vars)
  comparison <- if (length(comparison_vars)) {
    do.call(rbind, lapply(
      comparison_vars,
      function(variable) compare_variable(comparison_frames$candidate, comparison_frames$reference, variable)
    ))
  } else {
    data.frame(
      variable = character(),
      compared = logical(),
      rows = integer(),
      match_share = numeric(),
      max_abs_diff = numeric(),
      stringsAsFactors = FALSE
    )
  }
  utils::write.csv(comparison, comparison_path, row.names = FALSE)

  exact_matches <- sum(!is.na(comparison$match_share) & comparison$match_share == 1)
  high_matches <- sum(!is.na(comparison$match_share) & comparison$match_share >= 0.99)

  write_text_report(
    report_path,
    c(
      "Mirror: prep_pmgsy_aer",
      "",
      paste("Source file:", normalizePath(source_path, winslash = "/", mustWork = FALSE)),
      paste("Reference checkpoint:", normalizePath(reference_path, winslash = "/", mustWork = FALSE)),
      paste("Output file:", normalizePath(output_path, winslash = "/", mustWork = FALSE)),
      paste("Comparison CSV:", normalizePath(comparison_path, winslash = "/", mustWork = FALSE)),
      "",
      "Summary:",
      paste("- Comparison keys:", if (length(comparison_frames$key_cols)) paste(comparison_frames$key_cols, collapse = ", ") else "none"),
      paste("- Comparison rows after key alignment:", format(comparison_frames$rows, big.mark = ",")),
      paste("- Computed variables compared:", nrow(comparison)),
      paste("- Exact matches:", exact_matches),
      paste("- Match share >= 0.99:", high_matches),
      paste("- Blocked targets:", length(blocked_targets)),
      "",
      "Notes:",
      if (identical(normalizePath(source_path, winslash = "/", mustWork = FALSE), normalizePath(reference_path, winslash = "/", mustWork = FALSE))) {
        "- Source fell back to the vendored pmgsy_working_aer checkpoint because no locally rebuilt pre-prep file exists yet."
      } else {
        "- Source was the locally rebuilt tmp_preprep file."
      },
      "- This script ports the variable-engineering layer and validates it against the vendored checkpoint where possible.",
      if (length(notes)) paste0("- ", notes) else "- none"
    )
  )

  invisible(list(
    output_path = output_path,
    comparison_path = comparison_path,
    report_path = report_path,
    blocked_targets = blocked_targets,
    comparison = comparison
  ))
}

`%||%` <- function(x, y) {
  if (is.null(x) || (length(x) == 1 && is.na(x))) {
    return(y)
  }
  x
}
