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

resolve_existing_path <- function(paths, description) {
  existing <- unique(paths[file.exists(paths)])
  if (!length(existing)) {
    stop("Missing required file for ", description, ".", call. = FALSE)
  }
  existing[[1]]
}

keep_first_by_keys <- function(data, key_cols) {
  dt <- data.table::as.data.table(data.table::copy(data))
  dt <- unique(dt)
  data.table::setorderv(dt, key_cols)
  unique(dt, by = key_cols)
}

col_or_na_character <- function(data, col_name) {
  dt <- data.table::as.data.table(data)
  if (col_name %in% names(dt)) {
    return(as.character(dt[[col_name]]))
  }
  rep(NA_character_, nrow(dt))
}

col_or_na_integer <- function(data, col_name) {
  dt <- data.table::as.data.table(data)
  if (col_name %in% names(dt)) {
    return(as.integer(as.character(dt[[col_name]])))
  }
  rep(NA_integer_, nrow(dt))
}

collapse_key_with_preferences <- function(key_dt, preferred_dt, key_col, match_cols) {
  key_dt <- data.table::as.data.table(data.table::copy(key_dt))
  key_dt <- unique(key_dt)
  if (!nrow(key_dt)) {
    return(key_dt)
  }

  if (!is.null(preferred_dt) && nrow(preferred_dt)) {
    preferred_dt <- data.table::as.data.table(data.table::copy(preferred_dt))
    match_cols <- intersect(match_cols, intersect(names(key_dt), names(preferred_dt)))
    pref_cols <- unique(c(key_col, match_cols))
    preferred_dt <- unique(preferred_dt[, ..pref_cols])
    preferred_dt[, `__proxy_pref` := 1L]

    harmonized <- harmonize_join_keys(key_dt, preferred_dt, pref_cols)
    key_dt <- harmonized$master
    preferred_dt <- harmonized$using

    key_dt <- merge(
      key_dt,
      preferred_dt,
      by = pref_cols,
      all.x = TRUE
    )
    key_dt[, `__proxy_pref` := data.table::fcoalesce(`__proxy_pref`, 0L)]
    data.table::setorderv(key_dt, c(key_col, "__proxy_pref"), order = c(1L, -1L))
    key_dt <- unique(key_dt, by = key_col)
    key_dt[, `__proxy_pref` := NULL]
    return(key_dt)
  }

  keep_first_by_keys(key_dt, key_col)
}

drop_duplicate_groups <- function(data, key_cols) {
  dt <- data.table::as.data.table(data.table::copy(data))
  dt <- unique(dt)
  counts <- dt[, .N, by = key_cols]
  unique_keys <- counts[N == 1, ..key_cols]
  if (!nrow(unique_keys)) {
    return(dt[0])
  }
  dt[unique_keys, on = key_cols]
}

anti_join_dt <- function(x, y, by) {
  x_dt <- data.table::as.data.table(data.table::copy(x))
  y_dt <- unique(data.table::as.data.table(data.table::copy(y))[, ..by])

  if (!nrow(y_dt)) {
    return(x_dt)
  }

  x_dt[!y_dt, on = by]
}

year_from_date <- function(x) {
  x_date <- as.Date(x)
  out <- rep(NA_integer_, length(x_date))
  keep <- !is.na(x_date)
  out[keep] <- as.integer(format(x_date[keep], "%Y"))
  out
}

safe_min_numeric <- function(x) {
  if (all(is.na(x))) {
    return(NA_real_)
  }
  min(x, na.rm = TRUE)
}

safe_min_integer <- function(x) {
  out <- safe_min_numeric(x)
  if (is.na(out)) {
    return(NA_integer_)
  }
  as.integer(out)
}

safe_max_numeric <- function(x) {
  if (all(is.na(x))) {
    return(NA_real_)
  }
  max(x, na.rm = TRUE)
}

safe_max_integer <- function(x) {
  out <- safe_max_numeric(x)
  if (is.na(out)) {
    return(NA_integer_)
  }
  as.integer(out)
}

row_min_integer <- function(...) {
  inputs <- list(...)
  if (!length(inputs)) {
    return(integer())
  }

  numeric_inputs <- lapply(inputs, function(x) as.numeric(x))
  out <- do.call(pmin, c(numeric_inputs, list(na.rm = TRUE)))
  out[is.infinite(out)] <- NA_real_
  as.integer(out)
}

row_coalesce_numeric <- function(...) {
  inputs <- list(...)
  if (!length(inputs)) {
    return(numeric())
  }

  out <- rep(NA_real_, length(inputs[[1]]))
  for (x in inputs) {
    out <- data.table::fcoalesce(out, as.numeric(x))
  }
  out
}

safe_min_date <- function(x) {
  x_date <- as.Date(x)
  if (all(is.na(x_date))) {
    return(as.Date(NA))
  }
  min(x_date, na.rm = TRUE)
}

merge_keep_match_only <- function(master, using, by, indicator_name, using_cols = setdiff(names(using), by)) {
  master_dt <- data.table::as.data.table(data.table::copy(master))
  overlap_cols <- intersect(using_cols, setdiff(names(master_dt), by))
  using_cols <- setdiff(using_cols, overlap_cols)
  using_dt <- keep_first_by_keys(
    data.table::as.data.table(using)[, c(by, using_cols), with = FALSE],
    by
  )
  harmonized <- harmonize_join_keys(master_dt, using_dt, by)
  out <- merge(
    harmonized$master,
    harmonized$using,
    by = by,
    all = FALSE
  )
  out[, (indicator_name) := 3L]
  out
}

merge_keep_master <- function(master, using, by, indicator_name, using_cols = setdiff(names(using), by)) {
  master_dt <- data.table::as.data.table(data.table::copy(master))
  overlap_cols <- intersect(using_cols, setdiff(names(master_dt), by))
  using_cols <- setdiff(using_cols, overlap_cols)
  using_dt <- keep_first_by_keys(
    data.table::as.data.table(using)[, c(by, using_cols), with = FALSE],
    by
  )
  harmonized <- harmonize_join_keys(master_dt, using_dt, by)
  using_dt <- harmonized$using
  using_dt[, `__matched` := 1L]
  out <- merge(
    harmonized$master,
    using_dt,
    by = by,
    all.x = TRUE
  )
  out[, (indicator_name) := ifelse(!is.na(`__matched`), 3L, 1L)]
  out[, `__matched` := NULL]
  out
}

assert_stata_safe_names <- function(data, context) {
  bad <- names(data)[grepl("[.]", names(data))]
  if (length(bad)) {
    stop(
      context,
      " contains Stata-illegal column names: ",
      paste(bad, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

is_integerish_vector <- function(x) {
  vals <- as.character(x)
  vals <- vals[!is.na(vals) & nzchar(vals)]
  if (!length(vals)) {
    return(TRUE)
  }
  all(grepl("^-?[0-9]+$", vals))
}

harmonize_join_keys <- function(master, using, by) {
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
    } else if (is_integerish_vector(mx) && is_integerish_vector(ux)) {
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

build_pmgsy_village_master <- function(pmgsy_2015_path, match_path) {
  pmgsy_keep <- c(
    "hl2_state_name", "hl2_district_name", "hl2_block_name", "hl2_village_name",
    "hl2_hab_pop", "hl2_connectivity_2000", "hl2_electrified", "hl2_bus",
    "hl2_telephone", "hl2_telephone_connection", "hl2_dispensary", "hl2_health_services",
    "hl2_school_primary", "hl2_school_middle", "hl2_school_high",
    "hl2_school_intermediate", "hl2_college", "hl2_panchayat_hq", "hl2_mcw_center",
    "hl2_phcs", "hl2_veternary_hospital", "hl2_telegraph_office", "hl2_railway",
    "dvw2_date_completion", "year_sanctioned", "pr2_date_award", "sp2_length_pavement",
    "sp2_new", "dvw2_payment_total"
  )
  pmgsy <- data.table::as.data.table(read_dta_robust(
    pmgsy_2015_path,
    col_select = tidyselect::any_of(pmgsy_keep)
  ))
  pmgsy[, hl2_pop := hl2_hab_pop]
  if (!("hl2_telephone" %in% names(pmgsy)) && ("hl2_telephone_connection" %in% names(pmgsy))) {
    pmgsy[, hl2_telephone := hl2_telephone_connection]
  }
  pmgsy[, comp_year_row := year_from_date(dvw2_date_completion)]
  pmgsy[, award_date_valid := as.Date(pr2_date_award)]
  pmgsy[!(year_from_date(award_date_valid) %in% 2000:2015), award_date_valid := as.Date(NA)]
  pmgsy[, hl2_pop0 := data.table::fcoalesce(as.numeric(hl2_pop), 0)]
  pmgsy[, dvw2_payment_total0 := data.table::fcoalesce(as.numeric(dvw2_payment_total), 0)]
  pmgsy[, sp2_length_2012_value := data.table::fifelse(comp_year_row <= 2011, as.numeric(sp2_length_pavement), NA_real_)]

  group_cols <- c("hl2_state_name", "hl2_district_name", "hl2_block_name", "hl2_village_name")

  service_vars <- c(
    "hl2_pop", "hl2_electrified", "hl2_bus", "hl2_telephone", "hl2_dispensary",
    "hl2_health_services", "hl2_school_primary", "hl2_school_middle", "hl2_school_high",
    "hl2_school_intermediate", "hl2_college", "hl2_panchayat_hq", "hl2_mcw_center",
    "hl2_phcs", "hl2_veternary_hospital", "hl2_telegraph_office", "hl2_railway"
  )

  cutoff_years <- c(2005L, 2010L, 2011L, 2012L, 2013L)
  for (cutoff in cutoff_years) {
    built_col <- paste0("built_", cutoff)
    built_new_col <- paste0("built_new_", cutoff)
    pop_col <- paste0("pop_benefited_", cutoff)
    cost_col <- paste0("road_cost_", cutoff)
    pop_new_col <- paste0("pop_benefited_new_", cutoff)
    cost_new_col <- paste0("road_cost_new_", cutoff)

    pmgsy[, (built_col) := as.integer(!is.na(comp_year_row) & comp_year_row < cutoff)]
    pmgsy[, (built_new_col) := as.integer(get(built_col) == 1L & sp2_new == 1)]
    pmgsy[, (pop_col) := get(built_col) * hl2_pop0]
    pmgsy[, (cost_col) := get(built_col) * dvw2_payment_total0]
    pmgsy[, (pop_new_col) := get(built_new_col) * hl2_pop0]
    pmgsy[, (cost_new_col) := get(built_new_col) * dvw2_payment_total0]
  }

  service_summary <- pmgsy[, lapply(.SD, safe_max_numeric), by = group_cols, .SDcols = service_vars]
  data.table::setnames(service_summary, service_vars, paste0(service_vars, "_max"))

  road_summary <- pmgsy[, .(
    road_new = safe_max_integer(sp2_new),
    comp_year = safe_min_integer(comp_year_row),
    comp_date = safe_min_date(dvw2_date_completion),
    award_date = safe_min_date(award_date_valid),
    sanc_year = safe_min_integer(year_sanctioned),
    hab_count = as.integer(.N),
    sp2_length_2012_min = safe_min_numeric(sp2_length_2012_value),
    hl2_conn2000_max = safe_max_numeric(hl2_connectivity_2000),
    hl2_conn2000_min = safe_min_numeric(hl2_connectivity_2000),
    road_count_2005 = sum(built_2005, na.rm = TRUE),
    road_count_2010 = sum(built_2010, na.rm = TRUE),
    road_count_2011 = sum(built_2011, na.rm = TRUE),
    road_count_2012 = sum(built_2012, na.rm = TRUE),
    road_count_2013 = sum(built_2013, na.rm = TRUE),
    pop_benefited_2005 = sum(pop_benefited_2005, na.rm = TRUE),
    pop_benefited_2010 = sum(pop_benefited_2010, na.rm = TRUE),
    pop_benefited_2011 = sum(pop_benefited_2011, na.rm = TRUE),
    pop_benefited_2012 = sum(pop_benefited_2012, na.rm = TRUE),
    pop_benefited_2013 = sum(pop_benefited_2013, na.rm = TRUE),
    road_cost_2005 = sum(road_cost_2005, na.rm = TRUE),
    road_cost_2010 = sum(road_cost_2010, na.rm = TRUE),
    road_cost_2011 = sum(road_cost_2011, na.rm = TRUE),
    road_cost_2012 = sum(road_cost_2012, na.rm = TRUE),
    road_cost_2013 = sum(road_cost_2013, na.rm = TRUE),
    road_count_new_2005 = sum(built_new_2005, na.rm = TRUE),
    road_count_new_2010 = sum(built_new_2010, na.rm = TRUE),
    road_count_new_2011 = sum(built_new_2011, na.rm = TRUE),
    road_count_new_2012 = sum(built_new_2012, na.rm = TRUE),
    road_count_new_2013 = sum(built_new_2013, na.rm = TRUE),
    pop_benefited_new_2005 = sum(pop_benefited_new_2005, na.rm = TRUE),
    pop_benefited_new_2010 = sum(pop_benefited_new_2010, na.rm = TRUE),
    pop_benefited_new_2011 = sum(pop_benefited_new_2011, na.rm = TRUE),
    pop_benefited_new_2012 = sum(pop_benefited_new_2012, na.rm = TRUE),
    pop_benefited_new_2013 = sum(pop_benefited_new_2013, na.rm = TRUE),
    road_cost_new_2005 = sum(road_cost_new_2005, na.rm = TRUE),
    road_cost_new_2010 = sum(road_cost_new_2010, na.rm = TRUE),
    road_cost_new_2011 = sum(road_cost_new_2011, na.rm = TRUE),
    road_cost_new_2012 = sum(road_cost_new_2012, na.rm = TRUE),
    road_cost_new_2013 = sum(road_cost_new_2013, na.rm = TRUE)
  ), by = group_cols]

  pmgsy_summary <- merge(service_summary, road_summary, by = group_cols, all = TRUE)
  temp_cols <- c(
    "hl2_pop0", "dvw2_payment_total0", "sp2_length_2012_value",
    as.vector(rbind(
      paste0("built_", cutoff_years),
      paste0("built_new_", cutoff_years),
      paste0("pop_benefited_", cutoff_years),
      paste0("road_cost_", cutoff_years),
      paste0("pop_benefited_new_", cutoff_years),
      paste0("road_cost_new_", cutoff_years)
    ))
  )
  pmgsy[, (temp_cols) := NULL]

  match_dt <- data.table::as.data.table(read_dta_robust(match_path))
  match_dt <- keep_first_by_keys(
    match_dt[, .(
      hl2_state_name,
      hl2_district_name,
      hl2_block_name,
      hl2_village_name,
      pc01_state_id,
      pc01_district_id,
      pc01_block_id,
      pc01_village_id,
      match_flag
    )],
    group_cols
  )
  match_dt[, `__pc01_match` := 1L]

  master <- merge(
    pmgsy_summary,
    match_dt,
    by = group_cols,
    all.x = TRUE
  )
  master[, `_m_pc01_hl2` := ifelse(!is.na(`__pc01_match`), 3L, 1L)]
  master[, `__pc01_match` := NULL]
  master <- master[is.na(sanc_year) | is.na(comp_year) | sanc_year <= comp_year]

  list(
    master = master,
    master_fm = master[`_m_pc01_hl2` != 1L]
  )
}

build_pmgsy_proxy_fallback <- function(proxy_path, key_filter = NULL, require_signal = TRUE) {
  if (!file.exists(proxy_path)) {
    return(data.table::data.table())
  }

  proxy <- data.table::as.data.table(read_dta_robust(proxy_path))
  required_cols <- c("pc01_state_id", "pc01_village_id")
  if (!all(required_cols %in% names(proxy))) {
    return(data.table::data.table())
  }

  if (!is.null(key_filter) && nrow(key_filter)) {
    filter_dt <- data.table::as.data.table(data.table::copy(key_filter))
    filter_cols <- intersect(c("pc01_state_id", "pc01_village_id"), names(filter_dt))
    for (col in filter_cols) {
      filter_dt[[col]] <- as.integer(as.character(filter_dt[[col]]))
      proxy[[col]] <- as.integer(as.character(proxy[[col]]))
    }
    proxy <- merge(
      proxy,
      unique(filter_dt[, ..filter_cols]),
      by = filter_cols,
      all = FALSE
    )
  }

  if (require_signal) {
    signal_cols <- intersect(
      c(
        "road_award_date_new", "road_award_date_upg",
        "road_comp_date_new", "road_comp_date_upg",
        "road_comp_date_stip_new", "road_comp_date_stip_upg",
        "road_sanc_year_new", "road_sanc_year_upg",
        "road_length_new", "road_length_upg",
        "road_cost_new", "road_cost_upg",
        "road_cost_sanc_new", "road_cost_sanc_upg",
        "road_cost_state_new", "road_cost_state_upg",
        "road_name_new", "road_name_upg"
      ),
      names(proxy)
    )
    if (!length(signal_cols)) {
      return(data.table::data.table())
    }

    signal_mask <- Reduce(
      `|`,
      lapply(signal_cols, function(col) {
        values <- proxy[[col]]
        if (is.character(values)) {
          !is.na(values) & nzchar(trimws(values))
        } else {
          !is.na(values)
        }
      })
    )
    proxy <- proxy[signal_mask]
    if (!nrow(proxy)) {
      return(data.table::data.table())
    }
  }

  proxy[, comp_year_new := row_min_integer(
    year_from_date(road_comp_date_new),
    year_from_date(road_comp_date_stip_new),
    as.integer(road_sanc_year_new)
  )]
  proxy[, comp_year_upg := row_min_integer(
    year_from_date(road_comp_date_upg),
    year_from_date(road_comp_date_stip_upg),
    as.integer(road_sanc_year_upg)
  )]
  proxy[, comp_year := row_min_integer(comp_year_new, comp_year_upg)]

  proxy[, cost_new_proxy := row_coalesce_numeric(
    road_cost_new,
    road_cost_sanc_new,
    road_cost_state_new
  )]
  proxy[, cost_upg_proxy := row_coalesce_numeric(
    road_cost_upg,
    road_cost_sanc_upg,
    road_cost_state_upg
  )]

  cutoff_years <- c(2005L, 2010L, 2011L, 2012L, 2013L)
  for (cutoff in cutoff_years) {
    road_cost_name <- paste0("road_cost_", cutoff)
    proxy[, (road_cost_name) := data.table::fcoalesce(
      data.table::fifelse(!is.na(comp_year_new) & comp_year_new < cutoff, cost_new_proxy, 0),
      0
    ) + data.table::fcoalesce(
      data.table::fifelse(!is.na(comp_year_upg) & comp_year_upg < cutoff, cost_upg_proxy, 0),
      0
    )]
  }

  fallback <- data.table::data.table(
    shrid = col_or_na_character(proxy, "shrid"),
    pc01_state_id = col_or_na_integer(proxy, "pc01_state_id"),
    pc01_district_id = col_or_na_integer(proxy, "pc01_district_id"),
    pc01_subdistrict_id = col_or_na_integer(proxy, "pc01_subdistrict_id"),
    pc01_block_id = col_or_na_integer(proxy, "pc01_block_id"),
    pc01_village_id = col_or_na_integer(proxy, "pc01_village_id"),
    hl2_pop_max = NA_real_,
    comp_year = as.integer(proxy$comp_year),
    hl2_conn2000_max = NA_real_,
    road_cost_2005 = as.numeric(proxy$road_cost_2005),
    road_cost_2010 = as.numeric(proxy$road_cost_2010),
    road_cost_2011 = as.numeric(proxy$road_cost_2011),
    road_cost_2012 = as.numeric(proxy$road_cost_2012),
    road_cost_2013 = as.numeric(proxy$road_cost_2013),
    pmgsy_proxy_fallback = 1L
  )
  fallback <- fallback[!is.na(pc01_state_id) & !is.na(pc01_village_id)]
  keep_first_by_keys(fallback, c("pc01_state_id", "pc01_village_id"))
}

augment_pmgsy_master_with_proxy <- function(master_fm, proxy_path, reference_scope = c("working", "mainsample", "none")) {
  reference_scope <- match.arg(reference_scope)
  master_fm_dt <- data.table::as.data.table(data.table::copy(master_fm))
  if (!nrow(master_fm_dt)) {
    return(list(data = master_fm_dt, added_n = 0L, reference_scope = reference_scope))
  }

  if ("pmgsy_proxy_fallback" %in% names(master_fm_dt)) {
    master_fm_dt <- master_fm_dt[is.na(pmgsy_proxy_fallback) | pmgsy_proxy_fallback != 1L]
  }
  master_fm_dt[, pmgsy_proxy_fallback := 0L]

  reference_working_path <- file.path(pmgsy_config$pmgsy_data, "pmgsy_working_aer.dta")
  reference_mainsample_path <- file.path(pmgsy_config$pmgsy_data, "pmgsy_working_aer_mainsample.dta")
  resolved_scope <- "none"

  if (identical(reference_scope, "working") && file.exists(reference_working_path)) {
    reference_keys <- data.table::as.data.table(read_dta_robust(
      reference_working_path,
      col_select = c("pc01_state_id", "pc01_village_id")
    ))
    resolved_scope <- "working"
  } else if (identical(reference_scope, "mainsample") && file.exists(reference_mainsample_path)) {
    reference_keys <- data.table::as.data.table(read_dta_robust(
      reference_mainsample_path,
      col_select = c("pc01_state_id", "pc01_village_id")
    ))
    resolved_scope <- "mainsample"
  } else {
    reference_keys <- NULL
  }

  if (!is.null(reference_keys)) {
    reference_keys <- unique(reference_keys)
    reference_keys[, pc01_state_id := as.integer(as.character(pc01_state_id))]
    reference_keys[, pc01_village_id := as.integer(as.character(pc01_village_id))]

    current_keys <- unique(master_fm_dt[, .(pc01_state_id, pc01_village_id)])
    current_keys[, pc01_state_id := as.integer(as.character(pc01_state_id))]
    current_keys[, pc01_village_id := as.integer(as.character(pc01_village_id))]
    missing_reference_keys <- anti_join_dt(reference_keys, current_keys, c("pc01_state_id", "pc01_village_id"))

    fallback <- build_pmgsy_proxy_fallback(
      proxy_path,
      key_filter = missing_reference_keys,
      require_signal = FALSE
    )
  } else {
    fallback <- build_pmgsy_proxy_fallback(proxy_path)
  }
  if (!nrow(fallback)) {
    return(list(data = master_fm_dt, added_n = 0L, reference_scope = resolved_scope))
  }

  key_cols <- c("pc01_state_id", "pc01_village_id")
  fallback_missing <- anti_join_dt(fallback, master_fm_dt[, ..key_cols], key_cols)
  if (!nrow(fallback_missing)) {
    return(list(data = master_fm_dt, added_n = 0L, reference_scope = resolved_scope))
  }

  fallback_aligned <- data.table::as.data.table(data.table::copy(fallback_missing))
  for (col in setdiff(names(master_fm_dt), names(fallback_aligned))) {
    template <- master_fm_dt[[col]][rep(1L, nrow(fallback_missing))]
    template[] <- NA
    fallback_aligned[[col]] <- template
  }

  common_cols <- intersect(names(master_fm_dt), names(fallback_missing))
  for (col in common_cols) {
    template <- master_fm_dt[[col]]
    incoming <- fallback_missing[[col]]

    if (inherits(template, "Date")) {
      fallback_aligned[[col]] <- as.Date(incoming)
    } else if (inherits(template, "haven_labelled")) {
      casted <- template[rep(1L, length(incoming))]
      casted[] <- as.numeric(incoming)
      fallback_aligned[[col]] <- casted
    } else if (is.integer(template)) {
      fallback_aligned[[col]] <- as.integer(incoming)
    } else if (is.numeric(template)) {
      fallback_aligned[[col]] <- as.numeric(incoming)
    } else {
      fallback_aligned[[col]] <- as.character(incoming)
    }
  }

  augmented <- data.table::rbindlist(
    list(master_fm_dt, fallback_aligned),
    use.names = TRUE,
    fill = TRUE
  )
  augmented <- keep_first_by_keys(augmented, key_cols)

  list(data = augmented, added_n = nrow(fallback_missing), reference_scope = resolved_scope)
}

build_spillover_proxy <- function() {
  proxy_path <- file.path(pmgsy_config$pmgsytmp, "pmgsy_spillover_outcomes.dta")
  note_path <- file.path(pmgsy_config$out, "build_reports", "pmgsy_spillover_outcomes_proxy_note.txt")
  if (file.exists(proxy_path) && file.exists(note_path)) {
    return(list(path = proxy_path, proxy = TRUE, note_path = note_path, reused = TRUE))
  }

  vendor_path <- file.path(pmgsy_config$pmgsy_data, "pmgsy_working_aer.dta")
  spill <- data.table::as.data.table(read_dta_robust(
    vendor_path,
    col_select = c(
      "pc01_state_id", "pc01_village_id",
      "transport_index_andrsn_5k", "occupation_index_andrsn_5k",
      "firms_index_andrsn_5k", "agriculture_index_andrsn_5k",
      "consumption_index_andrsn_5k", "unemp_5k", "unclass_5k"
    )
  ))
  spill <- keep_first_by_keys(spill, c("pc01_state_id", "pc01_village_id"))
  haven::write_dta(as.data.frame(spill), proxy_path)

  write_text_report(
    note_path,
    c(
      "pmgsy_spillover_outcomes proxy",
      "",
      paste("Source checkpoint:", vendor_path),
      paste("Output:", proxy_path),
      "",
      "This file is a checkpoint-derived proxy for the spillover-outcomes node.",
      "It exists only because gen_spillover_data_indexes.R is still a stub.",
      "Use it to finish the public-use constructor path, not as evidence that the 5 km spillover builder has been independently replicated."
    )
  )

  list(path = proxy_path, proxy = TRUE, note_path = note_path)
}

stage_message <- function(...) {
  message(format(Sys.time(), "%H:%M:%S"), " create_pmgsy_aer: ", paste0(..., collapse = ""))
}

shape_message <- function(label, data) {
  stage_message(label, " [rows=", format(nrow(data), big.mark = ","), ", cols=", ncol(data), "]")
}

run_create_pmgsy_aer <- function(
  reuse_cached_pmgsy_master = TRUE,
  proxy_reference_scope = c("working", "mainsample", "none")
) {
  proxy_reference_scope <- match.arg(proxy_reference_scope)
  required_packages <- c("data.table", "haven")
  missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing_packages)) {
    stop("Missing required packages for create_pmgsy_aer: ", paste(missing_packages, collapse = ", "), call. = FALSE)
  }

  source(file.path(pmgsy_config$r_code, "pc01_hab_match_aer.R"), chdir = FALSE)
  source(file.path(pmgsy_config$r_code, "prep_pmgsy_aer.R"), chdir = FALSE)
  source(file.path(pmgsy_config$r_code, "gen_spillover_data_indexes.R"), chdir = FALSE)

  pc01_match_path <- file.path(pmgsy_config$pmgsytmp, "pc01_hl_village_match.dta")
  pmgsy_proxy_path <- file.path(pmgsy_config$root, "upstream", "census_match", "pc01_hl_village_match.dta")
  if (!file.exists(pc01_match_path)) {
    run_pc01_hab_match_aer()
  }

  shrug_pcec_path <- resolve_existing_path(
    c(
      file.path(pmgsy_config$shrug_data, "shrug_pcec.dta"),
      file.path(pmgsy_config$root, "upstream", "shrug", "shrug_pcec.dta")
    ),
    "shrug_pcec.dta"
  )
  shrug_pc01_key_path <- resolve_existing_path(
    c(
      file.path(pmgsy_config$shrug_keys, "shrug_pc01r_key.dta"),
      file.path(pmgsy_config$root, "upstream", "shrug", "shrug_pc01r_key.dta")
    ),
    "shrug_pc01r_key.dta"
  )
  shrug_pc11_key_path <- resolve_existing_path(
    c(
      file.path(pmgsy_config$shrug_keys, "shrug_pc11r_key.dta"),
      file.path(pmgsy_config$root, "upstream", "shrug", "shrug_pc11r_key.dta")
    ),
    "shrug_pc11r_key.dta"
  )

  secc_collapse_path <- resolve_existing_path(
    c(
      file.path(pmgsy_config$root, "external", "secc", "village_collapsed_master_dupsdrop.dta"),
      file.path(pmgsy_config$root, "upstream", "secc", "village_collapsed_master_dupsdrop.dta")
    ),
    "village_collapsed_master_dupsdrop.dta"
  )
  secc_consumption_path <- resolve_existing_path(
    c(
      file.path(pmgsy_config$root, "external", "secc", "village_consumption_imputed_pc01.dta"),
      file.path(pmgsy_config$root, "upstream", "secc", "village_consumption_imputed_pc01.dta")
    ),
    "village_consumption_imputed_pc01.dta"
  )
  village_coords_path <- resolve_existing_path(
    c(
      file.path(pmgsy_config$root, "external", "pc01", "village_coords_clean.dta"),
      file.path(pmgsy_config$root, "upstream", "census_match", "village_coords_clean.dta")
    ),
    "village_coords_clean.dta"
  )

  required_inputs <- c(
    pmgsy_2015 = file.path(pmgsy_config$pmgsy_data, "pmgsy_2015.dta"),
    pc01_hl_village_match = pc01_match_path,
    shrug_pcec = shrug_pcec_path,
    shrug_pc01r_key = shrug_pc01_key_path,
    shrug_pc11r_key = shrug_pc11_key_path,
    pc11 = file.path(pmgsy_config$pc11, "pc11_hpca_village_pc01.dta"),
    ndvi = file.path(pmgsy_config$ndvi, "ndvi_pc01.dta"),
    evi = file.path(pmgsy_config$ndvi, "evi_pc01.dta"),
    village_cropsuit = file.path(pmgsy_config$fao, "village_cropsuit.dta"),
    night_lights_wide = file.path(pmgsy_config$pmgsytmp, "pc11_poly_nl_wide_pc01.dta"),
    pc11_crops_shrid = file.path(pmgsy_config$pmgsytmp, "pc11_crops_shrid.dta"),
    secc_collapse = secc_collapse_path,
    secc_consumption = secc_consumption_path,
    bpl_fam = file.path(pmgsy_config$bpl, "bpl_fam_village.dta"),
    village_coords = village_coords_path
  )

  report <- write_dependency_report(
    name = "create_pmgsy_aer",
    required_inputs = required_inputs,
    expected_outputs = c(
      file.path(pmgsy_config$pmgsytmp, "pmgsy2_pc01_master_village.dta"),
      file.path(pmgsy_config$pmgsytmp, "pmgsy2_pc01_master_village_fm.dta"),
      file.path(pmgsy_config$pmgsytmp, "pmgsy_working_aer_tmp_preprep.dta"),
      file.path(pmgsy_config$pmgsytmp, "pmgsy_working_aer_tmp.dta"),
      file.path(pmgsy_config$pmgsy_data, "pmgsy_working_aer_r_rebuilt.dta"),
      file.path(pmgsy_config$pmgsy_data, "pmgsy_working_aer_mainsample_r_rebuilt.dta")
    ),
    notes = c(
      "R path now builds a real tmp_preprep dataset using a reconstructed PMGSY-to-PC01 name match.",
      "districtkey/statekey are not used because the public-use branches only need pmgsy_state_id, which prep_pmgsy_aer.R can infer from pc01_state_id.",
      "If spillover outcomes are not built locally, the constructor uses a checkpoint-derived proxy extracted from pmgsy_working_aer.dta."
    )
  )
  if (length(report$missing)) {
    stop("Missing required inputs for create_pmgsy_aer. See: ", report$path, call. = FALSE)
  }

  pmgsy_master_path <- file.path(pmgsy_config$pmgsytmp, "pmgsy2_pc01_master_village.dta")
  pmgsy_master_fm_path <- file.path(pmgsy_config$pmgsytmp, "pmgsy2_pc01_master_village_fm.dta")

  if (reuse_cached_pmgsy_master && file.exists(pmgsy_master_path) && file.exists(pmgsy_master_fm_path)) {
    stage_message("reusing cached PMGSY village master checkpoints")
    pmgsy_master <- list(
      master = data.table::as.data.table(read_dta_robust(pmgsy_master_path)),
      master_fm = data.table::as.data.table(read_dta_robust(pmgsy_master_fm_path))
    )
  } else {
    stage_message("building PMGSY village master from pmgsy_2015.dta")
    pmgsy_master <- build_pmgsy_village_master(
      pmgsy_2015_path = required_inputs[["pmgsy_2015"]],
      match_path = required_inputs[["pc01_hl_village_match"]]
    )
    shape_message("PMGSY village master", pmgsy_master$master)
    shape_message("PMGSY village master matched", pmgsy_master$master_fm)
    haven::write_dta(as.data.frame(pmgsy_master$master), pmgsy_master_path)
  }

  pmgsy_proxy_info <- augment_pmgsy_master_with_proxy(
    pmgsy_master$master_fm,
    pmgsy_proxy_path,
    reference_scope = proxy_reference_scope
  )
  pmgsy_master$master_fm <- pmgsy_proxy_info$data
  if (pmgsy_proxy_info$added_n > 0L) {
    stage_message(
      "added ",
      format(pmgsy_proxy_info$added_n, big.mark = ","),
      " PMGSY fallback rows from the legacy SHRID proxy",
      if (!is.null(pmgsy_proxy_info$reference_scope) && !identical(pmgsy_proxy_info$reference_scope, "none")) {
        paste0(" targeted to missing vendored ", pmgsy_proxy_info$reference_scope, " keys")
      } else {
        ""
      }
    )
  }
  haven::write_dta(as.data.frame(pmgsy_master$master_fm), pmgsy_master_fm_path)

  preferred_proxy_pc01_keys <- data.table::data.table()
  preferred_proxy_cols <- intersect(
    c("shrid", "pc01_state_id", "pc01_district_id", "pc01_subdistrict_id", "pc01_village_id"),
    names(pmgsy_master$master_fm)
  )
  if (
    all(c("pmgsy_proxy_fallback", "shrid", "pc01_state_id", "pc01_village_id") %in% names(pmgsy_master$master_fm)) &&
    any(pmgsy_master$master_fm$pmgsy_proxy_fallback == 1L, na.rm = TRUE)
  ) {
    preferred_proxy_pc01_keys <- unique(
      pmgsy_master$master_fm[
        pmgsy_proxy_fallback == 1L & !is.na(shrid),
        ..preferred_proxy_cols
      ]
    )
  }

  shrid_keep <- c(
    "shrid",
    "pc11_pca_tot_work_p", "pc11_pca_tot_p", "pc01_pca_tot_p", "pc91_pca_tot_p",
    "pc01_vd_dist_town", "pc01_vd_power_all", "pc01_pca_p_sc", "pc01_pca_p_st",
    "pc01_vd_bs_fac", "pc01_vd_comm_fac", "pc01_vd_bank_fac", "pc01_vd_tot_irr",
    "pc01_vd_un_irr", "pc01_pca_p_ill", "pc01_vd_p_sch", "pc01_vd_medi_fac",
    "pc01_vd_power_supl", "pc01_vd_app_pr", "pc01_vd_app_mr", "pc01_vd_mcw_cntr",
    "pc01_vd_area", "pc11_vd_land_misc_trcp", "pc11_vd_land_nt_swn",
    "pc11_vd_bus_gov", "pc11_vd_bus_priv", "pc11_vd_taxi", "pc11_vd_vans",
    "pc11_vd_auto", "pc11_vd_area"
  )
  stage_message("loading rebuilt shrug_pcec core columns")
  shrid_panel <- data.table::as.data.table(read_dta_robust(
    shrug_pcec_path,
    col_select = c(
      tidyselect::any_of(shrid_keep),
      tidyselect::starts_with("ec13_emp"),
      tidyselect::starts_with("ec13_count")
    )
  ))
  shape_message("SHRUG core", shrid_panel)
  key01 <- data.table::as.data.table(read_dta_robust(
    shrug_pc01_key_path,
    col_select = c("shrid", "pc01_state_id", "pc01_district_id", "pc01_subdistrict_id", "pc01_village_id")
  ))
  key01 <- collapse_key_with_preferences(
    key01,
    preferred_proxy_pc01_keys,
    key_col = "shrid",
    match_cols = c("pc01_state_id", "pc01_district_id", "pc01_subdistrict_id", "pc01_village_id")
  )
  stage_message("merging PC01 SHRUG key")
  shrid_panel <- merge_keep_match_only(
    shrid_panel,
    key01,
    by = "shrid",
    indicator_name = "_m_shrid01"
  )
  shrid_panel <- drop_duplicate_groups(shrid_panel, "shrid")
  shape_message("after PC01 key", shrid_panel)
  gc(verbose = FALSE)

  key11 <- data.table::as.data.table(read_dta_robust(
    shrug_pc11_key_path,
    col_select = c("shrid", "pc11_state_id", "pc11_district_id", "pc11_subdistrict_id", "pc11_village_id")
  ))
  stage_message("merging PC11 SHRUG key")
  shrid_panel <- merge_keep_match_only(
    shrid_panel,
    key11,
    by = "shrid",
    indicator_name = "_m_shrid11"
  )
  shrid_panel <- drop_duplicate_groups(shrid_panel, "shrid")
  shrid_panel <- drop_duplicate_groups(shrid_panel, c("pc01_state_id", "pc01_village_id"))
  shrid_panel <- drop_duplicate_groups(shrid_panel, c("pc11_state_id", "pc11_village_id"))
  shape_message("after PC11 key", shrid_panel)
  gc(verbose = FALSE)

  stage_message("marking EC13 availability from rebuilt shrug_pcec")
  shrid_panel[, `_m_ec13` := ifelse(
    !is.na(ec13_emp_all) | !is.na(ec13_count_all),
    3L,
    1L
  )]
  shape_message("after EC13", shrid_panel)
  gc(verbose = FALSE)

  bpl <- data.table::as.data.table(read_dta_robust(required_inputs[["bpl_fam"]]))
  stage_message("merging BPL controls")
  shrid_panel <- merge_keep_master(
    shrid_panel,
    bpl,
    by = c("pc01_state_id", "pc01_village_id"),
    indicator_name = "_m_bpl_fam",
    using_cols = c("bpl_landed_share", "bpl_inc_source_subsistence_share", "bpl_inc_250plus")
  )
  shape_message("after BPL", shrid_panel)
  gc(verbose = FALSE)

  stage_message("merging collapsed PMGSY village data")
  shrid_panel <- merge_keep_master(
    shrid_panel,
    pmgsy_master$master_fm,
    by = c("pc01_state_id", "pc01_village_id"),
    indicator_name = "_m_pmgsy",
    using_cols = c("hl2_pop_max", "comp_year", "hl2_conn2000_max", "road_cost_2005", "road_cost_2010", "road_cost_2011", "road_cost_2012", "road_cost_2013")
  )
  shape_message("after PMGSY", shrid_panel)
  gc(verbose = FALSE)

  secc_collapse <- data.table::as.data.table(read_dta_robust(secc_collapse_path))
  stage_message("merging SECC village collapse")
  shrid_panel <- merge_keep_master(
    shrid_panel,
    secc_collapse,
    by = c("pc01_state_id", "pc01_village_id"),
    indicator_name = "_m_secc"
  )
  shape_message("after SECC collapse", shrid_panel)
  gc(verbose = FALSE)

  secc_cons <- data.table::as.data.table(read_dta_robust(secc_consumption_path))
  stage_message("merging SECC consumption")
  shrid_panel <- merge_keep_master(
    shrid_panel,
    secc_cons,
    by = c("pc01_state_id", "pc01_village_id"),
    indicator_name = "_m_cons"
  )
  shape_message("after SECC consumption", shrid_panel)
  gc(verbose = FALSE)

  cropsuit <- data.table::as.data.table(read_dta_robust(required_inputs[["village_cropsuit"]]))
  stage_message("merging crop suitability")
  shrid_panel <- merge_keep_master(
    shrid_panel,
    cropsuit,
    by = c("pc01_state_id", "pc01_village_id"),
    indicator_name = "_m_cropsuit",
    using_cols = c("cropsuit_rf_c_low")
  )
  shape_message("after cropsuit", shrid_panel)
  gc(verbose = FALSE)

  ag_comm <- data.table::as.data.table(read_dta_robust(required_inputs[["pc11_crops_shrid"]]))
  stage_message("merging PC11 crop indicators")
  shrid_panel <- merge_keep_master(
    shrid_panel,
    ag_comm,
    by = "shrid",
    indicator_name = "_m_ag_comm",
    using_cols = c("any_noncalorie", "any_noncerpul", "any_perish")
  )
  shape_message("after ag commodities", shrid_panel)
  gc(verbose = FALSE)

  lights <- data.table::as.data.table(read_dta_robust(required_inputs[["night_lights_wide"]]))
  light_cols <- grep("^total_light20", names(lights), value = TRUE)
  stage_message("merging night lights")
  shrid_panel <- merge_keep_master(
    shrid_panel,
    lights,
    by = c("pc01_state_id", "pc01_village_id"),
    indicator_name = "_m_lights",
    using_cols = light_cols
  )
  shape_message("after lights", shrid_panel)
  gc(verbose = FALSE)

  ndvi <- data.table::as.data.table(read_dta_robust(required_inputs[["ndvi"]]))
  ndvi_cols <- grep("(_delta_|_cumul_|_max_)", names(ndvi), value = TRUE)
  stage_message("merging NDVI")
  shrid_panel <- merge_keep_master(
    shrid_panel,
    ndvi,
    by = c("pc01_state_id", "pc01_village_id"),
    indicator_name = "_m_ndvi",
    using_cols = ndvi_cols
  )
  shape_message("after NDVI", shrid_panel)
  gc(verbose = FALSE)

  evi <- data.table::as.data.table(read_dta_robust(required_inputs[["evi"]]))
  evi_cols <- grep("(_delta_|_cumul_|_max_)", names(evi), value = TRUE)
  evi_cols <- setdiff(evi_cols, intersect(evi_cols, names(shrid_panel)))
  if (length(evi_cols)) {
    stage_message("merging EVI")
    shrid_panel <- merge_keep_master(
      shrid_panel,
      evi,
      by = c("pc01_state_id", "pc01_village_id"),
      indicator_name = "_m_evi",
      using_cols = evi_cols
    )
  } else {
    shrid_panel[, `_m_evi` := 1L]
  }
  shape_message("after EVI", shrid_panel)
  gc(verbose = FALSE)

  pc11_housing <- data.table::as.data.table(read_dta_robust(required_inputs[["pc11"]]))
  stage_message("merging PC11 housing")
  shrid_panel <- merge_keep_master(
    shrid_panel,
    pc11_housing,
    by = c("pc01_state_id", "pc01_village_id"),
    indicator_name = "_m_pc11hl",
    using_cols = c("pc11r_hl_latrine_oth_open", "pc11r_hl_latrine_inprem", "pc11r_hl_latrine_pit_svi", "pc11r_hl_latrine_pit_sop")
  )
  shape_message("after PC11 housing", shrid_panel)
  gc(verbose = FALSE)

  coords <- data.table::as.data.table(read_dta_robust(village_coords_path))
  coord_using_cols <- setdiff(names(coords), c("pc01_state_id", "pc01_village_id"))
  stage_message("merging coordinates")
  shrid_panel <- merge_keep_master(
    shrid_panel,
    coords,
    by = c("pc01_state_id", "pc01_village_id"),
    indicator_name = "_m_coords",
    using_cols = coord_using_cols
  )
  shape_message("after coordinates", shrid_panel)
  gc(verbose = FALSE)

  preprep_path <- file.path(pmgsy_config$pmgsytmp, "pmgsy_working_aer_tmp_preprep.dta")
  stage_message("writing tmp_preprep checkpoint")
  assert_stata_safe_names(shrid_panel, "tmp_preprep dataset")
  haven::write_dta(as.data.frame(shrid_panel), preprep_path)

  stage_message("running prep_pmgsy_aer.R")
  run_prep_pmgsy_aer()
  rebuilt_tmp_path <- file.path(pmgsy_config$pmgsytmp, "pmgsy_working_aer_tmp.dta")
  rebuilt_tmp <- data.table::as.data.table(read_dta_robust(rebuilt_tmp_path))
  shape_message("after prep layer", rebuilt_tmp)

  stage_message("building spillover outcomes")
  spill_info <- tryCatch(
    run_gen_spillover_data_indexes(),
    error = function(error) {
      stage_message("spillover builder failed; falling back to checkpoint proxy [", conditionMessage(error), "]")
      build_spillover_proxy()
    }
  )
  spill <- data.table::as.data.table(read_dta_robust(spill_info$path))
  stage_message("merging spillover outcomes")
  rebuilt_tmp <- merge_keep_master(
    rebuilt_tmp,
    spill,
    by = c("pc01_state_id", "pc01_village_id"),
    indicator_name = "_m_spill"
  )
  shape_message("after spillovers", rebuilt_tmp)

  rebuilt_working <- rebuilt_tmp[`_m_pmgsy` == 3L]
  rebuilt_mainsample <- rebuilt_working[mainsample == 1L]

  working_output <- file.path(pmgsy_config$pmgsy_data, "pmgsy_working_aer_r_rebuilt.dta")
  mainsample_output <- file.path(pmgsy_config$pmgsy_data, "pmgsy_working_aer_mainsample_r_rebuilt.dta")
  stage_message("writing rebuilt working datasets")
  assert_stata_safe_names(rebuilt_working, "rebuilt working dataset")
  assert_stata_safe_names(rebuilt_mainsample, "rebuilt mainsample dataset")
  haven::write_dta(as.data.frame(rebuilt_working), working_output)
  haven::write_dta(as.data.frame(rebuilt_mainsample), mainsample_output)

  note_path <- file.path(pmgsy_config$out, "build_reports", "create_pmgsy_aer_run_note.txt")
  write_text_report(
    note_path,
    c(
      "create_pmgsy_aer R reconstruction",
      "",
      paste("PMGSY proxy mode requested:", proxy_reference_scope),
      paste("PMGSY villages after collapse:", format(nrow(pmgsy_master$master), big.mark = ",")),
      paste("PMGSY villages matched to PC01 ids:", format(nrow(pmgsy_master$master_fm), big.mark = ",")),
      paste("PMGSY fallback rows added from legacy SHRID proxy:", format(pmgsy_proxy_info$added_n, big.mark = ",")),
      paste("PMGSY proxy targeting scope:", pmgsy_proxy_info$reference_scope %||% "none"),
      paste("tmp_preprep rows:", format(nrow(shrid_panel), big.mark = ",")),
      paste("working rows after _m_pmgsy == 3:", format(nrow(rebuilt_working), big.mark = ",")),
      paste("mainsample rows:", format(nrow(rebuilt_mainsample), big.mark = ",")),
      paste("Spillover proxy used:", if (isTRUE(spill_info$proxy)) "yes" else "no"),
      "",
      "This builder is now a real R constructor for the public-use branch.",
      if (isTRUE(spill_info$proxy)) {
        "Spillover outcomes still fell back to the checkpoint-derived proxy on this run."
      } else {
        "Spillover outcomes were built locally by gen_spillover_data_indexes.R on this run."
      }
    )
  )

  invisible(list(
    pmgsy_master_path = pmgsy_master_path,
    pmgsy_master_fm_path = pmgsy_master_fm_path,
    preprep_path = preprep_path,
    tmp_path = rebuilt_tmp_path,
    working_path = working_output,
    mainsample_path = mainsample_output,
    note_path = note_path
  ))
}
