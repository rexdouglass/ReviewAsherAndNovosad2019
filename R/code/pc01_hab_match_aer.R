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

if (!exists("apply_name_clean", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "name_clean.R"), chdir = FALSE)
}
if (!exists("apply_name_clean_blocks", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "name_clean_blocks.R"), chdir = FALSE)
}

resolve_existing_path <- function(paths, description) {
  existing <- unique(paths[file.exists(paths)])
  if (!length(existing)) {
    stop("Missing required file for ", description, ".", call. = FALSE)
  }
  existing[[1]]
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

keep_first_by_keys <- function(data, key_cols) {
  dt <- data.table::as.data.table(data.table::copy(data))
  dt <- unique(dt)
  data.table::setorderv(dt, key_cols)
  unique(dt, by = key_cols)
}

anti_join_dt <- function(x, y, by) {
  x_dt <- data.table::as.data.table(data.table::copy(x))
  y_dt <- unique(data.table::as.data.table(data.table::copy(y))[, ..by])

  if (!nrow(y_dt)) {
    return(x_dt)
  }

  x_dt[!y_dt, on = by]
}

clean_name_frame <- function(data) {
  cleaned <- apply_name_clean(as.data.frame(data), vars = intersect(
    c("state_name", "district_name", "block_name", "village_name"),
    names(data)
  ))
  cleaned <- apply_name_clean_blocks(cleaned)
  data.table::as.data.table(cleaned)
}

match_blocks_fuzzy <- function(pc01_blocks, hl2_blocks, max_distance = 3L) {
  pc01_dt <- data.table::as.data.table(data.table::copy(pc01_blocks))
  hl2_dt <- data.table::as.data.table(data.table::copy(hl2_blocks))

  if (!nrow(pc01_dt) || !nrow(hl2_dt)) {
    return(pc01_dt[0])
  }

  groups <- unique(pc01_dt[, .(state_name, district_name)])
  groups <- groups[hl2_dt, on = c("state_name", "district_name"), nomatch = 0L]
  groups <- unique(groups[, .(state_name, district_name)])

  matches <- vector("list", nrow(groups))

  for (idx in seq_len(nrow(groups))) {
    state <- groups$state_name[[idx]]
    district <- groups$district_name[[idx]]

    pc_group <- pc01_dt[state_name == state & district_name == district]
    hl_group <- hl2_dt[state_name == state & district_name == district]
    if (!nrow(pc_group) || !nrow(hl_group)) {
      next
    }

    dist_matrix <- utils::adist(pc_group$block_name, hl_group$block_name)
    candidate_index <- which(dist_matrix <= max_distance, arr.ind = TRUE)
    if (!nrow(candidate_index)) {
      next
    }

    candidates <- data.table::data.table(
      pc_row = candidate_index[, "row"],
      hl_row = candidate_index[, "col"]
    )
    candidates[, distance := dist_matrix[cbind(pc_row, hl_row)]]
    data.table::setorder(candidates, distance, pc_row, hl_row)

    used_pc <- logical(nrow(pc_group))
    used_hl <- logical(nrow(hl_group))
    selected <- vector("list", nrow(candidates))
    keep_n <- 0L

    for (cand_idx in seq_len(nrow(candidates))) {
      pc_row <- candidates$pc_row[[cand_idx]]
      hl_row <- candidates$hl_row[[cand_idx]]

      if (used_pc[[pc_row]] || used_hl[[hl_row]]) {
        next
      }

      used_pc[[pc_row]] <- TRUE
      used_hl[[hl_row]] <- TRUE
      keep_n <- keep_n + 1L

      selected[[keep_n]] <- data.table::data.table(
        state_name = pc_group$state_name[[pc_row]],
        district_name = pc_group$district_name[[pc_row]],
        block_name = pc_group$block_name[[pc_row]],
        pc01_state_id = pc_group$pc01_state_id[[pc_row]],
        pc01_district_id = pc_group$pc01_district_id[[pc_row]],
        pc01_block_id = pc_group$pc01_block_id[[pc_row]],
        hl2_state_name = hl_group$hl2_state_name[[hl_row]],
        hl2_district_name = hl_group$hl2_district_name[[hl_row]],
        hl2_block_name = hl_group$hl2_block_name[[hl_row]],
        flag_block_match = 2L,
        block_match_distance = candidates$distance[[cand_idx]]
      )
    }

    if (keep_n) {
      matches[[idx]] <- data.table::rbindlist(selected[seq_len(keep_n)], fill = TRUE)
    }
  }

  matches <- Filter(Negate(is.null), matches)
  if (!length(matches)) {
    return(pc01_dt[0])
  }

  data.table::rbindlist(matches, fill = TRUE)
}

match_villages_fuzzy <- function(pc01_villages, hl2_villages, max_distance = 2L, allowed_states = NULL) {
  pc01_dt <- data.table::as.data.table(data.table::copy(pc01_villages))
  hl2_dt <- data.table::as.data.table(data.table::copy(hl2_villages))

  if (!nrow(pc01_dt) || !nrow(hl2_dt)) {
    return(pc01_dt[0])
  }

  if (!is.null(allowed_states)) {
    pc01_dt <- pc01_dt[state_name %in% allowed_states]
    hl2_dt <- hl2_dt[state_name %in% allowed_states]
    if (!nrow(pc01_dt) || !nrow(hl2_dt)) {
      return(pc01_dt[0])
    }
  }

  groups <- unique(pc01_dt[, .(state_name, district_name, block_name)])
  groups <- groups[hl2_dt, on = c("state_name", "district_name", "block_name"), nomatch = 0L]
  groups <- unique(groups[, .(state_name, district_name, block_name)])

  matches <- vector("list", nrow(groups))

  for (idx in seq_len(nrow(groups))) {
    state <- groups$state_name[[idx]]
    district <- groups$district_name[[idx]]
    block <- groups$block_name[[idx]]

    pc_group <- pc01_dt[
      state_name == state & district_name == district & block_name == block
    ]
    hl_group <- hl2_dt[
      state_name == state & district_name == district & block_name == block
    ]
    if (!nrow(pc_group) || !nrow(hl_group)) {
      next
    }

    dist_matrix <- utils::adist(pc_group$village_name, hl_group$village_name)
    candidate_index <- which(dist_matrix <= max_distance, arr.ind = TRUE)
    if (!nrow(candidate_index)) {
      next
    }

    candidates <- data.table::data.table(
      pc_row = candidate_index[, "row"],
      hl_row = candidate_index[, "col"]
    )
    candidates[, distance := dist_matrix[cbind(pc_row, hl_row)]]
    data.table::setorder(candidates, distance, pc_row, hl_row)

    used_pc <- logical(nrow(pc_group))
    used_hl <- logical(nrow(hl_group))
    selected <- vector("list", nrow(candidates))
    keep_n <- 0L

    for (cand_idx in seq_len(nrow(candidates))) {
      pc_row <- candidates$pc_row[[cand_idx]]
      hl_row <- candidates$hl_row[[cand_idx]]

      if (used_pc[[pc_row]] || used_hl[[hl_row]]) {
        next
      }

      used_pc[[pc_row]] <- TRUE
      used_hl[[hl_row]] <- TRUE
      keep_n <- keep_n + 1L

      selected[[keep_n]] <- data.table::data.table(
        state_name = pc_group$state_name[[pc_row]],
        district_name = pc_group$district_name[[pc_row]],
        block_name = pc_group$block_name[[pc_row]],
        village_name = pc_group$village_name[[pc_row]],
        pc01_state_id = pc_group$pc01_state_id[[pc_row]],
        pc01_district_id = pc_group$pc01_district_id[[pc_row]],
        pc01_block_id = pc_group$pc01_block_id[[pc_row]],
        pc01_village_id = pc_group$pc01_village_id[[pc_row]],
        hl2_state_name = hl_group$hl2_state_name[[hl_row]],
        hl2_district_name = hl_group$hl2_district_name[[hl_row]],
        hl2_block_name = hl_group$hl2_block_name[[hl_row]],
        hl2_village_name = hl_group$hl2_village_name[[hl_row]],
        flag_block_match = hl_group$flag_block_match[[hl_row]],
        block_match_distance = hl_group$block_match_distance[[hl_row]],
        village_match_distance = candidates$distance[[cand_idx]]
      )
    }

    if (keep_n) {
      matches[[idx]] <- data.table::rbindlist(selected[seq_len(keep_n)], fill = TRUE)
    }
  }

  matches <- Filter(Negate(is.null), matches)
  if (!length(matches)) {
    return(pc01_dt[0])
  }

  data.table::rbindlist(matches, fill = TRUE)
}

build_pc01_hl_match_from_shrug <- function() {
  required_packages <- c("data.table", "haven")
  missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing_packages)) {
    stop("Missing required packages for pc01_hab_match_aer: ", paste(missing_packages, collapse = ", "), call. = FALSE)
  }

  proxy_path <- file.path(pmgsy_config$root, "upstream", "census_match", "pc01_hl_village_match.dta")
  output_path <- file.path(pmgsy_config$pmgsytmp, "pc01_hl_village_match.dta")
  block_key_path <- file.path(pmgsy_config$pmgsytmp, "block_key.dta")
  hl2_fm_path <- file.path(pmgsy_config$pmgsytmp, "hl2_s_d_b_v_fm.dta")
  note_path <- file.path(pmgsy_config$pmgsytmp, "pc01_hl_village_match_note.txt")

  loc_names_path <- resolve_existing_path(
    c(
      file.path(pmgsy_config$root, "upstream", "downloads", "shrug-shrid-keys-dta", "shrid_loc_names.dta"),
      file.path(pmgsy_config$root, "upstream", "shrug", "keys", "shrid_loc_names.dta")
    ),
    "SHRUG location names"
  )

  pc01_key_path <- resolve_existing_path(
    c(
      file.path(pmgsy_config$shrug_keys, "shrug_pc01r_key.dta"),
      file.path(pmgsy_config$root, "upstream", "shrug", "shrug_pc01r_key.dta"),
      file.path(pmgsy_config$root, "upstream", "shrug", "keys", "pc01r_shrid_key.dta")
    ),
    "SHRUG PC01 rural key"
  )

  pmgsy_2015_path <- require_data_file(file.path(pmgsy_config$pmgsy_data, "pmgsy_2015.dta"), "pmgsy_2015.dta")

  pc01_key <- read_dta_robust(pc01_key_path)
  shrid_var <- if ("shrid2" %in% names(pc01_key)) {
    "shrid2"
  } else {
    "shrid"
  }

  pc01_ids <- data.table::as.data.table(pc01_key)[, .(
    shrid_join = as.character(get(shrid_var)),
    pc01_state_id = as.integer(pc01_state_id),
    pc01_district_id = as.integer(pc01_district_id),
    pc01_block_id = as.integer(if ("pc01_subdistrict_id" %in% names(pc01_key)) pc01_subdistrict_id else pc01_block_id),
    pc01_village_id = as.integer(pc01_village_id)
  )]

  loc_names <- data.table::as.data.table(read_dta_robust(loc_names_path))[, .(
    shrid_join = as.character(shrid2),
    state_name,
    district_name,
    block_name = subdistrict_name,
    village_name
  )]

  pc01_w_ids <- merge(loc_names, pc01_ids, by = "shrid_join", allow.cartesian = TRUE)
  pc01_w_ids <- pc01_w_ids[
    !is.na(pc01_state_id) &
      !is.na(pc01_district_id) &
      !is.na(pc01_block_id) &
      !is.na(pc01_village_id)
  ]
  pc01_w_ids <- clean_name_frame(pc01_w_ids)
  pc01_w_ids <- drop_duplicate_groups(
    pc01_w_ids,
    c("state_name", "district_name", "block_name", "village_name")
  )

  pc01_s_d <- keep_first_by_keys(
    pc01_w_ids[, .(state_name, district_name, pc01_state_id, pc01_district_id)],
    c("state_name", "district_name")
  )
  pc01_s_d_b <- keep_first_by_keys(
    pc01_w_ids[, .(state_name, district_name, block_name, pc01_state_id, pc01_district_id, pc01_block_id)],
    c("state_name", "district_name", "block_name")
  )
  pc01_s_d_b_v <- unique(pc01_w_ids[, .(
    state_name, district_name, block_name, village_name,
    pc01_state_id, pc01_district_id, pc01_block_id, pc01_village_id
  )])
  pc01_s_d_b_v <- drop_duplicate_groups(
    pc01_s_d_b_v,
    c("state_name", "district_name", "block_name", "village_name")
  )

  hl2_names <- data.table::as.data.table(read_dta_robust(
    pmgsy_2015_path,
    col_select = c("hl2_state_name", "hl2_district_name", "hl2_block_name", "hl2_village_name")
  ))
  hl2_names <- unique(hl2_names)
  hl2_names[, `:=`(
    state_name = hl2_state_name,
    district_name = hl2_district_name,
    block_name = hl2_block_name,
    village_name = hl2_village_name
  )]
  hl2_names <- clean_name_frame(hl2_names)
  hl2_names <- merge(
    hl2_names,
    pc01_s_d,
    by = c("state_name", "district_name"),
    all.x = TRUE
  )
  hl2_names <- drop_duplicate_groups(
    hl2_names,
    c("state_name", "district_name", "block_name", "village_name")
  )

  hl2_blocks <- unique(hl2_names[, .(
    state_name, district_name, block_name,
    hl2_state_name, hl2_district_name, hl2_block_name
  )])
  hl2_blocks <- keep_first_by_keys(hl2_blocks, c("state_name", "district_name", "block_name"))

  exact_block_matches <- merge(
    pc01_s_d_b,
    hl2_blocks,
    by = c("state_name", "district_name", "block_name")
  )
  if (nrow(exact_block_matches)) {
    exact_block_matches[, `:=`(flag_block_match = 1L, block_match_distance = 0L)]
  }

  matched_pc01_blocks <- if (nrow(exact_block_matches)) {
    unique(exact_block_matches[, .(state_name, district_name, block_name)])
  } else {
    pc01_s_d_b[0, .(state_name, district_name, block_name)]
  }
  matched_hl2_blocks <- if (nrow(exact_block_matches)) {
    unique(exact_block_matches[, .(hl2_state_name, hl2_district_name, hl2_block_name)])
  } else {
    hl2_blocks[0, .(hl2_state_name, hl2_district_name, hl2_block_name)]
  }

  pc01_blocks_unmatched <- anti_join_dt(pc01_s_d_b, matched_pc01_blocks, c("state_name", "district_name", "block_name"))
  hl2_blocks_unmatched <- anti_join_dt(hl2_blocks, matched_hl2_blocks, c("hl2_state_name", "hl2_district_name", "hl2_block_name"))

  fuzzy_block_matches <- match_blocks_fuzzy(pc01_blocks_unmatched, hl2_blocks_unmatched)
  block_key <- unique(data.table::rbindlist(
    list(exact_block_matches, fuzzy_block_matches),
    fill = TRUE,
    use.names = TRUE
  ))
  block_key <- drop_duplicate_groups(
    block_key,
    c("hl2_state_name", "hl2_district_name", "hl2_block_name")
  )
  haven::write_dta(as.data.frame(block_key), block_key_path)

  hl2_names_block_input <- data.table::copy(hl2_names)
  if (all(c("pc01_state_id", "pc01_district_id") %in% names(hl2_names_block_input))) {
    hl2_names_block_input[, c("pc01_state_id", "pc01_district_id") := NULL]
  }

  hl2_villages_fm <- merge(
    hl2_names_block_input,
    block_key[, .(
      state_name, district_name, block_name,
      pc01_state_id, pc01_district_id, pc01_block_id,
      flag_block_match, block_match_distance
    )],
    by = c("state_name", "district_name", "block_name"),
    all.x = FALSE,
    all.y = FALSE
  )
  hl2_villages_fm <- drop_duplicate_groups(
    hl2_villages_fm,
    c("pc01_state_id", "pc01_district_id", "pc01_block_id", "village_name")
  )
  haven::write_dta(as.data.frame(hl2_villages_fm), hl2_fm_path)

  hl2_villages_exact_input <- data.table::copy(hl2_villages_fm)
  if (all(c("pc01_state_id", "pc01_district_id", "pc01_block_id") %in% names(hl2_villages_exact_input))) {
    hl2_villages_exact_input[, c("pc01_state_id", "pc01_district_id", "pc01_block_id") := NULL]
  }

  village_exact <- merge(
    pc01_s_d_b_v,
    hl2_villages_exact_input,
    by = c("state_name", "district_name", "block_name", "village_name"),
    all = FALSE
  )
  if (nrow(village_exact)) {
    village_exact[, match_flag := data.table::fcase(
      flag_block_match == 1L, "exact_block_exact_village",
      flag_block_match == 2L, "fuzzy_block_exact_village",
      default = "exact_village"
    )]
    village_exact[, village_match_distance := 0L]
  }

  matched_hl2_exact <- if (nrow(village_exact)) {
    unique(village_exact[, .(hl2_state_name, hl2_district_name, hl2_block_name, hl2_village_name)])
  } else {
    hl2_names[0, .(hl2_state_name, hl2_district_name, hl2_block_name, hl2_village_name)]
  }
  matched_pc01_exact <- if (nrow(village_exact)) {
    unique(village_exact[, .(state_name, district_name, block_name, village_name)])
  } else {
    pc01_s_d_b_v[0, .(state_name, district_name, block_name, village_name)]
  }

  pc01_unmatched_block <- anti_join_dt(
    pc01_s_d_b_v,
    matched_pc01_exact,
    c("state_name", "district_name", "block_name", "village_name")
  )
  hl2_unmatched_block <- anti_join_dt(
    hl2_villages_fm,
    matched_hl2_exact,
    c("hl2_state_name", "hl2_district_name", "hl2_block_name", "hl2_village_name")
  )

  village_fuzzy <- match_villages_fuzzy(
    pc01_unmatched_block,
    hl2_unmatched_block,
    allowed_states = c("rajasthan")
  )
  if (nrow(village_fuzzy)) {
    village_fuzzy[, match_flag := data.table::fcase(
      flag_block_match == 1L, "exact_block_fuzzy_village",
      flag_block_match == 2L, "fuzzy_block_fuzzy_village",
      default = "fuzzy_village"
    )]
  }

  matched_hl2_fuzzy <- if (nrow(village_fuzzy)) {
    unique(village_fuzzy[, .(hl2_state_name, hl2_district_name, hl2_block_name, hl2_village_name)])
  } else {
    hl2_names[0, .(hl2_state_name, hl2_district_name, hl2_block_name, hl2_village_name)]
  }

  hl2_unmatched <- anti_join_dt(
    hl2_names,
    unique(data.table::rbindlist(list(matched_hl2_exact, matched_hl2_fuzzy), fill = TRUE)),
    c("hl2_state_name", "hl2_district_name", "hl2_block_name", "hl2_village_name")
  )

  pc01_noblock <- unique(pc01_w_ids[, .(
    state_name, district_name, village_name,
    pc01_state_id, pc01_district_id, pc01_village_id
  )])
  pc01_noblock <- drop_duplicate_groups(pc01_noblock, c("state_name", "district_name", "village_name"))

  village_relaxed <- merge(
    hl2_unmatched[, .(
      state_name, district_name, village_name,
      hl2_state_name, hl2_district_name, hl2_block_name, hl2_village_name
    )],
    pc01_noblock,
    by = c("state_name", "district_name", "village_name"),
    all = FALSE
  )
  if (nrow(village_relaxed)) {
    village_relaxed[, `:=`(
      pc01_block_id = NA_integer_,
      flag_block_match = NA_integer_,
      block_match_distance = NA_integer_,
      match_flag = "exact_village_no_block"
    )]
  }

  final_match <- unique(data.table::rbindlist(
    list(village_exact, village_fuzzy, village_relaxed),
    fill = TRUE,
    use.names = TRUE
  ))
  final_match <- final_match[, .(
    hl2_state_name,
    hl2_district_name,
    hl2_block_name,
    hl2_village_name,
    pc01_state_id = as.integer(pc01_state_id),
    pc01_district_id = as.integer(pc01_district_id),
    pc01_block_id = as.integer(pc01_block_id),
    pc01_village_id = as.integer(pc01_village_id),
    flag_block_match = as.integer(flag_block_match),
    block_match_distance = as.integer(block_match_distance),
    village_match_distance = as.integer(village_match_distance),
    match_flag
  )]
  final_match <- drop_duplicate_groups(
    final_match,
    c("hl2_state_name", "hl2_district_name", "hl2_block_name", "hl2_village_name")
  )

  haven::write_dta(as.data.frame(final_match), output_path)

  match_counts <- final_match[, .N, by = match_flag]
  match_lines <- if (nrow(match_counts)) {
    sprintf("- %s: %s", match_counts$match_flag, format(match_counts$N, big.mark = ","))
  } else {
    "- none"
  }

  write_text_report(
    note_path,
    c(
      "pc01_hl_village_match.dta reconstruction note",
      "",
      paste("PMGSY source:", pmgsy_2015_path),
      paste("SHRUG location names:", loc_names_path),
      paste("SHRUG PC01 key:", pc01_key_path),
      paste("Fallback proxy available:", proxy_path),
      "",
      "Method:",
      "- Reconstruct a PC01-like village key from SHRUG location names plus the rural PC01 SHRID key.",
      "- Clean PMGSY and SHRUG names using the ported name-cleaning rules.",
      "- Match blocks exactly on cleaned state-district-block names, then fuzzy match remaining blocks within state-district using edit distance <= 3.",
      "- Match villages exactly on cleaned state-district-block-village names after block mapping, then apply a bounded fuzzy village pass within already matched blocks for Rajasthan only.",
      "- The fuzzy village pass is currently restricted because a broader pass materially overmatched several other states relative to the vendored checkpoint.",
      "- Fill an additional transparent fallback layer using cleaned state-district-village exact matches without block agreement when the village key is unique.",
      "",
      "This is closer to the original Stata logic than the old SHRID-only proxy, but it is still not the original habitation-level match built from habitation_list2.dta and masala_merge2.",
      "",
      paste("Unique PMGSY village-name tuples after cleaning:", format(nrow(hl2_names), big.mark = ",")),
      paste("PC01 village-name tuples after SHRUG reconstruction:", format(nrow(pc01_s_d_b_v), big.mark = ",")),
      paste("Matched PMGSY village-name tuples:", format(nrow(final_match), big.mark = ",")),
      paste("Match share:", sprintf("%.4f", nrow(final_match) / max(1, nrow(hl2_names)))),
      "",
      "Match flag counts:",
      match_lines
    )
  )

  list(
    output_dta = output_path,
    block_key_path = block_key_path,
    hl2_fm_path = hl2_fm_path,
    note_path = note_path,
    proxy = FALSE
  )
}

run_pc01_hab_match_aer <- function() {
  loc_candidates <- c(
    file.path(pmgsy_config$root, "upstream", "downloads", "shrug-shrid-keys-dta", "shrid_loc_names.dta"),
    file.path(pmgsy_config$root, "upstream", "shrug", "keys", "shrid_loc_names.dta")
  )
  key_candidates <- c(
    file.path(pmgsy_config$shrug_keys, "shrug_pc01r_key.dta"),
    file.path(pmgsy_config$root, "upstream", "shrug", "shrug_pc01r_key.dta"),
    file.path(pmgsy_config$root, "upstream", "shrug", "keys", "pc01r_shrid_key.dta")
  )
  faithful_candidates <- c(loc_candidates, file.path(pmgsy_config$pmgsy_data, "pmgsy_2015.dta"))

  if (any(file.exists(loc_candidates)) && file.exists(faithful_candidates[[3]]) && any(file.exists(key_candidates))) {
    return(invisible(build_pc01_hl_match_from_shrug()))
  }

  proxy_path <- file.path(pmgsy_config$root, "upstream", "census_match", "pc01_hl_village_match.dta")
  output_path <- file.path(pmgsy_config$pmgsytmp, "pc01_hl_village_match.dta")
  note_path <- file.path(pmgsy_config$pmgsytmp, "pc01_hl_village_match_note.txt")

  if (file.exists(proxy_path)) {
    file.copy(proxy_path, output_path, overwrite = TRUE)
    write_text_report(
      note_path,
      c(
        "pc01_hl_village_match.dta proxy",
        "",
        paste("Source:", proxy_path),
        paste("Output:", output_path),
        "",
        "This file is a SHRID-level proxy built from the SHRUG PMGSY module and the PC01 rural key.",
        "It is not the original habitation-level masala-merge output from pc01_hab_match_aer.do.",
        "Use it to unblock upstream R ports, not as proof that the original fuzzy matching step has been fully replicated."
      )
    )

    return(invisible(list(
      output_dta = output_path,
      note_path = note_path,
      proxy = TRUE
    )))
  }

  required_inputs <- c(
    pmgsy_2015 = file.path(pmgsy_config$pmgsy_data, "pmgsy_2015.dta"),
    shrid_loc_names = file.path(pmgsy_config$root, "upstream", "downloads", "shrug-shrid-keys-dta", "shrid_loc_names.dta"),
    shrug_pc01r_key = file.path(pmgsy_config$root, "upstream", "shrug", "shrug_pc01r_key.dta"),
    name_clean_rules = file.path(pmgsy_config$r_code, "name_clean.R"),
    name_clean_block_rules = file.path(pmgsy_config$r_code, "name_clean_blocks.R")
  )

  stop_with_dependency_report(
    name = "pc01_hab_match_aer",
    required_inputs = required_inputs,
    expected_outputs = c(
      file.path(pmgsy_config$pmgsytmp, "block_key.dta"),
      file.path(pmgsy_config$pmgsytmp, "hl2_s_d_b_v_fm.dta"),
      file.path(pmgsy_config$pmgsytmp, "pc01_hl_village_match.dta")
    ),
    notes = c(
      "R path prefers a cleaned-name reconstruction from pmgsy_2015.dta and SHRUG location names.",
      "If those inputs are absent, it falls back to the older SHRID-only proxy when available."
    ),
    incomplete_message = "The habitation-to-PC01 matching translation is not yet complete in R."
  )
}
