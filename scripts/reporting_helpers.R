find_project_root_from <- function(start = getwd()) {
  current <- normalizePath(start, winslash = "/", mustWork = TRUE)

  repeat {
    if (
      dir.exists(file.path(current, "vendor", "icpsr", "109703-V2")) &&
      file.exists(file.path(current, "README.md"))
    ) {
      return(current)
    }

    parent <- dirname(current)
    if (identical(parent, current)) {
      stop("Could not locate project root from: ", start, call. = FALSE)
    }
    current <- parent
  }
}

parse_markdown_table_section <- function(readme_path, section_title) {
  lines <- readLines(readme_path, warn = FALSE)
  start <- grep(paste0("^## ", section_title, "$"), lines)
  if (!length(start)) {
    stop("Section not found in README: ", section_title, call. = FALSE)
  }
  start <- start[[1]]
  next_header <- grep("^## ", lines)
  next_header <- next_header[next_header > start]
  end <- if (length(next_header)) next_header[[1]] - 1L else length(lines)

  section_lines <- lines[start:end]
  table_lines <- section_lines[grepl("^\\|", trimws(section_lines))]
  if (length(table_lines) < 3L) {
    stop("No markdown table found in section: ", section_title, call. = FALSE)
  }

  split_row <- function(line) {
    parts <- strsplit(trimws(line), "\\|", fixed = FALSE)[[1]]
    parts <- parts[nzchar(trimws(parts))]
    trimws(parts)
  }

  header <- split_row(table_lines[[1]])
  rows <- lapply(table_lines[-c(1, 2)], split_row)
  max_len <- max(lengths(rows))
  rows <- lapply(rows, function(x) {
    length(x) <- max_len
    x
  })

  out <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  names(out) <- header
  out[] <- lapply(out, function(x) gsub("^`|`$", "", x))
  out
}

status_levels <- c(
  "not started",
  "mirror only",
  "runs",
  "checkpoint matched",
  "published output close",
  "published output matched"
)

main_paper_nodes <- c(
  "R/code/first_stage.R",
  "R/code/running_var.R",
  "R/code/balance.R",
  "R/code/family_index.R",
  "R/code/transportation.R",
  "R/code/labor.R",
  "R/code/firms.R",
  "R/code/agriculture.R",
  "R/code/roads_by_year.R",
  "R/code/balance_fig.R",
  "R/code/family_binscatter.R"
)

appendix_nodes <- c(
  "R/code/acre_share.R",
  "R/code/ag_land_gender.R",
  "R/code/cons_disaggregated.R",
  "R/code/placebo_index.R",
  "R/code/family_index_altspecs.R",
  "R/code/pop_age_gender.R",
  "R/code/unemp.R",
  "R/code/tsc.R",
  "R/code/hl_pop_hist.R",
  "R/code/ndvi_validation_table.R",
  "R/code/table_pc01_sumstats.R"
)

data_processing_patterns <- c(
  "^pmgsy_working_aer\\.dta checkpoint$",
  "^R/code/install_external_programs\\.R$",
  "^R/code/input_block_key\\.R$",
  "^R/code/label_vars\\.R.*, `R/code/name_clean\\.R`, `R/code/name_clean_blocks\\.R`$",
  "^R/code/process_pmgsy_data\\.R$",
  "^R/code/merge_new_scrape\\.R$",
  "^R/code/gen_night_lights_wide\\.R$",
  "^R/code/gen_pc11_crops\\.R$",
  "^R/code/pc01_hab_match_aer\\.R$",
  "^R/code/prep_pmgsy_aer\\.R$",
  "^R/code/create_pmgsy_aer\\.R$",
  "^R/code/gen_spillover_data_indexes\\.R$",
  "^R/code/make_pmgsy_aer\\.R$"
)

proprietary_patterns <- c(
  "^R/code/bootstrap_table_data_prep\\.R.*, `R/code/impute_consumption_expenditure_secc_rural\\.R`, `R/code/ihds_impute_coefs\\.R`, `R/code/cons_master_table\\.R`, `R/code/cons_ed_occ_table\\.R`, `R/code/percentile_plot\\.R`$",
  "^R/code/nss_manlab_sect_shares\\.R$"
)

classify_tracker_surface <- function(node) {
  if (node %in% main_paper_nodes) {
    return("main-paper")
  }
  if (node %in% appendix_nodes) {
    return("appendix")
  }
  if (any(vapply(data_processing_patterns, grepl, logical(1), x = node, perl = TRUE))) {
    return("data-processing")
  }
  if (any(vapply(proprietary_patterns, grepl, logical(1), x = node, perl = TRUE))) {
    return("proprietary")
  }
  "other"
}

read_replication_tracker <- function(readme_path) {
  tracker <- parse_markdown_table_section(readme_path, "Replication convergence tracker")
  tracker$status_factor <- factor(tracker$Status, levels = status_levels, ordered = TRUE)
  tracker$surface <- vapply(tracker$Node, classify_tracker_surface, character(1))
  tracker
}

count_lines <- function(paths) {
  sum(vapply(paths[file.exists(paths)], function(path) length(readLines(path, warn = FALSE)), numeric(1)))
}

top_level_code_metrics <- function(root) {
  stata_dir <- file.path(root, "vendor", "icpsr", "109703-V2", "code")
  r_dir <- file.path(root, "R", "code")

  stata_files <- list.files(stata_dir, pattern = "\\.do$", full.names = TRUE, recursive = FALSE)
  r_files <- list.files(r_dir, pattern = "\\.R$", full.names = TRUE, recursive = FALSE)

  stata_bases <- tools::file_path_sans_ext(basename(stata_files))
  r_bases <- tools::file_path_sans_ext(basename(r_files))
  mirrored <- intersect(stata_bases, r_bases)

  main_bases <- tools::file_path_sans_ext(basename(main_paper_nodes))
  main_stata_paths <- stata_files[stata_bases %in% main_bases]
  main_r_paths <- r_files[r_bases %in% main_bases]

  data.frame(
    metric = c(
      "Top-level Stata .do files",
      "Top-level R mirrors matched by basename",
      "Top-level R scripts total",
      "Vendored .dta files",
      "External .dta files",
      "All top-level Stata LOC",
      "All top-level R LOC",
      "Main-paper Stata LOC",
      "Main-paper R LOC"
    ),
    value = c(
      length(stata_files),
      length(mirrored),
      length(r_files),
      length(list.files(file.path(root, "vendor", "icpsr", "109703-V2", "data"), pattern = "\\.dta$", recursive = TRUE)),
      length(list.files(file.path(root, "external"), pattern = "\\.dta$", recursive = TRUE)),
      count_lines(stata_files),
      count_lines(r_files),
      count_lines(main_stata_paths),
      count_lines(main_r_paths)
    ),
    stringsAsFactors = FALSE
  )
}

parse_colon_metrics <- function(path) {
  if (!file.exists(path)) {
    return(data.frame(key = character(), value = character(), stringsAsFactors = FALSE))
  }
  lines <- readLines(path, warn = FALSE)
  kv_lines <- lines[grepl("^\\s*-?\\s*[A-Za-z].*:", lines)]
  keys <- trimws(sub(":.*$", "", kv_lines))
  keys <- trimws(sub("^-\\s*", "", keys))
  values <- trimws(sub("^\\s*-?\\s*[^:]+:\\s*", "", kv_lines))
  data.frame(key = keys, value = values, stringsAsFactors = FALSE)
}

parse_mode_report <- function(path) {
  if (!file.exists(path)) {
    return(list(aligned = data.frame(), strict = data.frame(), step_status = character(), output_diffs = character()))
  }
  lines <- readLines(path, warn = FALSE)

  get_section_lines <- function(header, next_header = NULL) {
    start <- grep(paste0("^", header, "$"), lines)
    if (!length(start)) {
      return(character())
    }
    start <- start[[1]] + 1L
    end <- length(lines)
    if (!is.null(next_header)) {
      next_idx <- grep(paste0("^", next_header, "$"), lines)
      next_idx <- next_idx[next_idx > start]
      if (length(next_idx)) {
        end <- next_idx[[1]] - 1L
      }
    }
    lines[start:end]
  }

  overlap_lines <- get_section_lines("Overlap metrics:", "Step status:")
  status_lines <- get_section_lines("Step status:", "Output file diffs:")
  diff_lines <- get_section_lines("Output file diffs:")

  parse_metric_line <- function(prefix, source_lines) {
    line <- grep(paste0("^", prefix, ":"), source_lines, value = TRUE)
    if (!length(line)) {
      return(data.frame())
    }
    line <- sub(paste0("^", prefix, ":\\s*"), "", line[[1]])
    parts <- strsplit(line, ",\\s*")[[1]]
    kv <- do.call(rbind, strsplit(parts, "="))
    out <- data.frame(key = kv[, 1], value = kv[, 2], stringsAsFactors = FALSE)
    out$mode <- prefix
    out
  }

  parse_status_line <- function(prefix, source_lines) {
    line <- grep(paste0("^", prefix, ":"), source_lines, value = TRUE)
    if (!length(line)) {
      return(data.frame())
    }
    line <- sub(paste0("^", prefix, ":\\s*"), "", line[[1]])
    parts <- strsplit(line, ",\\s*")[[1]]
    kv <- do.call(rbind, strsplit(parts, "="))
    data.frame(step = kv[, 1], status = kv[, 2], mode = prefix, stringsAsFactors = FALSE)
  }

  list(
    metrics = rbind(parse_metric_line("aligned", overlap_lines), parse_metric_line("strict", overlap_lines)),
    step_status = rbind(parse_status_line("aligned", status_lines), parse_status_line("strict", status_lines)),
    output_diffs = sub("^- ", "", diff_lines)
  )
}

parse_match_note <- function(path) {
  parse_colon_metrics(path)
}

build_mermaid_from_dag <- function(nodes, edges) {
  lines <- c("```{mermaid}", "flowchart TD")
  for (i in seq_len(nrow(nodes))) {
    lines <- c(lines, sprintf("  %s[\"%s\"]", nodes$node_id[[i]], nodes$label[[i]]))
  }
  for (i in seq_len(nrow(edges))) {
    lines <- c(lines, sprintf("  %s --> %s", edges$from[[i]], edges$to[[i]]))
  }
  c(lines, "```")
}

as_num <- function(x) {
  suppressWarnings(as.numeric(x))
}

format_pct <- function(x, digits = 1) {
  num <- as_num(x)
  ifelse(is.na(num), NA_character_, sprintf(paste0("%.", digits, "f%%"), 100 * num))
}

get_upstream_closure <- function(nodes, edges, targets) {
  keep <- unique(targets)

  repeat {
    parents <- unique(edges$from[edges$to %in% keep])
    new_nodes <- setdiff(parents, keep)
    if (!length(new_nodes)) {
      break
    }
    keep <- c(keep, new_nodes)
  }

  keep
}

extract_subgraph <- function(nodes, edges, targets) {
  keep <- get_upstream_closure(nodes, edges, targets)
  list(
    nodes = nodes[nodes$node_id %in% keep, , drop = FALSE],
    edges = edges[edges$from %in% keep & edges$to %in% keep, , drop = FALSE]
  )
}
