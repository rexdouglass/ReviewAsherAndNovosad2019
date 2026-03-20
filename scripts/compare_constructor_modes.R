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

source(file.path(pmgsy_config$r_code, "create_pmgsy_aer.R"), chdir = FALSE)
source(file.path(pmgsy_config$r_code, "paper_results_aer_final.R"), chdir = FALSE)

mode_root <- file.path(pmgsy_config$output, "pmgsy", "mode_compare")
ensure_dir(mode_root)
ensure_dir(file.path(mode_root, "data"))

aligned_backup_working <- file.path(mode_root, "data", "aligned_working_rebuilt_backup.dta")
aligned_backup_main <- file.path(mode_root, "data", "aligned_mainsample_rebuilt_backup.dta")
strict_backup_working <- file.path(mode_root, "data", "strict_working_rebuilt_backup.dta")
strict_backup_main <- file.path(mode_root, "data", "strict_mainsample_rebuilt_backup.dta")

vendor_rebuilt_working <- file.path(pmgsy_config$pmgsy_data, "pmgsy_working_aer_r_rebuilt.dta")
vendor_rebuilt_main <- file.path(pmgsy_config$pmgsy_data, "pmgsy_working_aer_mainsample_r_rebuilt.dta")
canonical_vendor_working <- file.path(pmgsy_config$vendor_base, "data", "pmgsy", "pmgsy_working_aer.dta")
canonical_vendor_main <- file.path(pmgsy_config$vendor_base, "data", "pmgsy", "pmgsy_working_aer_mainsample.dta")

mode_data_dir <- function(mode_name) {
  ensure_dir(file.path(mode_root, "data", mode_name))
}

mode_out_dir <- function(mode_name) {
  ensure_dir(file.path(mode_root, "outputs", mode_name))
}

reset_mode_output_dir <- function(mode_name) {
  out_dir <- file.path(mode_root, "outputs", mode_name)
  if (dir.exists(out_dir)) {
    unlink(out_dir, recursive = TRUE, force = TRUE)
  }
  ensure_dir(out_dir)
}

materialize_mode_dataset <- function(mode_name, working_path, mainsample_path) {
  data_dir <- mode_data_dir(mode_name)
  file.copy(working_path, file.path(data_dir, "pmgsy_working_aer.dta"), overwrite = TRUE)
  file.copy(mainsample_path, file.path(data_dir, "pmgsy_working_aer_mainsample.dta"), overwrite = TRUE)
  invisible(data_dir)
}

set_mode_paths <- function(mode_name) {
  data_dir <- mode_data_dir(mode_name)
  out_dir <- mode_out_dir(mode_name)

  pmgsy_config$pmgsy_data <<- data_dir
  pmgsy_config$out <<- out_dir
  pmgsy_config$outpmgsy <<- dirname(out_dir)
  pmgsy_config$output <<- dirname(dirname(out_dir))

  if (exists("pmgsy_cache", inherits = FALSE)) {
    rm(list = ls(envir = pmgsy_cache, all.names = TRUE), envir = pmgsy_cache)
  }

  get_pmgsy_context()
}

collect_overlap_metrics <- function(candidate_working, candidate_main) {
  library(data.table)

  key <- c("pc01_state_id", "pc01_district_id", "pc01_subdistrict_id", "pc01_village_id")

  read_keys <- function(path) {
    dt <- data.table::as.data.table(read_dta_robust(path, col_select = tidyselect::any_of(key)))
    for (nm in names(dt)) {
      data.table::set(dt, j = nm, value = suppressWarnings(as.numeric(dt[[nm]])))
    }
    unique(dt[, ..key])
  }

  vendor_working <- read_keys(canonical_vendor_working)
  rebuilt_working <- read_keys(candidate_working)
  vendor_main <- read_keys(canonical_vendor_main)
  rebuilt_main <- read_keys(candidate_main)

  data.table::setkeyv(vendor_working, key)
  data.table::setkeyv(rebuilt_working, key)
  data.table::setkeyv(vendor_main, key)
  data.table::setkeyv(rebuilt_main, key)

  overlap <- merge(vendor_working, rebuilt_working, by = key)
  vendor_only <- fsetdiff(vendor_working, rebuilt_working)
  rebuilt_only <- fsetdiff(rebuilt_working, vendor_working)
  main_overlap <- merge(vendor_main, rebuilt_main, by = key)
  main_vendor_only <- fsetdiff(vendor_main, rebuilt_main)
  main_rebuilt_only <- fsetdiff(rebuilt_main, vendor_main)

  data.frame(
    vendor_rows = nrow(vendor_working),
    rebuilt_rows = nrow(rebuilt_working),
    overlap = nrow(overlap),
    vendor_only = nrow(vendor_only),
    rebuilt_only = nrow(rebuilt_only),
    vendor_recall = nrow(overlap) / nrow(vendor_working),
    rebuilt_precision = nrow(overlap) / nrow(rebuilt_working),
    vendor_mainsample_rows = nrow(vendor_main),
    rebuilt_mainsample_rows = nrow(rebuilt_main),
    mainsample_overlap = nrow(main_overlap),
    vendor_only_mainsample = nrow(main_vendor_only),
    rebuilt_only_mainsample = nrow(main_rebuilt_only)
  )
}

steps <- c(
  "balance",
  "first_stage",
  "family_index",
  "transportation",
  "labor",
  "firms",
  "agriculture",
  "running_var"
)

run_mode_steps <- function(mode_name, steps) {
  ctx <- set_mode_paths(mode_name)
  statuses <- character(length(steps))
  names(statuses) <- steps

  for (step in steps) {
    result <- try(run_paper_results_aer_final(ctx = ctx, steps = step), silent = TRUE)
    if (inherits(result, "try-error")) {
      statuses[[step]] <- conditionMessage(attr(result, "condition"))
    } else {
      statuses[[step]] <- "ok"
    }
  }

  statuses
}

materialize_mode_dataset("aligned", aligned_backup_working, aligned_backup_main)
run_create_pmgsy_aer(proxy_reference_scope = "working")
file.copy(vendor_rebuilt_working, aligned_backup_working, overwrite = TRUE)
file.copy(vendor_rebuilt_main, aligned_backup_main, overwrite = TRUE)
materialize_mode_dataset("aligned", aligned_backup_working, aligned_backup_main)

run_create_pmgsy_aer(proxy_reference_scope = "none")
file.copy(vendor_rebuilt_working, strict_backup_working, overwrite = TRUE)
file.copy(vendor_rebuilt_main, strict_backup_main, overwrite = TRUE)
materialize_mode_dataset("strict", strict_backup_working, strict_backup_main)

file.copy(aligned_backup_working, vendor_rebuilt_working, overwrite = TRUE)
file.copy(aligned_backup_main, vendor_rebuilt_main, overwrite = TRUE)

reset_mode_output_dir("aligned")
reset_mode_output_dir("strict")
aligned_status <- run_mode_steps("aligned", steps)
strict_status <- run_mode_steps("strict", steps)

report_lines <- c(
  "constructor mode comparison",
  "",
  "Steps compared:",
  paste0("- ", steps),
  ""
)

aligned_metrics <- collect_overlap_metrics(
  file.path(mode_root, "data", "aligned", "pmgsy_working_aer.dta"),
  file.path(mode_root, "data", "aligned", "pmgsy_working_aer_mainsample.dta")
)
strict_metrics <- collect_overlap_metrics(
  file.path(mode_root, "data", "strict", "pmgsy_working_aer.dta"),
  file.path(mode_root, "data", "strict", "pmgsy_working_aer_mainsample.dta")
)

report_lines <- c(
  report_lines,
  "Overlap metrics:",
  paste("aligned:", paste(names(aligned_metrics), aligned_metrics[1, ], sep = "=", collapse = ", ")),
  paste("strict:", paste(names(strict_metrics), strict_metrics[1, ], sep = "=", collapse = ", ")),
  "",
  "Step status:",
  paste("aligned:", paste(names(aligned_status), aligned_status, sep = "=", collapse = ", ")),
  paste("strict:", paste(names(strict_status), strict_status, sep = "=", collapse = ", ")),
  ""
)

aligned_files <- list.files(mode_out_dir("aligned"), pattern = "\\.(tex|csv|txt)$", full.names = TRUE)
strict_files <- list.files(mode_out_dir("strict"), pattern = "\\.(tex|csv|txt)$", full.names = TRUE)
common_files <- intersect(basename(aligned_files), basename(strict_files))

report_lines <- c(report_lines, "Output file diffs:")
for (file_name in sort(common_files)) {
  aligned_file <- aligned_files[basename(aligned_files) == file_name][1]
  strict_file <- strict_files[basename(strict_files) == file_name][1]
  same <- identical(unname(tools::md5sum(aligned_file)), unname(tools::md5sum(strict_file)))
  report_lines <- c(report_lines, paste0("- ", file_name, ": ", if (same) "unchanged" else "changed"))
}

report_path <- file.path(mode_root, "mode_comparison_report.txt")
write_text_report(report_path, report_lines)
cat(paste(report_lines, collapse = "\n"))
