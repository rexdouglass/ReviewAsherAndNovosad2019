find_project_root <- function(start = getwd()) {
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
      stop("Could not locate the project root from: ", start, call. = FALSE)
    }
    current <- parent
  }
}

ensure_dir <- function(path) {
  if (!dir.exists(path)) {
    dir.create(path, recursive = TRUE, showWarnings = FALSE)
  }
  invisible(path)
}

write_text_report <- function(path, lines) {
  ensure_dir(dirname(path))
  writeLines(lines, con = path, useBytes = TRUE)
  invisible(path)
}

check_required_paths <- function(paths) {
  existing <- paths[file.exists(paths)]
  missing <- paths[!file.exists(paths)]
  list(existing = existing, missing = missing)
}

require_data_file <- function(path, description = basename(path)) {
  if (!file.exists(path)) {
    stop(
      "Missing required data file: ",
      description,
      " (expected at ",
      path,
      ")",
      call. = FALSE
    )
  }
  path
}

read_dta_robust <- function(path, ...) {
  require_data_file(path)

  tryCatch(
    haven::read_dta(path, ...),
    error = function(err) {
      if (
        !requireNamespace("readstata13", quietly = TRUE) ||
        !grepl("encoding|byte sequence", conditionMessage(err), ignore.case = TRUE)
      ) {
        stop(err)
      }

      readstata13::read.dta13(
        file = path,
        convert.factors = FALSE,
        fromEncoding = "latin1"
      )
    }
  )
}

project_root <- find_project_root()
vendor_base <- file.path(project_root, "vendor", "icpsr", "109703-V2")
default_shrug_dir <- Sys.getenv(
  "SHRUG_DIR",
  unset = if (
    any(file.exists(file.path(project_root, "external", "shrug", c("shrug_pcec.dta", "shrug_pc01r_key.dta", "shrug_pc11r_key.dta"))))
  ) {
    file.path(project_root, "external", "shrug")
  } else {
    file.path(project_root, "upstream", "shrug")
  }
)
default_bpl_dir <- Sys.getenv(
  "BPL_DIR",
  unset = if (
    file.exists(file.path(project_root, "external", "bpl", "bpl_fam_village.dta"))
  ) {
    file.path(project_root, "external", "bpl")
  } else {
    file.path(vendor_base, "data", "misc_data", "bpl_2002")
  }
)

pmgsy_config <- list(
  root = project_root,
  vendor_base = vendor_base,
  vendor_code = file.path(vendor_base, "code"),
  vendor_output = file.path(vendor_base, "output"),
  vendor_tmp = file.path(vendor_base, "tmp"),
  r_code = file.path(project_root, "R", "code"),
  tmp = file.path(project_root, "intermediate", "tmp"),
  pmgsytmp = file.path(project_root, "intermediate", "tmp", "pmgsy"),
  output = file.path(project_root, "outputs"),
  outpmgsy = file.path(project_root, "outputs", "pmgsy"),
  out = file.path(project_root, "outputs", "pmgsy", "aer_shrug_r"),
  table_templates = file.path(vendor_base, "code", "tables"),
  pmgsy_code = file.path(project_root, "R", "code"),
  pmgsy = file.path(vendor_base, "data", "misc_data", "pmgsy"),
  pmgsy_data = file.path(vendor_base, "data", "pmgsy"),
  pmgsy_raw = file.path(vendor_base, "data", "misc_data", "pmgsy", "scrape"),
  shrug_data = default_shrug_dir,
  shrug_keys = default_shrug_dir,
  ndvi = file.path(vendor_base, "data", "ndvi"),
  ec_collapsed = file.path(vendor_base, "data", "ec_collapsed"),
  keys = file.path(vendor_base, "data", "keys"),
  fao = file.path(vendor_base, "data", "misc_data", "fao"),
  pc11 = file.path(vendor_base, "data", "pc11"),
  pc11_ag = file.path(vendor_base, "data", "pc11_ag"),
  night_lights = file.path(vendor_base, "data", "misc_data", "night_lights"),
  ddp = file.path(vendor_base, "data", "misc_data", "ddp"),
  bpl = default_bpl_dir
)

ensure_dir(pmgsy_config$tmp)
ensure_dir(pmgsy_config$pmgsytmp)
ensure_dir(pmgsy_config$output)
ensure_dir(pmgsy_config$outpmgsy)
ensure_dir(pmgsy_config$out)
ensure_dir(file.path(pmgsy_config$out, "build_reports"))

write_dependency_report <- function(
  name,
  required_inputs,
  expected_outputs = character(),
  notes = character()
) {
  status <- check_required_paths(required_inputs)
  report_path <- file.path(pmgsy_config$out, "build_reports", paste0(name, "_report.txt"))
  lines <- c(
    paste("Mirror:", name),
    "",
    "Required inputs:",
    if (length(required_inputs)) paste0("- ", names(required_inputs), ": ", unname(required_inputs)) else "- none",
    "",
    "Missing inputs:",
    if (length(status$missing)) paste0("- ", names(status$missing), ": ", unname(status$missing)) else "- none",
    "",
    "Expected outputs:",
    if (length(expected_outputs)) paste0("- ", expected_outputs) else "- none",
    "",
    "Notes:",
    if (length(notes)) paste0("- ", notes) else "- none"
  )
  write_text_report(report_path, lines)
  list(path = report_path, missing = status$missing, existing = status$existing)
}

stop_with_dependency_report <- function(
  name,
  required_inputs,
  expected_outputs = character(),
  notes = character(),
  incomplete_message = NULL
) {
  report <- write_dependency_report(
    name = name,
    required_inputs = required_inputs,
    expected_outputs = expected_outputs,
    notes = notes
  )

  if (length(report$missing)) {
    stop("Missing required inputs for ", name, ". See: ", report$path, call. = FALSE)
  }

  if (!is.null(incomplete_message)) {
    stop(incomplete_message, " See: ", report$path, call. = FALSE)
  }

  report
}

source_pmgsy_file <- function(path) {
  source(file.path(pmgsy_config$r_code, path), chdir = FALSE, local = FALSE)
}
