script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  if (length(file_arg)) {
    return(normalizePath(dirname(sub("^--file=", "", file_arg[[1]])), winslash = "/", mustWork = TRUE))
  }
  normalizePath(getwd(), winslash = "/", mustWork = TRUE)
}

detect_upstream_dir <- function() {
  upstream_env <- Sys.getenv("UPSTREAM", unset = "")
  if (nzchar(upstream_env)) {
    return(normalizePath(upstream_env, winslash = "/", mustWork = FALSE))
  }

  here <- script_dir()
  candidates <- c(
    if (basename(here) == "upstream") here,
    file.path(here, "upstream"),
    dirname(here),
    file.path(dirname(here), "upstream")
  )
  for (candidate in unique(candidates)) {
    if (dir.exists(candidate) && basename(candidate) == "upstream") {
      return(normalizePath(candidate, winslash = "/", mustWork = FALSE))
    }
  }

  stop("Could not infer UPSTREAM. Set the UPSTREAM environment variable.", call. = FALSE)
}

detect_repdata_dir <- function(upstream_dir = detect_upstream_dir()) {
  repdata_env <- Sys.getenv("REPDATA", unset = "")
  if (nzchar(repdata_env)) {
    return(normalizePath(repdata_env, winslash = "/", mustWork = FALSE))
  }
  normalizePath(dirname(upstream_dir), winslash = "/", mustWork = FALSE)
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

message_line <- function(...) {
  cat(paste0(...), "\n", sep = "")
}

warn_missing <- function(message_text) {
  message_line("WARNING: ", message_text)
  invisible(FALSE)
}

require_pkg <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Missing required R package: ", pkg, call. = FALSE)
  }
}

first_existing <- function(paths) {
  hits <- paths[file.exists(paths)]
  if (!length(hits)) {
    return(NA_character_)
  }
  normalizePath(hits[[1]], winslash = "/", mustWork = FALSE)
}

detect_shrid_var <- function(data) {
  if ("shrid" %in% names(data)) {
    return("shrid")
  }
  if ("shrid2" %in% names(data)) {
    return("shrid2")
  }
  NA_character_
}

add_shrid_alias <- function(data) {
  shrid_var <- detect_shrid_var(data)
  if (is.na(shrid_var)) {
    return(data)
  }
  if (shrid_var == "shrid2" && !"shrid" %in% names(data)) {
    data$shrid <- data$shrid2
  }
  if (shrid_var == "shrid" && !"shrid2" %in% names(data)) {
    data$shrid2 <- data$shrid
  }
  data
}

find_main_analysis_path <- function(repdata_dir = detect_repdata_dir()) {
  first_existing(c(
    file.path(repdata_dir, "pmgsy_working_aer.dta"),
    file.path(repdata_dir, "vendor", "icpsr", "109703-V2", "data", "pmgsy", "pmgsy_working_aer.dta")
  ))
}

find_mainsample_analysis_path <- function(repdata_dir = detect_repdata_dir()) {
  first_existing(c(
    file.path(repdata_dir, "pmgsy_working_aer_mainsample.dta"),
    file.path(repdata_dir, "vendor", "icpsr", "109703-V2", "data", "pmgsy", "pmgsy_working_aer_mainsample.dta")
  ))
}

safe_read_dta <- function(path) {
  require_pkg("haven")
  if (!file.exists(path)) {
    return(NULL)
  }
  haven::read_dta(path)
}

stata_safe_names <- function(x) {
  out <- gsub("[^A-Za-z0-9_]", "_", x)
  out <- gsub("_+", "_", out)
  out <- sub("^_+", "", out)
  out <- ifelse(grepl("^[0-9]", out), paste0("v_", out), out)
  out <- substr(out, 1, 32)

  seen <- list()
  for (i in seq_along(out)) {
    key <- out[[i]]
    count <- seen[[key]]
    if (is.null(count)) {
      seen[[key]] <- 1L
      next
    }

    count <- count + 1L
    seen[[key]] <- count
    suffix <- paste0("_", count)
    base <- substr(key, 1, max(1, 32 - nchar(suffix)))
    out[[i]] <- paste0(base, suffix)
  }

  out
}

stopless <- function(code = 0L) {
  quit(save = "no", status = code, runLast = FALSE)
}
