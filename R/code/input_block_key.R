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

parse_stata_input_block <- function(path) {
  lines <- readLines(path, warn = FALSE)
  start <- grep("^input\\s+", trimws(lines))
  end <- grep("^end\\s*$", trimws(lines))

  if (!length(start) || !length(end)) {
    stop("Could not locate a Stata input block in: ", path, call. = FALSE)
  }

  header <- trimws(lines[start[[1]]])
  spec_tokens <- strsplit(sub("^input\\s+", "", header), "\\s+")[[1]]
  var_names <- spec_tokens[seq(2, length(spec_tokens), by = 2)]
  row_lines <- trimws(lines[(start[[1]] + 1):(end[[1]] - 1)])
  row_lines <- row_lines[nzchar(row_lines)]

  rows <- lapply(row_lines, function(line) {
    matches <- gregexpr('"[^"]*"', line, perl = TRUE)
    values <- regmatches(line, matches)[[1]]
    gsub('^"|"$', "", values)
  })
  rows <- rows[vapply(rows, length, integer(1)) == length(var_names)]

  output <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  names(output) <- var_names
  output
}

run_input_block_key <- function() {
  input_path <- file.path(pmgsy_config$vendor_code, "input_block_key.do")
  output_csv <- file.path(pmgsy_config$pmgsytmp, "input_block_key.csv")
  output_rds <- file.path(pmgsy_config$pmgsytmp, "input_block_key.rds")

  data <- parse_stata_input_block(input_path)
  utils::write.csv(data, output_csv, row.names = FALSE)
  saveRDS(data, output_rds)

  invisible(
    list(
      data = data,
      output_csv = output_csv,
      output_rds = output_rds
    )
  )
}
