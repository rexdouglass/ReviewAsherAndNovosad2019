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

load_label_var_rules <- local({
  cache <- NULL

  function(refresh = FALSE) {
    if (is.null(cache) || isTRUE(refresh)) {
      lines <- trimws(readLines(file.path(pmgsy_config$vendor_code, "label_vars.do"), warn = FALSE))
      lines <- lines[grepl('^cap label var ', lines)]

      rules <- lapply(lines, function(line) {
        match <- regmatches(
          line,
          regexec('^cap label var\\s+([A-Za-z0-9_]+)\\s+"(.*)"$', line, perl = TRUE)
        )[[1]]
        if (!length(match)) {
          return(NULL)
        }
        data.frame(variable = match[[2]], label = match[[3]], stringsAsFactors = FALSE)
      })
      rules <- Filter(Negate(is.null), rules)
      cache <<- do.call(rbind, rules)
    }

    cache
  }
})

apply_label_vars <- function(data, rules = load_label_var_rules()) {
  if (!nrow(rules)) {
    return(data)
  }

  for (index in seq_len(nrow(rules))) {
    variable <- rules$variable[[index]]
    if (variable %in% names(data)) {
      attr(data[[variable]], "label") <- rules$label[[index]]
    }
  }

  data
}

run_label_vars <- function() {
  rules <- load_label_var_rules(refresh = TRUE)
  output_path <- file.path(pmgsy_config$pmgsytmp, "label_vars.csv")
  utils::write.csv(rules, output_path, row.names = FALSE)

  invisible(list(rules = rules, output_path = output_path))
}
