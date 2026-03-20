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

parse_stata_conditions <- function(condition_text) {
  parts <- trimws(strsplit(condition_text, "&", fixed = TRUE)[[1]])
  rules <- lapply(parts, function(part) {
    match <- regmatches(
      part,
      regexec('^([A-Za-z0-9_]+)\\s*==\\s*"([^"]*)"$', part, perl = TRUE)
    )[[1]]
    if (!length(match)) {
      return(NULL)
    }
    setNames(match[[3]], match[[2]])
  })
  Filter(Negate(is.null), rules)
}

parse_stata_replace_rules <- function(path, targets = character()) {
  lines <- trimws(readLines(path, warn = FALSE))
  lines <- lines[grepl("^replace ", lines)]

  parsed <- lapply(lines, function(line) {
    match <- regmatches(
      line,
      regexec('^replace\\s+([A-Za-z0-9_]+)\\s*=\\s*"([^"]*)"\\s+if\\s+(.+)$', line, perl = TRUE)
    )[[1]]
    if (!length(match)) {
      return(NULL)
    }

    target <- match[[2]]
    if (length(targets) && !(target %in% targets)) {
      return(NULL)
    }

    conditions <- parse_stata_conditions(match[[4]])
    if (!length(conditions)) {
      return(NULL)
    }

    rule <- list(target = target, replacement = match[[3]])
    for (condition in conditions) {
      rule[names(condition)] <- unname(condition)
    }
    as.data.frame(rule, stringsAsFactors = FALSE)
  })
  parsed <- Filter(Negate(is.null), parsed)

  if (!length(parsed)) {
    return(data.frame())
  }

  all_columns <- unique(unlist(lapply(parsed, names)))
  parsed <- lapply(parsed, function(rule) {
    missing <- setdiff(all_columns, names(rule))
    for (column in missing) {
      rule[[column]] <- NA_character_
    }
    rule[all_columns]
  })

  do.call(rbind, parsed)
}

normalize_india_name <- function(x) {
  if (!length(x)) {
    return(x)
  }

  x <- as.character(x)
  missing <- is.na(x)
  x[missing] <- ""
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT", sub = "")
  x <- tolower(trimws(x))
  x <- gsub(" ", "", x, fixed = TRUE)
  x <- gsub("\\)", "", x)
  x <- gsub("\\(", "", x)
  x <- gsub("0", "a", x, fixed = TRUE)
  x <- gsub("-1", "i", x, fixed = TRUE)
  x <- gsub("-2", "ii", x, fixed = TRUE)
  x <- gsub("-3", "iii", x, fixed = TRUE)
  x <- gsub("-", "", x, fixed = TRUE)
  x <- gsub("[^0-9a-z,+=_]", "", x, perl = TRUE)
  x[missing] <- NA_character_
  x
}

apply_replace_rules <- function(data, rules) {
  if (!nrow(rules)) {
    return(data)
  }

  condition_columns <- setdiff(names(rules), c("target", "replacement"))

  for (index in seq_len(nrow(rules))) {
    target <- rules$target[[index]]
    if (!(target %in% names(data))) {
      next
    }

    mask <- rep(TRUE, nrow(data))
    for (column in condition_columns) {
      value <- rules[[column]][[index]]
      if (is.na(value) || !nzchar(value)) {
        next
      }
      if (!(column %in% names(data))) {
        mask <- rep(FALSE, nrow(data))
        break
      }
      mask <- mask & !is.na(data[[column]]) & as.character(data[[column]]) == value
    }

    data[[target]][mask] <- rules$replacement[[index]]
  }

  data
}

load_name_clean_rules <- local({
  cache <- NULL

  function(refresh = FALSE) {
    if (is.null(cache) || isTRUE(refresh)) {
      cache <<- parse_stata_replace_rules(
        file.path(pmgsy_config$vendor_code, "name_clean.do"),
        targets = c("state_name", "district_name")
      )
    }

    cache
  }
})

apply_name_clean <- function(
  data,
  vars = intersect(c("state_name", "district_name", "block_name", "village_name"), names(data)),
  rules = load_name_clean_rules()
) {
  for (variable in vars) {
    data[[variable]] <- normalize_india_name(data[[variable]])
  }

  apply_replace_rules(data, rules)
}

run_name_clean <- function() {
  rules <- load_name_clean_rules(refresh = TRUE)
  output_path <- file.path(pmgsy_config$pmgsytmp, "name_clean_rules.csv")
  utils::write.csv(rules, output_path, row.names = FALSE)

  invisible(list(rules = rules, output_path = output_path))
}
