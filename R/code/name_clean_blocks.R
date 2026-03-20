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
if (!exists("parse_stata_replace_rules", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "name_clean.R"), chdir = FALSE)
}

load_name_clean_block_rules <- local({
  cache <- NULL

  function(refresh = FALSE) {
    if (is.null(cache) || isTRUE(refresh)) {
      cache <<- parse_stata_replace_rules(
        file.path(pmgsy_config$vendor_code, "name_clean_blocks.do"),
        targets = c("block", "block_name")
      )
    }

    cache
  }
})

apply_name_clean_blocks <- function(data, rules = load_name_clean_block_rules()) {
  for (variable in intersect(c("state_name", "district_name", "block", "block_name"), names(data))) {
    data[[variable]] <- normalize_india_name(data[[variable]])
  }

  apply_replace_rules(data, rules)
}

run_name_clean_blocks <- function() {
  rules <- load_name_clean_block_rules(refresh = TRUE)
  output_path <- file.path(pmgsy_config$pmgsytmp, "name_clean_blocks_rules.csv")
  utils::write.csv(rules, output_path, row.names = FALSE)

  invisible(list(rules = rules, output_path = output_path))
}
