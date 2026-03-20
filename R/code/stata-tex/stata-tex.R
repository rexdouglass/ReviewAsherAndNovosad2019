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

format_tpl_value <- function(value, format = "%6.3f") {
  if (length(value) == 0L || is.null(value)) {
    return("")
  }
  if (is.na(value)) {
    return("")
  }
  if (is.numeric(value)) {
    return(sprintf(format, value))
  }
  as.character(value)
}

append_to_file <- function(using, string) {
  cat(string, "\n", file = using, append = TRUE, sep = "")
  invisible(using)
}

read_tpl_lines <- function(path) {
  if (!file.exists(path)) {
    return(character())
  }
  readLines(path, warn = FALSE)
}

write_tpl_lines <- function(path, lines) {
  writeLines(lines, con = path, useBytes = TRUE)
  invisible(path)
}

insert_into_file <- function(using, key, value, format = "%6.3f") {
  rendered <- format_tpl_value(value, format = format)
  lines <- read_tpl_lines(using)
  newline <- sprintf("%s,%s", key, rendered)

  if (!length(lines)) {
    write_tpl_lines(using, newline)
    return(invisible(using))
  }

  keys <- vapply(
    strsplit(lines, ",", fixed = TRUE),
    function(parts) parts[[1]],
    character(1)
  )

  if (key %in% keys) {
    lines[match(key, keys)] <- newline
  } else {
    lines <- c(lines, newline)
  }

  write_tpl_lines(using, lines)
  invisible(using)
}

count_stars <- function(p_value) {
  if (is.na(p_value)) {
    return("")
  }
  if (p_value < 0.01) {
    return("***")
  }
  if (p_value < 0.05) {
    return("**")
  }
  if (p_value < 0.10) {
    return("*")
  }
  ""
}

store_est_tpl <- function(
  using,
  name,
  estimate = NA_real_,
  std_error = NA_real_,
  p_value = NA_real_,
  n = NA_real_,
  r2 = NA_real_,
  format = "%6.3f",
  beta = FALSE,
  se = FALSE,
  p = FALSE,
  n_stat = FALSE,
  r2_stat = FALSE,
  all = FALSE
) {
  if (isTRUE(all)) {
    beta <- TRUE
    se <- TRUE
    p <- TRUE
    n_stat <- TRUE
    r2_stat <- TRUE
  }

  if (isTRUE(beta)) {
    insert_into_file(using, paste0(name, "_beta"), estimate, format = format)
    insert_into_file(
      using,
      paste0(name, "_starbeta"),
      paste0(format_tpl_value(estimate, format = format), count_stars(p_value)),
      format = format
    )
  }

  if (isTRUE(se)) {
    insert_into_file(using, paste0(name, "_se"), std_error, format = format)
  }

  if (isTRUE(p)) {
    insert_into_file(using, paste0(name, "_p"), p_value, format = "%5.2f")
  }

  if (isTRUE(n_stat)) {
    insert_into_file(using, paste0(name, "_n"), n, format = "%1.0f")
  }

  if (isTRUE(r2_stat)) {
    insert_into_file(using, paste0(name, "_r2"), r2, format = "%5.2f")
  }

  invisible(using)
}

store_val_tpl <- function(using, name, value, format = "%6.3f") {
  append_to_file(using, sprintf("%s,%s", name, format_tpl_value(value, format)))
  invisible(using)
}

table_from_tpl <- function(
  template,
  replacement,
  output,
  add_stars = FALSE,
  drop_stars = FALSE
) {
  template_lines <- paste(readLines(template, warn = FALSE), collapse = "\n")

  if (isTRUE(add_stars)) {
    template_lines <- gsub("beta\\$\\$", "starbeta$$", template_lines, fixed = TRUE)
    template_lines <- gsub("_starstarbeta\\$\\$", "_starbeta$$", template_lines, fixed = TRUE)
  }

  if (isTRUE(drop_stars)) {
    template_lines <- gsub("starbeta\\$\\$", "beta$$", template_lines, fixed = TRUE)
  }

  for (line in read_tpl_lines(replacement)) {
    parts <- strsplit(line, ",", fixed = TRUE)[[1]]
    token <- parts[[1]]
    value <- paste(parts[-1], collapse = ",")
    template_lines <- gsub(
      paste0("$$", token, "$$"),
      value,
      template_lines,
      fixed = TRUE
    )
  }

  writeLines(template_lines, con = output, useBytes = TRUE)
  invisible(output)
}
