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
if (!exists("store_val_tpl", mode = "function")) {
  source(file.path(pmgsy_config$r_code, "stata-tex", "stata-tex.R"), chdir = FALSE)
}

run_nss_manlab_sect_shares <- function() {
  input_path <- Sys.getenv(
    "NSS68_FILE",
    unset = file.path(pmgsy_config$root, "external", "nss", "nss_sch10.dta")
  )
  required_inputs <- c(nss_schedule10 = input_path)
  report <- write_dependency_report(
    name = "nss_manlab_sect_shares",
    required_inputs = required_inputs,
    expected_outputs = c(
      file.path(pmgsy_config$pmgsytmp, "nss_manlab_sectors.csv"),
      file.path(pmgsy_config$out, "nss_manlab_sectors.tex")
    ),
    notes = c(
      "Requires external NSS Schedule 10 microdata.",
      "If the input exists, this mirror computes the sector shares in R."
    )
  )
  if (length(report$missing)) {
    stop("Missing required inputs for nss_manlab_sect_shares. See: ", report$path, call. = FALSE)
  }

  data <- as.data.frame(haven::read_dta(input_path))
  prim_nco <- as.character(data$prim_nco)
  prim_nic <- suppressWarnings(as.numeric(as.character(data$prim_nic)))
  hhwt <- suppressWarnings(as.numeric(as.character(data$hhwt)))
  keep <- grepl("^9[13][0-9]", prim_nco) & !is.na(prim_nic) & !(prim_nic >= 0 & prim_nic <= 4000)
  data <- data[keep, , drop = FALSE]
  prim_nic <- prim_nic[keep]
  hhwt <- hhwt[keep]

  shares <- data.frame(
    domestic = prim_nic >= 96000 & prim_nic <= 97999,
    manuf_brick = prim_nic >= 23000 & prim_nic <= 23999,
    retail = prim_nic >= 47000 & prim_nic <= 47999,
    transport = prim_nic >= 49000 & prim_nic <= 49999,
    constr = prim_nic >= 41000 & prim_nic <= 43999,
    stringsAsFactors = FALSE
  )
  shares$other <- !(shares$domestic | shares$manuf_brick | shares$retail | shares$transport | shares$constr)
  shares$total <- TRUE

  output_csv <- file.path(pmgsy_config$pmgsytmp, "nss_manlab_sectors.csv")
  if (file.exists(output_csv)) {
    unlink(output_csv)
  }

  for (variable in c("domestic", "manuf_brick", "retail", "transport", "constr", "other", "total")) {
    store_val_tpl(
      using = output_csv,
      name = paste0(variable, "_share"),
      value = stats::weighted.mean(as.numeric(shares[[variable]]), hhwt, na.rm = TRUE),
      format = "%5.2f"
    )
  }

  output_table <- file.path(pmgsy_config$out, "nss_manlab_sectors.tex")
  table_from_tpl(
    template = file.path(pmgsy_config$table_templates, "nss_manlab_sectors_tpl.tex"),
    replacement = output_csv,
    output = output_table
  )

  invisible(list(output_csv = output_csv, output_table = output_table))
}
