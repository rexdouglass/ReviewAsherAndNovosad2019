args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
script_path <- if (length(file_arg)) {
  normalizePath(sub("^--file=", "", file_arg[[1]]), winslash = "/", mustWork = TRUE)
} else {
  NA_character_
}
upstream_dir <- Sys.getenv("UPSTREAM", unset = "")
if (!nzchar(upstream_dir)) {
  if (!is.na(script_path)) {
    upstream_dir <- normalizePath(file.path(dirname(script_path), ".."), winslash = "/", mustWork = TRUE)
  } else if (dir.exists("upstream")) {
    upstream_dir <- normalizePath("upstream", winslash = "/", mustWork = TRUE)
  } else if (basename(getwd()) == "upstream") {
    upstream_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  } else {
    stop("Could not infer UPSTREAM. Set the UPSTREAM environment variable.", call. = FALSE)
  }
}
source(file.path(upstream_dir, "common.R"))

nss_dir <- file.path(upstream_dir, "nss")
files <- list.files(nss_dir, recursive = TRUE, full.names = TRUE)
files <- files[!grepl("\\.R$|\\.sh$|\\.gitkeep$|README", files, ignore.case = TRUE)]
message_line("Files in NSS staging area: ", length(files))
if (length(files)) {
  rel <- sub(paste0("^", nss_dir, "/?"), "", files)
  for (entry in rel) {
    message_line("  ", entry)
  }
} else {
  warn_missing("No NSS files found. Register at microdata.gov.in and place the download in upstream/nss.")
}

message_line("")
message_line("Manual parsing still required for NSS Schedule 10.")
message_line("Use the record-layout files shipped with the download to define fixed-width columns before writing nss_sch10.dta.")
