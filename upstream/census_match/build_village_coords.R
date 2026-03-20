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
require_pkg("haven")

spatial_files <- list.files(file.path(upstream_dir, "shrug", "spatial"), pattern = "\\.dta$", full.names = TRUE)
if (!length(spatial_files)) {
  warn_missing("No SHRUG spatial statistics file found. Download the spatial module first.")
  stopless(0L)
}

spatial_path <- spatial_files[[1]]
spatial <- add_shrid_alias(haven::read_dta(spatial_path))
coord_vars <- grep("lat|lon|x_coord|y_coord|centroid", names(spatial), value = TRUE, ignore.case = TRUE)
message_line("Loaded spatial file: ", basename(spatial_path))
message_line("Coordinate-like variables: ", paste(coord_vars, collapse = ", "))

key_path <- first_existing(c(
  file.path(upstream_dir, "shrug", "shrug_pc01r_key.dta"),
  file.path(upstream_dir, "shrug", "keys", "pc01r_shrid_key.dta")
))
if (is.na(key_path)) {
  warn_missing("No PC01 key found. Cannot expand SHRID centroids back to village-level identifiers.")
  stopless(0L)
}

key <- add_shrid_alias(haven::read_dta(key_path))
coords <- merge(key, spatial, by = "shrid", all.x = TRUE)
names(coords) <- stata_safe_names(names(coords))
output_path <- file.path(upstream_dir, "census_match", "village_coords_clean.dta")
haven::write_dta(coords, output_path)
message_line("Created proxy coordinates: ", output_path)
