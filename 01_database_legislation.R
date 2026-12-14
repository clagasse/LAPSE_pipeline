################################################################################
# Title: Database Legislation Metadata Table (XML-Backed)
# Purpose:
#   Builds LegislationMetadata, StatuteManifest, and PipelineMetadata tables in
#   output/legislation.db from data/statute_manifest.csv and cached XML files.
################################################################################

library(here)
library(data.table)
library(xml2)
library(stringi)
library(stringr)
library(DBI)
library(RSQLite)

if (!exists("init_pipeline_root", mode = "function")) {
  utils_candidates <- c("R/utils.R", "LAPSE_pipeline/R/utils.R")
  utils_path <- utils_candidates[file.exists(utils_candidates)][1]
  if (is.na(utils_path)) stop("Cannot locate R/utils.R")
  source(utils_path)
}
init_pipeline_root()

source(here("R", "parse_federal_xml.R"))
source(here("R", "parse_bc_xml.R"))

#' Resolve cached XML file path(s) for a manifest row
get_cached_xml_paths <- function(row) {
  if (row$source_format == "federal_xml") {
    repo_dir <- here("data", "raw_xml", "federal_repo")
    p <- file.path(repo_dir, row$source_locator)
    if (file.exists(p)) return(p)
    sub_dir <- dirname(p)
    if (dir.exists(sub_dir)) {
      candidates <- list.files(sub_dir, pattern = "\\.xml$", full.names = TRUE)
      norm <- function(x) tolower(gsub("[^a-z0-9]", "", x))
      hits <- candidates[norm(tools::file_path_sans_ext(basename(candidates))) == norm(row$instrument_id)]
      if (length(hits) >= 1) return(hits[1])
    }
    return(character(0))
  }

  bc_root <- here("data", "raw_xml", "provincial")
  single_file <- file.path(bc_root, paste0(row$instrument_id, ".xml"))
  if (file.exists(single_file)) return(single_file)

  part_dir <- file.path(bc_root, row$instrument_id)
  if (dir.exists(part_dir)) {
    parts <- sort(list.files(part_dir, pattern = "\\.xml$", full.names = TRUE))
    if (length(parts) > 0) return(parts)
  }
  character(0)
}

run_database_legislation <- function() {
  manifest <- fread(here("data", "statute_manifest.csv"), colClasses = "character", encoding = "UTF-8")
  included <- manifest[include == "TRUE"]
  if (nrow(included) == 0) stop("No included statutes found in data/statute_manifest.csv")

  # Load agencies for act_name normalization check
  agencies_dt <- fread(here("data", "agencies.csv"), colClasses = "character", encoding = "UTF-8")
  norm_key <- function(x) {
    k <- str_squish(gsub("[^a-z0-9]+", " ", tolower(clean_legislative_text(x))))
    gsub("\\bmaa nulth\\b", "maanulth", k)
  }
  agencies_dt[, act_key := norm_key(act_name)]

  meta_rows <- vector("list", nrow(included))
  bad_files <- character()

  for (i in seq_len(nrow(included))) {
    r <- included[i]
    xml_paths <- get_cached_xml_paths(r)
    if (length(xml_paths) == 0) {
      bad_files <- c(bad_files, r$instrument_id)
      next
    }

    parsed_meta <- tryCatch({
      if (r$source_format == "federal_xml") {
        parse_federal_metadata(xml_paths[1], r)
      } else {
        parse_bc_metadata(xml_paths, r)
      }
    }, error = function(e) {
      warning(sprintf("Metadata parse failed for %s: %s", r$instrument_id, e$message))
      bad_files <<- c(bad_files, r$instrument_id)
      NULL
    })

    if (is.null(parsed_meta)) next

    act_name_val <- if (!is.na(r$act_name) && nzchar(r$act_name)) {
      r$act_name
    } else if (!is.na(parsed_meta$enabling_act_name) && nzchar(parsed_meta$enabling_act_name)) {
      parsed_meta$enabling_act_name
    } else {
      r$legislation_name
    }

    meta_rows[[i]] <- data.table(
      legislation_id = as.integer(i),
      instrument_id = r$instrument_id,
      jurisdiction = r$jurisdiction,
      legislation_type = r$legislation_type,
      instrument_subtype = r$instrument_subtype,
      act_name = act_name_val,
      act_name_key = norm_key(act_name_val),
      legislation_name = r$legislation_name,
      official_title = parsed_meta$official_title %||% r$legislation_name,
      instrument_number = parsed_meta$instrument_number %||% NA_character_,
      enabling_act_id = parsed_meta$enabling_act_id %||% NA_character_,
      consolidation_date = parsed_meta$consolidation_date %||% NA_character_,
      last_amended_date = parsed_meta$last_amended_date %||% NA_character_,
      source_format = r$source_format,
      source_locator = r$source_locator,
      url = r$url
    )
  }

  legislation_table <- rbindlist(Filter(Negate(is.null), meta_rows), fill = TRUE)

  # Check agency join coverage
  unmatched_agencies <- setdiff(unique(legislation_table$act_name_key), unique(agencies_dt$act_key))
  if (length(unmatched_agencies) > 0) {
    cat(sprintf("Note: %d act_name_key values have no entry in data/agencies.csv.\n", length(unmatched_agencies)))
  }

  # Pipeline provenance metadata
  fetch_meta_path <- here("data", "raw_xml", "fetch_metadata.csv")
  fetch_meta <- if (file.exists(fetch_meta_path)) fread(fetch_meta_path, colClasses = "character") else data.table()
  pipeline_sha <- tryCatch(
    trimws(system2("git", c("-C", shQuote(here()), "rev-parse", "HEAD"), stdout = TRUE)[1]),
    error = function(e) NA_character_
  )
  pipeline_meta <- data.table(
    run_timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    lapse_pipeline_sha = pipeline_sha %||% NA_character_,
    federal_xml_sha = if (nrow(fetch_meta[source == "federal_laws_lois_xml"]) > 0) fetch_meta[source == "federal_laws_lois_xml"]$version_or_sha[1] else NA_character_,
    bc_fetch_date = if (nrow(fetch_meta[source == "bc_civix_xml"]) > 0) fetch_meta[source == "bc_civix_xml"]$version_or_sha[1] else NA_character_,
    n_included_statutes = nrow(legislation_table),
    n_excluded_statutes = nrow(manifest[include != "TRUE"])
  )

  output_dir <- here("output")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  db_path <- file.path(output_dir, "legislation.db")
  conn <- dbConnect(SQLite(), dbname = db_path)
  on.exit(dbDisconnect(conn), add = TRUE)

  dbWriteTable(conn, "LegislationMetadata", legislation_table, overwrite = TRUE)
  dbWriteTable(conn, "StatuteManifest", manifest, overwrite = TRUE)
  dbWriteTable(conn, "PipelineMetadata", pipeline_meta, overwrite = TRUE)

  if (length(bad_files) > 0) {
    stop(sprintf("Failed to load XML metadata for %d statutes: %s", length(bad_files), paste(bad_files, collapse = ", ")))
  }

  cat(sprintf("Saved LegislationMetadata (%d statutes) to %s\n", nrow(legislation_table), db_path))
  invisible(legislation_table)
}

if (sys.nframe() == 0) {
  run_database_legislation()
  notify_done()
}
