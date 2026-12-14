################################################################################
# Title: Agency, CU, and Supporting Data Processing Script
# Purpose:
#   Loads supporting data tables (agencies, conservation units, designatable
#   units, legislation URLs, and actionable clause keywords) into legislation.db.
################################################################################

library(here)
library(data.table)
library(DBI)
library(RSQLite)

if (!exists("init_pipeline_root", mode = "function")) {
  utils_candidates <- c("R/utils.R", "LAPSE_pipeline/R/utils.R")
  utils_path <- utils_candidates[file.exists(utils_candidates)][1]
  if (is.na(utils_path)) stop("Cannot locate R/utils.R")
  source(utils_path)
}
init_pipeline_root()

read_csv_clean <- function(filepath) {
  dt <- fread(file = filepath, encoding = "UTF-8")
  old_names <- names(dt)
  new_names <- gsub("^\ufeff", "", old_names)
  new_names <- gsub("^\xef\xbb\xbf", "", new_names)
  if (!identical(old_names, new_names)) setnames(dt, new_names)
  dt
}

run_database_cu <- function() {
  agencies <- read_csv_clean(here("data", "agencies.csv"))
  if ("agency" %in% names(agencies)) {
    agencies[, agency := clean_legislative_text(agency)]
  }
  if ("act_name" %in% names(agencies)) {
    agencies[, act_name := clean_legislative_text(act_name)]
    agencies[, act_name_key := gsub("\\bmaa nulth\\b", "maanulth", str_squish(gsub("[^a-z0-9]+", " ", tolower(act_name))))]
  }
  cu_ranking <- read_csv_clean(here("data", "cu_ranking.csv"))
  du_list <- read_csv_clean(here("data", "du_list.csv"))
  legislation_url <- read_csv_clean(here("data", "legislation_url.csv"))
  if ("legislation_name" %in% names(legislation_url)) {
    legislation_url[, legislation_name := clean_legislative_text(legislation_name)]
  }
  actionable_clause_keywords <- read_csv_clean(here("data", "actionable_clause_keywords.csv"))

  output_dir <- here("output")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  conn <- dbConnect(SQLite(), dbname = file.path(output_dir, "legislation.db"))
  on.exit(dbDisconnect(conn), add = TRUE)

  dbWriteTable(conn, "agencies", agencies, overwrite = TRUE)
  dbWriteTable(conn, "cu_ranking", cu_ranking, overwrite = TRUE)
  dbWriteTable(conn, "du_list", du_list, overwrite = TRUE)
  dbWriteTable(conn, "legislation_url", legislation_url, overwrite = TRUE)
  dbWriteTable(conn, "actionable_clause_keywords", actionable_clause_keywords, overwrite = TRUE)

  cat(sprintf("Saved supporting tables (agencies=%d, cu_ranking=%d, du_list=%d).\n",
              nrow(agencies), nrow(cu_ranking), nrow(du_list)))
  invisible(TRUE)
}

if (sys.nframe() == 0) {
  run_database_cu()
  notify_done()
}
