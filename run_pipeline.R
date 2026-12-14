################################################################################
# Title: Master LAPSE Pipeline Runner
# Purpose:
#   Executes the complete XML-backed LAPSE pipeline end-to-end (steps 00 - 06)
#   and prints timing and summary metrics.
################################################################################

utils_candidates <- c("R/utils.R", "LAPSE_pipeline/R/utils.R")
utils_path <- utils_candidates[file.exists(utils_candidates)][1]
if (is.na(utils_path)) stop("Cannot locate R/utils.R")
source(utils_path)
init_pipeline_root()

source("00_fetch_xml.R")
source("01_database_legislation.R")
source("02_database_paragraphs.R")
source("03_database_labels.R")
source("04_database_cu.R")
source("05_actionable_clauses.R")
source("06_csv_outputs.R")

run_full_pipeline <- function(refresh_federal = FALSE, refresh_bc = FALSE) {
  t0 <- Sys.time()
  steps <- list(
    list(name = "00_fetch_xml", fn = function() run_fetch_xml(refresh_federal = refresh_federal, refresh_bc = refresh_bc)),
    list(name = "01_database_legislation", fn = run_database_legislation),
    list(name = "02_database_paragraphs", fn = run_database_paragraphs),
    list(name = "03_database_labels", fn = run_database_labels),
    list(name = "04_database_cu", fn = run_database_cu),
    list(name = "05_actionable_clauses", fn = run_actionable_clauses),
    list(name = "06_csv_outputs", fn = run_csv_outputs)
  )

  for (st in steps) {
    cat(sprintf("\n=== Running %s ===\n", st$name))
    s_t0 <- Sys.time()
    st$fn()
    cat(sprintf("Finished %s in %.1f s\n", st$name, as.numeric(difftime(Sys.time(), s_t0, units = "secs"))))
  }

  cat(sprintf("\nAll pipeline steps completed in %.1f s.\n",
              as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}

if (sys.nframe() == 0) {
  run_full_pipeline(refresh_federal = FALSE, refresh_bc = FALSE)
  notify_done()
}
