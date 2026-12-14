################################################################################
# Title: Database Paragraph & Definition Tables (XML-Backed)
# Purpose:
#   Parses Federal LIMS XML and BC Laws CiviX XML for all statutes in
#   LegislationMetadata, preserving Legistics hierarchy and definitions.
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
source(here("01_database_legislation.R"))

run_database_paragraphs <- function() {
  db_path <- here("output", "legislation.db")
  if (!file.exists(db_path)) stop("Missing output/legislation.db; run 01_database_legislation.R first.")

  conn <- dbConnect(SQLite(), dbname = db_path)
  on.exit(dbDisconnect(conn), add = TRUE)

  legislation_table <- as.data.table(dbReadTable(conn, "LegislationMetadata"))
  n_stat <- nrow(legislation_table)
  cat(sprintf("Parsing XML clauses for %d statutes...\n", n_stat))

  all_paras <- vector("list", n_stat)
  all_defs <- vector("list", n_stat)
  bad_files <- character()

  for (i in seq_len(n_stat)) {
    row <- legislation_table[i]
    xml_paths <- get_cached_xml_paths(row)
    if (length(xml_paths) == 0) {
      bad_files <- c(bad_files, row$instrument_id)
      next
    }

    parsed <- tryCatch({
      if (row$source_format == "federal_xml") {
        parse_federal_xml(xml_paths[1], row$legislation_id)
      } else {
        parse_bc_xml(xml_paths, row$legislation_id)
      }
    }, error = function(e) {
      warning(sprintf("XML parse error in %s (%s): %s", row$legislation_name, row$instrument_id, e$message))
      bad_files <<- c(bad_files, row$instrument_id)
      NULL
    })

    if (!is.null(parsed)) {
      all_paras[[i]] <- parsed$paragraphs
      all_defs[[i]] <- parsed$definitions
    }

    if (i %% 25 == 0 || i == n_stat) {
      cat(sprintf("  Parsed %d/%d statutes\n", i, n_stat))
    }
  }

  paragraph_table <- rbindlist(Filter(Negate(is.null), all_paras), fill = TRUE)
  definitions_table <- rbindlist(Filter(Negate(is.null), all_defs), fill = TRUE)

  # Clean and assign primary keys
  paragraph_table <- paragraph_table[!is.na(Section) & !is.na(Paragraph) & nzchar(Paragraph)]
  paragraph_table[, paragraph_id := .I]
  setcolorder(paragraph_table, c(
    "paragraph_id", "legislation_id", "Section", "Heading", "Paragraph",
    "subsection_label", "paragraph_label", "subparagraph_label",
    "element_type", "section_heading", "lims_id",
    "inforce_start_date", "last_amended_date"
  ))

  if (nrow(definitions_table) > 0) {
    definitions_table[, definition_id := .I]
    setcolorder(definitions_table, c("definition_id", "legislation_id", "Section", "defined_term", "definition_text", "lims_id"))
  }

  dbWriteTable(conn, "LegislationParagraphs", paragraph_table, overwrite = TRUE)
  dbWriteTable(conn, "LegislationDefinitions", definitions_table, overwrite = TRUE)

  # Create SQLite indexes for downstream joins and dashboard queries
  dbExecute(conn, "CREATE INDEX IF NOT EXISTS idx_para_leg_sec ON LegislationParagraphs (legislation_id, Section)")
  dbExecute(conn, "CREATE INDEX IF NOT EXISTS idx_para_id ON LegislationParagraphs (paragraph_id)")

  if (length(bad_files) > 0) {
    writeLines(bad_files, here("output", "bad_xml_files.txt"))
    stop(sprintf("Failed to parse %d XML files: %s", length(bad_files), paste(bad_files, collapse = ", ")))
  }

  cat(sprintf("Saved LegislationParagraphs (%d clauses) and LegislationDefinitions (%d terms).\n",
              nrow(paragraph_table), nrow(definitions_table)))
  invisible(list(paragraphs = paragraph_table, definitions = definitions_table))
}

if (sys.nframe() == 0) {
  run_database_paragraphs()
  notify_done()
}
