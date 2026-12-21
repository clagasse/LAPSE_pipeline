################################################################################
# Title: Full Data CSV & Appendix Exports for LAPSE_dashboard and Manuscript
# Purpose:
#   Exports legislation_output.csv, paragraph_output.csv, and manuscript keyword
#   appendices from output/legislation.db while keeping full backwards
#   compatibility with LAPSE_dashboard/services/dataService.ts.
################################################################################

library(DBI)
library(RSQLite)
library(data.table)
library(here)
library(stringi)
library(stringr)

if (!exists("init_pipeline_root", mode = "function")) {
  utils_candidates <- c("R/utils.R", "LAPSE_pipeline/R/utils.R")
  utils_path <- utils_candidates[file.exists(utils_candidates)][1]
  if (is.na(utils_path)) stop("Cannot locate R/utils.R")
  source(utils_path)
}
init_pipeline_root()

run_csv_outputs <- function() {
  db_path <- here("output", "legislation.db")
  if (!file.exists(db_path)) stop("Database not found at: ", db_path)

  output_dir <- here("output")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  conn <- dbConnect(SQLite(), dbname = db_path)
  on.exit(dbDisconnect(conn), add = TRUE)

  norm_key <- function(x) {
    k <- str_squish(gsub("[^a-z0-9]+", " ", tolower(clean_legislative_text(x))))
    gsub("\\bmaa nulth\\b", "maanulth", k)
  }

  ## 1. legislation_output.csv ----
  legislation_metadata <- as.data.table(dbReadTable(conn, "LegislationMetadata"))
  setnames(legislation_metadata, names(legislation_metadata), tolower(names(legislation_metadata)))
  if (!"act_name_key" %in% names(legislation_metadata)) {
    legislation_metadata[, act_name_key := norm_key(act_name)]
  }

  if ("agencies" %in% dbListTables(conn)) {
    agencies <- as.data.table(dbReadTable(conn, "agencies"))
    setnames(agencies, names(agencies), tolower(names(agencies)))
    agencies[, agency := trimws(agency)]
    if (!"act_name_key" %in% names(agencies)) {
      agencies[, act_name_key := norm_key(act_name)]
    }
    agencies_agg <- agencies[, .(agencies = paste(unique(agency), collapse = "; ")), by = act_name_key]
    legislation_metadata <- merge(legislation_metadata, agencies_agg, by = "act_name_key", all.x = TRUE)
  } else {
    legislation_metadata[, agencies := NA_character_]
  }

  # Keep legacy columns first, append XML metadata columns
  desired_meta_cols <- c(
    "legislation_id", "jurisdiction", "legislation_type", "act_name", "legislation_name", "url", "agencies",
    "instrument_id", "instrument_subtype", "consolidation_date", "last_amended_date", "enabling_act_id"
  )
  legislation_metadata <- legislation_metadata[, intersect(desired_meta_cols, names(legislation_metadata)), with = FALSE]
  setorder(legislation_metadata, legislation_id)

  meta_output_file <- file.path(output_dir, "legislation_output.csv")
  fwrite(legislation_metadata, meta_output_file, sep = ",", na = "", quote = TRUE)

  ## 2. paragraph_output.csv ----
  paragraphs <- as.data.table(dbReadTable(conn, "LegislationParagraphs"))
  setnames(paragraphs, names(paragraphs), tolower(names(paragraphs)))
  paragraphs[, paragraph := clean_legislative_text(paragraph)]
  paragraphs[, heading := clean_legislative_text(heading)]

  labels <- as.data.table(dbReadTable(conn, "paragraph_label_table"))
  setnames(labels, names(labels), tolower(names(labels)))

  mgmt_domain_labels <- labels[label_type == "Management Domain", .(
    management_domain = paste(unique(label_value[!is.na(label_value)]), collapse = "; "),
    mgmt_d_keyword = paste(unique(keyword[!is.na(keyword)]), collapse = "; ")
  ), by = paragraph_id]
  mgmt_domain_labels[management_domain == "", management_domain := NA_character_]
  mgmt_domain_labels[mgmt_d_keyword == "", mgmt_d_keyword := NA_character_]

  clause_type_labels <- labels[label_type == "Clause Type", .(
    clause_type = paste(unique(label_value[!is.na(label_value)]), collapse = "; "),
    clause_type_keyword = paste(unique(keyword[!is.na(keyword)]), collapse = "; ")
  ), by = paragraph_id]
  clause_type_labels[clause_type == "", clause_type := NA_character_]
  clause_type_labels[clause_type_keyword == "", clause_type_keyword := NA_character_]

  iucn_labels <- labels[label_type == "IUCN", .(
    iucn_l2 = paste(unique(label_value[!is.na(label_value)]), collapse = "; ")
  ), by = paragraph_id]
  iucn_labels[iucn_l2 == "", iucn_l2 := NA_character_]

  extra_labels <- labels[, .(
    scope = paste(unique(scope[!is.na(scope)]), collapse = "; "),
    h_category = paste(unique(h_category[!is.na(h_category)]), collapse = "; "),
    label_sources = paste(unique(match_source[!is.na(match_source)]), collapse = "; ")
  ), by = paragraph_id]
  extra_labels[scope == "", scope := NA_character_]
  extra_labels[h_category == "", h_category := NA_character_]
  extra_labels[label_sources == "", label_sources := NA_character_]

  deontic_labels <- labels[label_type == "Deontic", .(
    deontic_modality = paste(unique(label_value[!is.na(label_value)]), collapse = "; ")
  ), by = paragraph_id]
  deontic_labels[deontic_modality == "", deontic_modality := NA_character_]

  eco_labels <- labels[label_type == "Ecosystem Realm", .(
    ecosystem_realm = paste(sort(unique(label_value[!is.na(label_value)])), collapse = "; ")
  ), by = paragraph_id]
  eco_labels[ecosystem_realm == "", ecosystem_realm := NA_character_]

  scale_labels <- labels[label_type == "Spatial Scale", .(
    spatial_scale = paste(sort(unique(label_value[!is.na(label_value)])), collapse = "; ")
  ), by = paragraph_id]
  scale_labels[spatial_scale == "", spatial_scale := NA_character_]

  full_data <- copy(paragraphs)
  full_data <- merge(full_data, mgmt_domain_labels, by = "paragraph_id", all.x = TRUE)
  full_data <- merge(full_data, clause_type_labels, by = "paragraph_id", all.x = TRUE)
  full_data <- merge(full_data, iucn_labels, by = "paragraph_id", all.x = TRUE)
  full_data <- merge(full_data, extra_labels, by = "paragraph_id", all.x = TRUE)
  full_data <- merge(full_data, deontic_labels, by = "paragraph_id", all.x = TRUE)
  full_data <- merge(full_data, eco_labels, by = "paragraph_id", all.x = TRUE)
  full_data <- merge(full_data, scale_labels, by = "paragraph_id", all.x = TRUE)

  if ("actionable_clauses" %in% dbListTables(conn)) {
    ac <- as.data.table(dbReadTable(conn, "actionable_clauses"))
    setnames(ac, names(ac), tolower(names(ac)))
    ac <- ac[, intersect(c(
      "paragraph_id", "actionable_type", "responsible_official", "discretion_type",
      "igt_statement_type", "has_condition", "has_or_else", "context_source"
    ), names(ac)), with = FALSE]
    full_data <- merge(full_data, ac, by = "paragraph_id", all.x = TRUE)
  } else {
    full_data[, `:=`(
      actionable_type = NA_character_, responsible_official = NA_character_,
      discretion_type = NA_character_, igt_statement_type = NA_character_,
      has_condition = NA, has_or_else = NA, context_source = NA_character_
    )]
  }

  desired_para_cols <- c(
    "paragraph_id", "legislation_id", "section", "heading", "paragraph",
    "management_domain", "mgmt_d_keyword", "clause_type", "clause_type_keyword",
    "actionable_type", "responsible_official", "discretion_type",
    "iucn_l2", "scope", "h_category", "element_type",
    "parent_paragraph_id", "root_paragraph_id", "clause_depth",
    "deontic_modality", "ecosystem_realm", "spatial_scale",
    "igt_statement_type", "has_condition", "has_or_else", "context_source",
    "label_sources"
  )
  full_data <- full_data[, intersect(desired_para_cols, names(full_data)), with = FALSE]
  setkey(full_data, paragraph_id)

  para_output_file <- file.path(output_dir, "paragraph_output.csv")
  fwrite(full_data, para_output_file, sep = ",", na = "", quote = TRUE)

  ## 3. Manuscript Appendix CSV Exports ----
  if ("domain_keywords" %in% dbListTables(conn) && "taxonomy" %in% dbListTables(conn)) {
    dom_kw <- as.data.table(dbReadTable(conn, "domain_keywords"))
    tax <- as.data.table(dbReadTable(conn, "taxonomy"))
    dom_merged <- merge(
      dom_kw,
      unique(tax[, .(activity_l1, activity_l2, management_domain, threat_category)]),
      by = c("activity_l2", "management_domain"),
      all.x = TRUE
    )
    dom_appendix <- dom_merged[, .(
      keywords = paste(sort(unique(keyword)), collapse = "; "),
      exclude_patterns = paste(sort(unique(exclude_pattern[!is.na(exclude_pattern) & nzchar(exclude_pattern)])), collapse = " | ")
    ), by = .(keyword_list, threat_category, management_domain, activity_l1, activity_l2, scope, h_category)]
    dom_appendix[exclude_patterns == "", exclude_patterns := NA_character_]
    setorder(dom_appendix, keyword_list, management_domain, activity_l2, na.last = TRUE)
    fwrite(dom_appendix, file.path(output_dir, "LAPSE_keywords_appendix.csv"), quote = TRUE, na = "")
  }

  if ("clause_intent_keywords" %in% dbListTables(conn)) {
    int_kw <- as.data.table(dbReadTable(conn, "clause_intent_keywords"))
    if (!"igt_component" %in% names(int_kw)) int_kw[, igt_component := NA_character_]
    int_appendix <- int_kw[, .(
      keywords = paste(sort(unique(keyword)), collapse = "; "),
      exclude_patterns = paste(sort(unique(exclude_pattern[!is.na(exclude_pattern) & nzchar(exclude_pattern)])), collapse = " | ")
    ), by = .(source_group, category, subtype, igt_component)]
    int_appendix[exclude_patterns == "", exclude_patterns := NA_character_]
    setorder(int_appendix, source_group, category, subtype, na.last = TRUE)
    fwrite(int_appendix, file.path(output_dir, "LAPSE_clause_intent_appendix.csv"), quote = TRUE, na = "")
  }

  if ("ecosystem_realm_keywords" %in% dbListTables(conn)) {
    eco_kw <- as.data.table(dbReadTable(conn, "ecosystem_realm_keywords"))
    eco_appendix <- eco_kw[, .(
      keywords = paste(sort(unique(keyword)), collapse = "; "),
      exclude_patterns = paste(sort(unique(exclude_pattern[!is.na(exclude_pattern) & nzchar(exclude_pattern)])), collapse = " | ")
    ), by = .(ecosystem_realm, spatial_scale)]
    eco_appendix[exclude_patterns == "", exclude_patterns := NA_character_]
    setorder(eco_appendix, ecosystem_realm, spatial_scale)
    fwrite(eco_appendix, file.path(output_dir, "LAPSE_ecosystem_realm_appendix.csv"), quote = TRUE, na = "")
  }

  cat(sprintf("Exported legislation_output.csv (%d rows), paragraph_output.csv (%d rows), and appendix CSVs.\n",
              nrow(legislation_metadata), nrow(full_data)))
  invisible(TRUE)
}

if (sys.nframe() == 0) {
  run_csv_outputs()
  notify_done()
}
