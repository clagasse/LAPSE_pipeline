################################################################################
# Title: Paragraph Label Table (Vectorized Word-Boundary & Exclusion Matching)
# Purpose:
#   Matches validated tidy keywords independently across Management Domain /
#   IUCN-CMP, Salmon Scope, and Clause Type axes on both Paragraph and Heading
#   text, respecting word boundaries and exclusion patterns.
################################################################################

library(here)
library(data.table)
library(RSQLite)
library(DBI)
library(stringi)
library(stringr)

if (!exists("init_pipeline_root", mode = "function")) {
  utils_candidates <- c("R/utils.R", "LAPSE_pipeline/R/utils.R")
  utils_path <- utils_candidates[file.exists(utils_candidates)][1]
  if (is.na(utils_path)) stop("Cannot locate R/utils.R")
  source(utils_path)
}
init_pipeline_root()

source(here("R", "validate_keywords.R"))

#' Escape regex metacharacters in literal keyword strings
escape_regex <- function(x) {
  stri_replace_all_regex(x, "([\\.\\+\\*\\?\\^\\$\\(\\)\\[\\]\\{\\}\\|\\\\])", "\\\\$1")
}

#' Vectorized word-boundary matching with optional exclusion pattern
match_keyword_table <- function(text_vec, ids, kw_dt, label_type_val, value_col,
                                match_source_val) {
  empty_matches <- function() {
    data.table(
      paragraph_id = integer(),
      label_type = character(),
      keyword = character(),
      label_value = character(),
      scope = character(),
      activity_l1 = character(),
      activity_l2 = character(),
      h_category = character(),
      match_source = character()
    )
  }
  if (nrow(kw_dt) == 0 || length(text_vec) == 0) return(empty_matches())

  # Normalize punctuation to spaces so multi-word phrases and hyphenated terms match cleanly
  clean_vec <- str_squish(tolower(stri_replace_all_regex(fifelse(is.na(text_vec), "", text_vec), "[[:punct:]]+", " ")))
  non_empty <- which(nzchar(clean_vec))
  if (length(non_empty) == 0) return(empty_matches())

  clean_sub <- clean_vec[non_empty]
  ids_sub <- ids[non_empty]

  # Precompute stripped text per unique exclude_pattern
  excl_vals <- unique(kw_dt$exclude_pattern[nzchar(kw_dt$exclude_pattern)])
  stripped_cache <- list()
  for (ep in excl_vals) {
    stripped_cache[[ep]] <- str_squish(stri_replace_all_regex(clean_sub, paste0("(?i)", ep), " "))
  }

  hits <- vector("list", nrow(kw_dt))
  for (i in seq_len(nrow(kw_dt))) {
    kw <- kw_dt$keyword[i]
    ep <- kw_dt$exclude_pattern[i]
    haystack <- if (nzchar(ep)) stripped_cache[[ep]] else clean_sub
    pat <- paste0("(?i)(?<![[:alnum:]_])", escape_regex(kw), "(?![[:alnum:]_])")
    idx <- which(stri_detect_regex(haystack, pat))
    if (length(idx) > 0) {
      hits[[i]] <- data.table(
        paragraph_id = ids_sub[idx],
        label_type = label_type_val,
        keyword = kw,
        label_value = if (!is.null(value_col)) rep(kw_dt[[value_col]][i], length(idx)) else NA_character_,
        scope = if ("scope" %in% names(kw_dt)) rep(kw_dt$scope[i], length(idx)) else NA_character_,
        activity_l1 = if ("activity_l1" %in% names(kw_dt)) rep(kw_dt$activity_l1[i], length(idx)) else NA_character_,
        activity_l2 = if ("activity_l2" %in% names(kw_dt)) rep(kw_dt$activity_l2[i], length(idx)) else NA_character_,
        h_category = if ("h_category" %in% names(kw_dt)) rep(kw_dt$h_category[i], length(idx)) else NA_character_,
        match_source = match_source_val
      )
    }
  }

  out <- rbindlist(Filter(Negate(is.null), hits), fill = TRUE)
  if (nrow(out) == 0) return(empty_matches())
  out
}

#' Propagate substantive ancestor labels to child clauses
#'
#' Inherits Management Domain, IUCN, Salmon Scope, Deontic, Ecosystem Realm,
#' Spatial Scale, and substantive Clause Type labels from parent/ancestor
#' clauses down to nested paragraphs, subparagraphs, and clauses with
#' match_source = "parent_clause".
#'
#' @param direct_labels data.table of direct paragraph/heading matches.
#' @param paragraph_table data.table containing paragraph_id,
#'   parent_paragraph_id, and element_type.
#' @return data.table of inherited label rows (empty if none apply).
propagate_parent_labels <- function(direct_labels, paragraph_table) {
  if (nrow(direct_labels) == 0L || !"parent_paragraph_id" %in% names(paragraph_table)) {
    return(direct_labels[0])
  }

  pt <- as.data.table(paragraph_table)
  valid_parents <- pt[element_type != "schedule_item", paragraph_id]
  parent_map <- pt[!is.na(parent_paragraph_id) & parent_paragraph_id %in% valid_parents,
                   .(paragraph_id, parent_paragraph_id)]
  if (nrow(parent_map) == 0L) return(direct_labels[0])

  # Build transitive child -> ancestor pairs (bounded at 10 hops)
  edges_list <- vector("list", 10L)
  cur_edges <- parent_map[, .(child_id = paragraph_id, ancestor_id = parent_paragraph_id)]
  edges_list[[1L]] <- cur_edges
  for (hop in 2L:10L) {
    next_edges <- merge(
      cur_edges,
      parent_map,
      by.x = "ancestor_id",
      by.y = "paragraph_id",
      allow.cartesian = FALSE
    )[!is.na(parent_paragraph_id) & parent_paragraph_id != child_id,
      .(child_id, ancestor_id = parent_paragraph_id)]
    if (nrow(next_edges) == 0L) break
    edges_list[[hop]] <- next_edges
    cur_edges <- next_edges
  }
  ancestor_pairs <- unique(rbindlist(Filter(Negate(is.null), edges_list)))
  if (nrow(ancestor_pairs) == 0L) return(direct_labels[0])

  substantive_ct <- c(
    "Authorization", "Designation", "Instruction",
    "Licensing & Exemptions", "Restrictions & Prohibitions", "Enforcement & Sanctions"
  )
  inheritable <- direct_labels[
    match_source %in% c("paragraph", "heading") & (
      label_type %in% c(
        "Salmon Scope", "IUCN", "Management Domain",
        "Ecosystem Realm", "Spatial Scale", "Deontic"
      ) | (label_type == "Clause Type" & label_value %in% substantive_ct)
    )
  ]
  if (nrow(inheritable) == 0L) return(direct_labels[0])

  inherited <- merge(
    ancestor_pairs,
    inheritable,
    by.x = "ancestor_id",
    by.y = "paragraph_id",
    allow.cartesian = TRUE
  )
  if (nrow(inherited) == 0L) return(direct_labels[0])

  inherited[, paragraph_id := child_id]
  inherited[, `:=`(ancestor_id = NULL, child_id = NULL, match_source = "parent_clause")]
  setcolorder(inherited, names(direct_labels))
  inherited
}

run_database_labels <- function() {
  db_path <- here("output", "legislation.db")
  if (!file.exists(db_path)) stop("Database not found at: ", db_path)

  kw <- load_and_validate_keywords()
  sync_legacy_keyword_csvs(kw)

  conn <- dbConnect(SQLite(), dbname = db_path)
  on.exit(dbDisconnect(conn), add = TRUE)

  paragraph_table <- as.data.table(dbReadTable(conn, "LegislationParagraphs"))
  cat(sprintf("Matching keywords across %d paragraphs...\n", nrow(paragraph_table)))

  # Enrich domain keywords with activity_l1 from taxonomy
  dom_enriched <- merge(
    kw$domain_keywords,
    unique(kw$taxonomy[, .(activity_l2, management_domain, activity_l1)]),
    by = c("activity_l2", "management_domain"),
    all.x = TRUE
  )

  iucn_kw    <- dom_enriched[keyword_list == "iucn_l2"]
  gov_kw     <- dom_enriched[keyword_list == "governance"]
  salmon_kw  <- dom_enriched[keyword_list == "salmon_scope"]
  clause_kw  <- kw$clause_intent_keywords[source_group == "clause_type"]
  deontic_kw <- kw$clause_intent_keywords[source_group == "discretionary_language"]
  realm_kw   <- kw$ecosystem_realm_keywords

  # Match Paragraph text and Heading text independently across all axes
  p_matches <- rbindlist(list(
    match_keyword_table(paragraph_table$Paragraph, paragraph_table$paragraph_id, iucn_kw, "IUCN", "activity_l2", "paragraph"),
    match_keyword_table(paragraph_table$Paragraph, paragraph_table$paragraph_id, gov_kw, "Management Domain", "management_domain", "paragraph"),
    match_keyword_table(paragraph_table$Paragraph, paragraph_table$paragraph_id, salmon_kw, "Salmon Scope", NULL, "paragraph"),
    match_keyword_table(paragraph_table$Paragraph, paragraph_table$paragraph_id, clause_kw, "Clause Type", "category", "paragraph"),
    match_keyword_table(paragraph_table$Paragraph, paragraph_table$paragraph_id, deontic_kw, "Deontic", "subtype", "paragraph"),
    match_keyword_table(paragraph_table$Paragraph, paragraph_table$paragraph_id, realm_kw, "Ecosystem Realm", "ecosystem_realm", "paragraph")
  ), fill = TRUE)

  h_matches <- rbindlist(list(
    match_keyword_table(paragraph_table$Heading, paragraph_table$paragraph_id, iucn_kw, "IUCN", "activity_l2", "heading"),
    match_keyword_table(paragraph_table$Heading, paragraph_table$paragraph_id, gov_kw, "Management Domain", "management_domain", "heading"),
    match_keyword_table(paragraph_table$Heading, paragraph_table$paragraph_id, salmon_kw, "Salmon Scope", NULL, "heading"),
    match_keyword_table(paragraph_table$Heading, paragraph_table$paragraph_id, clause_kw, "Clause Type", "category", "heading"),
    match_keyword_table(paragraph_table$Heading, paragraph_table$paragraph_id, realm_kw, "Ecosystem Realm", "ecosystem_realm", "heading")
  ), fill = TRUE)

  all_matches <- rbindlist(list(p_matches, h_matches), fill = TRUE)

  # Derive Spatial Scale rows from Ecosystem Realm keyword matches
  eco_rows <- all_matches[label_type == "Ecosystem Realm" & !is.na(label_value)]
  if (nrow(eco_rows) > 0L) {
    eco_scale_map <- unique(realm_kw[, .(keyword, ecosystem_realm, spatial_scale)])
    eco_with_scale <- merge(
      eco_rows,
      eco_scale_map,
      by.x = c("keyword", "label_value"),
      by.y = c("keyword", "ecosystem_realm"),
      all.x = TRUE
    )
    scale_rows <- eco_with_scale[!is.na(spatial_scale), .(
      paragraph_id,
      label_type = "Spatial Scale",
      keyword,
      label_value = spatial_scale,
      scope,
      activity_l1,
      activity_l2,
      h_category,
      match_source
    )]
    all_matches <- rbindlist(list(all_matches, scale_rows), fill = TRUE)
  }

  # Map IUCN matches -> Management Domain rows via taxonomy
  iucn_rows <- all_matches[label_type == "IUCN" & !is.na(label_value)]
  if (nrow(iucn_rows) > 0) {
    tax_map <- unique(kw$taxonomy[, .(activity_l2, management_domain)])
    iucn_to_md <- merge(
      iucn_rows,
      tax_map,
      by.x = "label_value", by.y = "activity_l2",
      all.x = TRUE
    )
    if (any(is.na(iucn_to_md$management_domain))) {
      stop("Unmapped IUCN activity_l2 values encountered during Management Domain rollup.")
    }
    md_from_iucn <- iucn_to_md[, .(
      paragraph_id,
      label_type = "Management Domain",
      keyword,
      label_value = management_domain,
      scope,
      activity_l1,
      activity_l2 = label_value,
      h_category,
      match_source
    )]
    all_matches <- rbindlist(list(all_matches, md_from_iucn), fill = TRUE)
  }

  # Normalize empty strings to NA before parent-child inheritance
  for (col in c("label_value", "scope", "activity_l1", "activity_l2", "h_category")) {
    all_matches[get(col) == "", (col) := NA_character_]
  }

  # Propagate substantive ancestor labels to nested child clauses
  inherited_matches <- propagate_parent_labels(all_matches, paragraph_table)
  if (nrow(inherited_matches) > 0L) {
    all_matches <- rbindlist(list(all_matches, inherited_matches), fill = TRUE)
  }

  # Deduplicate preferring paragraph > heading > parent_clause
  all_matches[, src_rank := fifelse(
    match_source == "paragraph", 1L,
    fifelse(match_source == "heading", 2L, 3L)
  )]
  setorder(all_matches, paragraph_id, label_type, keyword, label_value, src_rank)
  paragraph_label_table <- unique(all_matches, by = c("paragraph_id", "label_type", "keyword", "label_value"))
  paragraph_label_table[, src_rank := NULL]
  paragraph_label_table[, label_id := .I]

  setcolorder(paragraph_label_table, c(
    "paragraph_id", "label_type", "keyword", "label_value", "scope",
    "activity_l1", "activity_l2", "h_category", "match_source", "label_id"
  ))

  # Save tidy and legacy keyword tables + paragraph_label_table
  dbWriteTable(conn, "taxonomy", kw$taxonomy, overwrite = TRUE)
  dbWriteTable(conn, "domain_keywords", kw$domain_keywords, overwrite = TRUE)
  dbWriteTable(conn, "clause_intent_keywords", kw$clause_intent_keywords, overwrite = TRUE)
  dbWriteTable(conn, "ecosystem_realm_keywords", kw$ecosystem_realm_keywords, overwrite = TRUE)

  dbWriteTable(conn, "clause_type_keywords", fread(here("data", "clause_type_keywords.csv"), colClasses = "character"), overwrite = TRUE)
  dbWriteTable(conn, "iucn_l2_keywords", fread(here("data", "iucn_l2_keywords.csv"), colClasses = "character"), overwrite = TRUE)
  dbWriteTable(conn, "salmon_scope_keywords", fread(here("data", "salmon_scope_keywords.csv"), colClasses = "character"), overwrite = TRUE)
  dbWriteTable(conn, "governance_keywords", fread(here("data", "governance_keywords.csv"), colClasses = "character"), overwrite = TRUE)
  dbWriteTable(conn, "management_domain_threat_table", fread(here("data", "management_domain_threat_table.csv"), colClasses = "character"), overwrite = TRUE)

  dbWriteTable(conn, "paragraph_label_table", paragraph_label_table, overwrite = TRUE)
  dbExecute(conn, "CREATE INDEX IF NOT EXISTS idx_lbl_type_val ON paragraph_label_table (label_type, label_value)")
  dbExecute(conn, "CREATE INDEX IF NOT EXISTS idx_lbl_para_id ON paragraph_label_table (paragraph_id)")

  cat(sprintf("Saved %d labels across %d unique paragraphs.\n",
              nrow(paragraph_label_table), uniqueN(paragraph_label_table$paragraph_id)))
  print(paragraph_label_table[, .N, by = label_type][order(-N)])
  print(paragraph_label_table[, .N, by = match_source][order(-N)])

  invisible(paragraph_label_table)
}

if (sys.nframe() == 0) {
  run_database_labels()
  notify_done()
}
