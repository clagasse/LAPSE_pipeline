################################################################################
# Title: Keyword Schema Loader, Validator, and Legacy CSV Sync
# Purpose:
#   Validates the tidy one-keyword-per-row schema in data/keywords/ and
#   synchronizes the legacy CSV tables in data/ for backwards compatibility
#   with LAPSE_dashboard and downstream R scripts.
################################################################################

library(data.table)
library(stringr)
library(stringi)
library(here)

#' Load and validate tidy LAPSE keyword and taxonomy tables
#'
#' @param keywords_dir Directory containing taxonomy.csv, domain_keywords.csv,
#'   clause_intent_keywords.csv, and ecosystem_realm_keywords.csv.
#' @return Named list with data.tables: taxonomy, domain_keywords,
#'   clause_intent_keywords, ecosystem_realm_keywords.
load_and_validate_keywords <- function(keywords_dir = NULL) {
  if (is.null(keywords_dir)) {
    if (exists("init_pipeline_root", mode = "function")) init_pipeline_root()
    keywords_dir <- here::here("data", "keywords")
  }
  tax_path <- file.path(keywords_dir, "taxonomy.csv")
  dom_path <- file.path(keywords_dir, "domain_keywords.csv")
  int_path <- file.path(keywords_dir, "clause_intent_keywords.csv")
  eco_path <- file.path(keywords_dir, "ecosystem_realm_keywords.csv")

  for (p in c(tax_path, dom_path, int_path, eco_path)) {
    if (!file.exists(p)) stop("Missing keyword schema file: ", p)
  }

  taxonomy <- fread(tax_path, colClasses = "character", na.strings = character(0), encoding = "UTF-8")
  domain_kw <- fread(dom_path, colClasses = "character", na.strings = character(0), encoding = "UTF-8")
  intent_kw <- fread(int_path, colClasses = "character", na.strings = character(0), encoding = "UTF-8")
  eco_kw <- fread(eco_path, colClasses = "character", na.strings = character(0), encoding = "UTF-8")

  # Check required columns
  stopifnot(
    all(c("activity_l1", "activity_l2", "management_domain", "threat_category", "scope", "h_category") %in% names(taxonomy)),
    all(c("keyword", "keyword_list", "activity_l2", "management_domain", "scope", "h_category", "exclude_pattern") %in% names(domain_kw)),
    all(c("keyword", "source_group", "category", "subtype", "igt_component", "exclude_pattern") %in% names(intent_kw)),
    all(c("keyword", "ecosystem_realm", "spatial_scale", "exclude_pattern") %in% names(eco_kw))
  )

  # Helper: verify no leading/trailing whitespace or embedded newlines in any text column
  check_whitespace <- function(dt, name) {
    for (col in names(dt)) {
      vals <- dt[[col]]
      bad_nl <- which(grepl("[\r\n]", vals))
      if (length(bad_nl) > 0) {
        stop(sprintf("[%s] Column '%s' contains embedded newlines at rows: %s", name, col, paste(bad_nl, collapse = ", ")))
      }
      bad_ws <- which(vals != trimws(vals))
      if (length(bad_ws) > 0) {
        stop(sprintf("[%s] Column '%s' has leading/trailing whitespace at rows: %s", name, col, paste(bad_ws, collapse = ", ")))
      }
    }
  }

  check_whitespace(taxonomy, "taxonomy.csv")
  check_whitespace(domain_kw, "domain_keywords.csv")
  check_whitespace(intent_kw, "clause_intent_keywords.csv")
  check_whitespace(eco_kw, "ecosystem_realm_keywords.csv")

  # Keyword hygiene checks
  for (pair in list(
    list(dt = domain_kw, name = "domain_keywords.csv"),
    list(dt = intent_kw, name = "clause_intent_keywords.csv"),
    list(dt = eco_kw, name = "ecosystem_realm_keywords.csv")
  )) {
    kws <- pair$dt$keyword
    if (any(is.na(kws) | kws == "")) {
      stop(sprintf("[%s] Empty or NA keyword found.", pair$name))
    }
    if (any(grepl(";", kws, fixed = TRUE))) {
      stop(sprintf("[%s] Unsplit semicolon found inside keyword column.", pair$name))
    }
    if (any(kws != tolower(kws))) {
      stop(sprintf("[%s] Non-lowercase keyword found (must be lowercase).", pair$name))
    }
    eps <- unique(pair$dt$exclude_pattern[nzchar(pair$dt$exclude_pattern)])
    for (ep in eps) {
      ok_rx <- tryCatch({
        stri_detect_regex("", paste0("(?i)", ep))
        TRUE
      }, error = function(e) FALSE)
      if (!ok_rx) {
        stop(sprintf("[%s] Invalid regex in exclude_pattern: %s", pair$name, ep))
      }
    }
  }

  # Duplicate checks
  dup_dom <- domain_kw[, .N, by = .(keyword, keyword_list, activity_l2, management_domain)][N > 1]
  if (nrow(dup_dom) > 0) {
    stop(sprintf("[domain_keywords.csv] Duplicate keyword rows detected: %s", paste(dup_dom$keyword, collapse = ", ")))
  }

  dup_int <- intent_kw[, .N, by = .(keyword, source_group, category, subtype)][N > 1]
  if (nrow(dup_int) > 0) {
    stop(sprintf("[clause_intent_keywords.csv] Duplicate keyword rows detected: %s", paste(dup_int$keyword, collapse = ", ")))
  }

  dup_eco <- eco_kw[, .N, by = .(keyword, ecosystem_realm)][N > 1]
  if (nrow(dup_eco) > 0) {
    stop(sprintf("[ecosystem_realm_keywords.csv] Duplicate keyword rows detected: %s", paste(dup_eco$keyword, collapse = ", ")))
  }

  # IGT component & Ecosystem Realm enum validation
  valid_igt <- c("Attribute", "Deontic", "Aim", "Condition", "Or_Else", "Constitutive")
  bad_igt <- setdiff(unique(intent_kw$igt_component), valid_igt)
  if (length(bad_igt) > 0) {
    stop(sprintf("[clause_intent_keywords.csv] Invalid igt_component values: %s", paste(bad_igt, collapse = ", ")))
  }

  valid_realms <- c("Freshwater", "Estuarine & Coastal", "Marine", "Riparian & Watershed")
  bad_realms <- setdiff(unique(eco_kw$ecosystem_realm), valid_realms)
  if (length(bad_realms) > 0) {
    stop(sprintf("[ecosystem_realm_keywords.csv] Invalid ecosystem_realm values: %s", paste(bad_realms, collapse = ", ")))
  }

  valid_scales <- c("Site / Reach", "Watershed / Catchment", "Coastal / Marine Regional", "National / EEZ / Transboundary")
  bad_scales <- setdiff(unique(eco_kw$spatial_scale), valid_scales)
  if (length(bad_scales) > 0) {
    stop(sprintf("[ecosystem_realm_keywords.csv] Invalid spatial_scale values: %s", paste(bad_scales, collapse = ", ")))
  }

  # Taxonomy referential integrity
  if (any(taxonomy$management_domain == "" | taxonomy$activity_l2 == "" | taxonomy$scope == "")) {
    stop("[taxonomy.csv] Blank management_domain, activity_l2, or scope found.")
  }

  non_salmon <- domain_kw[keyword_list %in% c("iucn_l2", "governance")]
  unmatched <- merge(
    non_salmon[, .(keyword, keyword_list, activity_l2, management_domain, scope)],
    taxonomy[, .(activity_l2, management_domain, tax_scope = scope)],
    by = c("activity_l2", "management_domain"),
    all.x = TRUE
  )
  missing_tax <- unmatched[is.na(tax_scope)]
  if (nrow(missing_tax) > 0) {
    stop(sprintf("[domain_keywords.csv] %d keyword rows do not match taxonomy.csv: %s",
                 nrow(missing_tax), paste(unique(missing_tax$activity_l2), collapse = "; ")))
  }
  scope_mismatch <- unmatched[scope != tax_scope]
  if (nrow(scope_mismatch) > 0) {
    stop(sprintf("[domain_keywords.csv] %d keyword rows have scope disagreeing with taxonomy.csv.", nrow(scope_mismatch)))
  }

  bad_salmon <- domain_kw[keyword_list == "salmon_scope" & scope != "1 - Salmon"]
  if (nrow(bad_salmon) > 0) {
    stop("[domain_keywords.csv] salmon_scope rows must have scope == '1 - Salmon'.")
  }

  list(
    taxonomy = taxonomy,
    domain_keywords = domain_kw,
    clause_intent_keywords = intent_kw,
    ecosystem_realm_keywords = eco_kw
  )
}

#' Regenerate legacy CSV files in data/ from validated tidy keyword tables
#'
#' @param kw Output list from load_and_validate_keywords().
#' @param data_dir Target directory (defaults to here("data")).
sync_legacy_keyword_csvs <- function(kw, data_dir = here::here("data")) {
  # 1. iucn_l2_keywords.csv
  iucn_out <- kw$domain_keywords[keyword_list == "iucn_l2", .(iucn_l2 = activity_l2, keyword)][order(keyword, iucn_l2)]
  fwrite(iucn_out, file.path(data_dir, "iucn_l2_keywords.csv"), quote = TRUE)

  # 2. governance_keywords.csv
  gov_out <- kw$domain_keywords[keyword_list == "governance", .(management_domain, keyword, scope)][order(management_domain, keyword)]
  fwrite(gov_out, file.path(data_dir, "governance_keywords.csv"), quote = TRUE)

  # 3. salmon_scope_keywords.csv
  sal_out <- kw$domain_keywords[keyword_list == "salmon_scope", .(scope, keyword)][order(keyword)]
  fwrite(sal_out, file.path(data_dir, "salmon_scope_keywords.csv"), quote = TRUE)

  # 4. management_domain_threat_table.csv (use NA for non-IUCN 0.* rows for Rmd compatibility)
  tax <- copy(kw$taxonomy)
  is_non_iucn <- grepl("^0\\.", tax$activity_l1)
  tax[is_non_iucn, `:=`(activity_l1 = NA_character_, activity_l2 = NA_character_)]
  md_out <- unique(tax[, .(
    management_domain = management_domain,
    iucn_l1 = activity_l1,
    iucn_l2 = activity_l2,
    scope = scope
  )])[order(management_domain, iucn_l2)]
  fwrite(md_out, file.path(data_dir, "management_domain_threat_table.csv"), quote = TRUE, na = "NA")

  # 5. clause_type_keywords.csv
  ct_out <- kw$clause_intent_keywords[source_group == "clause_type", .(keyword, clause_type = category)][order(keyword)]
  fwrite(ct_out, file.path(data_dir, "clause_type_keywords.csv"), quote = TRUE)

  # 6. actionable_clause_keywords.csv
  ac_out <- kw$clause_intent_keywords[
    source_group %in% c("discretionary_language", "responsible_official"),
    .(actionable_clause_category = category, type = subtype, keyword)
  ][order(keyword)]
  fwrite(ac_out, file.path(data_dir, "actionable_clause_keywords.csv"), quote = TRUE)

  invisible(TRUE)
}

if (sys.nframe() == 0) {
  utils_candidates <- c("R/utils.R", "LAPSE_pipeline/R/utils.R")
  utils_path <- utils_candidates[file.exists(utils_candidates)][1]
  if (is.na(utils_path)) stop("Cannot locate R/utils.R from working directory: ", getwd())
  source(utils_path)
  init_pipeline_root()
  kw <- load_and_validate_keywords()
  sync_legacy_keyword_csvs(kw)
  cat(sprintf(
    "Validated tidy keyword schema: %d taxonomy rows, %d domain keywords, %d clause/intent keywords, %d ecosystem realm keywords.\n",
    nrow(kw$taxonomy), nrow(kw$domain_keywords), nrow(kw$clause_intent_keywords), nrow(kw$ecosystem_realm_keywords)
  ))
}
