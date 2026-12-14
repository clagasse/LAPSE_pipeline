################################################################################
# Title: Actionable Clauses Extraction
# Purpose:
#   Extracts actionable clauses from Acts that have Management Domain labels,
#   included Clause Types, responsible official terms, and mandatory or
#   discretionary verbs (within 5 words after official, excluding negations).
################################################################################

library(here)
library(DBI)
library(RSQLite)
library(data.table)
library(stringi)
library(stringr)

if (!exists("init_pipeline_root", mode = "function")) {
  utils_candidates <- c("R/utils.R", "LAPSE_pipeline/R/utils.R")
  utils_path <- utils_candidates[file.exists(utils_candidates)][1]
  if (is.na(utils_path)) stop("Cannot locate R/utils.R")
  source(utils_path)
}
init_pipeline_root()

actionable_patterns <- list(
  regulation = list(pattern = "\\b(regulation|regulations|regulatory)\\b"),
  order = list(pattern = "\\b(order|orders)\\b(?!\\s+in\\s+council)"),
  order_in_council = list(pattern = "\\b(order in council|orders in council|lieutenant governor in council|governor in council)\\b"),
  bylaw = list(pattern = "\\b(bylaw|by-law|bylaws|by-laws)\\b"),
  authorization = list(pattern = "\\b(authori[sz]ation|authori[sz]ations|authorize|authori[sz]ed|authori[sz]ing)\\b"),
  plan = list(pattern = "\\b(plan|plans|planning)\\b(?!\\s+of)"),
  strategy = list(pattern = "\\b(strateg(y|ies))\\b"),
  program = list(pattern = "\\b(program|programme|programs|programmes)\\b"),
  policy = list(pattern = "\\b(polic(y|ies))\\b"),
  framework = list(pattern = "\\b(framework|frameworks)\\b"),
  guideline = list(pattern = "\\b(guideline|guidelines)\\b"),
  standard = list(pattern = "\\b(standard|standards)\\b"),
  code = list(pattern = "\\b(code|codes)\\b(?!\\s+of)"),
  designation = list(pattern = "\\b(designat(e|ion|ions|ed|ing)|designated area|designated areas)\\b"),
  reserve = list(pattern = "\\b(reserve|reserves)\\b"),
  sanctuary = list(pattern = "\\b(sanctuar(y|ies))\\b"),
  park = list(pattern = "\\b(park|parks)\\b"),
  protected_area = list(pattern = "\\b(protected area|conservation area|management area|special area)\\b"),
  agreement = list(pattern = "\\b(agreement|agreements)\\b"),
  permit = list(pattern = "\\b(permit|permits)\\b"),
  licence = list(pattern = "\\b(licen[cs]e|licen[cs]es)\\b"),
  approval = list(pattern = "\\b(approval|approvals)\\b"),
  certificate = list(pattern = "\\b(certificate|certificates)\\b"),
  exemption = list(pattern = "\\b(exemption|exemptions|exempt|exempted|exempting)\\b"),
  notice = list(pattern = "\\b(notice|notices)\\b"),
  report = list(pattern = "\\b(report|reports|reporting)\\b"),
  assessment = list(pattern = "\\b(assessment|assessments)\\b"),
  review = list(pattern = "\\b(review|reviews)\\b"),
  study = list(pattern = "\\b(stud(y|ies))\\b")
)

#' Build regex pattern for a discretionary/mandatory keyword (respecting negations)
disc_kw_regex <- function(kw) {
  kw_low <- tolower(kw)
  if (kw_low %in% c("must", "shall")) {
    return(paste0("\\b", kw_low, "\\b(?!\\s+not\\b)"))
  }
  paste0("\\b", kw_low, "\\b")
}

count_words_between <- function(text, start_pos, end_pos) {
  if (start_pos >= end_pos) return(Inf)
  between_text <- substr(text, start_pos, end_pos - 1)
  words <- unlist(strsplit(trimws(between_text), "\\s+"))
  length(words) - 1
}

check_official_before_discretionary <- function(paragraph_text, official_kws, discretionary_kws, max_words = 5) {
  if (is.na(paragraph_text) || !nzchar(paragraph_text)) return(FALSE)
  text_lower <- tolower(paragraph_text)

  official_matches <- list()
  for (kw in official_kws) {
    kw_lower <- tolower(kw)
    matches <- gregexpr(paste0("\\b", kw_lower, "\\b"), text_lower, perl = TRUE)[[1]]
    if (matches[1] != -1) {
      for (pos in matches) {
        official_matches[[length(official_matches) + 1L]] <- list(pos = pos, end_pos = pos + nchar(kw_lower))
      }
    }
  }
  if (length(official_matches) == 0) return(FALSE)

  discretionary_positions <- integer()
  for (kw in discretionary_kws) {
    matches <- gregexpr(disc_kw_regex(kw), text_lower, perl = TRUE)[[1]]
    if (matches[1] != -1) {
      discretionary_positions <- c(discretionary_positions, matches)
    }
  }
  if (length(discretionary_positions) == 0) return(FALSE)

  for (official in official_matches) {
    for (disc_pos in discretionary_positions) {
      if (disc_pos > official$end_pos) {
        if (count_words_between(text_lower, official$end_pos, disc_pos) <= max_words) {
          return(TRUE)
        }
      }
    }
  }
  FALSE
}

extract_actionable_types <- function(paragraph_text) {
  if (is.na(paragraph_text) || !nzchar(paragraph_text)) return(NA_character_)
  text_lower <- tolower(paragraph_text)
  found <- names(actionable_patterns)[vapply(actionable_patterns, function(p) {
    grepl(p$pattern, text_lower, perl = TRUE)
  }, logical(1))]
  if (length(found) > 0) paste(found, collapse = "; ") else NA_character_
}

extract_officials <- function(paragraph_text, official_kws) {
  if (is.na(paragraph_text) || !nzchar(paragraph_text)) return(NA_character_)
  found <- official_kws[vapply(official_kws, function(kw) {
    grepl(paste0("\\b", kw, "\\b"), paragraph_text, ignore.case = TRUE, perl = TRUE)
  }, logical(1))]
  if (length(found) > 0) paste(unique(found), collapse = "; ") else NA_character_
}

extract_discretion_type <- function(paragraph_text, disc_keywords_dt) {
  if (is.na(paragraph_text) || !nzchar(paragraph_text)) return(NA_character_)
  text_lower <- tolower(paragraph_text)
  matched <- vapply(disc_keywords_dt$keyword, function(kw) {
    grepl(disc_kw_regex(kw), text_lower, perl = TRUE)
  }, logical(1))
  dtypes <- unique(disc_keywords_dt$type[matched])
  if (length(dtypes) > 0) paste(dtypes, collapse = "; ") else NA_character_
}

run_actionable_clauses <- function() {
  db_path <- here("output", "legislation.db")
  if (!file.exists(db_path)) stop("Database file not found at: ", db_path)

  conn <- dbConnect(SQLite(), dbname = db_path)
  on.exit(dbDisconnect(conn), add = TRUE)

  paragraph_table <- as.data.table(dbReadTable(conn, "LegislationParagraphs"))
  legislation_table <- as.data.table(dbReadTable(conn, "LegislationMetadata"))
  paragraph_label_table <- as.data.table(dbReadTable(conn, "paragraph_label_table"))
  actionable_keywords <- as.data.table(dbReadTable(conn, "actionable_clause_keywords"))

  acts_only <- legislation_table[legislation_type == "Act"]
  act_paragraphs <- paragraph_table[legislation_id %in% acts_only$legislation_id]

  mgmt_ids <- unique(paragraph_label_table[label_type == "Management Domain", paragraph_id])
  included_clause_types <- c("Designation", "Instruction", "Licensing & Exemptions", "Authorization")
  ct_ids <- unique(paragraph_label_table[label_type == "Clause Type" & label_value %in% included_clause_types, paragraph_id])

  filtered_ids <- intersect(act_paragraphs$paragraph_id, intersect(mgmt_ids, ct_ids))
  filtered_paragraphs <- act_paragraphs[paragraph_id %in% filtered_ids]
  filtered_paragraphs <- filtered_paragraphs[is.na(Heading) | !grepl("definition", Heading, ignore.case = TRUE)]

  official_keywords <- actionable_keywords[actionable_clause_category == "responsible official", keyword]
  official_pattern <- paste0("\\b(", paste(official_keywords, collapse = "|"), ")\\b")
  paragraphs_with_official <- filtered_paragraphs[grepl(official_pattern, Paragraph, ignore.case = TRUE, perl = TRUE)]

  disc_dt <- actionable_keywords[actionable_clause_category == "discretionary language", .(keyword, type)]
  disc_pattern <- paste(vapply(disc_dt$keyword, disc_kw_regex, character(1)), collapse = "|")
  actionable_paragraphs <- paragraphs_with_official[grepl(disc_pattern, Paragraph, ignore.case = TRUE, perl = TRUE)]

  keep_order <- vapply(
    actionable_paragraphs$Paragraph,
    check_official_before_discretionary,
    logical(1),
    official_kws = official_keywords,
    discretionary_kws = disc_dt$keyword
  )
  actionable_paragraphs <- actionable_paragraphs[keep_order]
  if (nrow(actionable_paragraphs) == 0) stop("No actionable clauses remained after filtering.")

  actionable_paragraphs[, actionable_type := vapply(Paragraph, extract_actionable_types, character(1))]
  actionable_paragraphs[, responsible_official := vapply(Paragraph, extract_officials, character(1), official_kws = official_keywords)]
  actionable_paragraphs[, discretion_type := vapply(Paragraph, extract_discretion_type, character(1), disc_keywords_dt = disc_dt)]

  actionable_output <- merge(
    actionable_paragraphs[, .(paragraph_id, legislation_id, Section, Heading, Paragraph,
                              actionable_type, responsible_official, discretion_type)],
    acts_only[, .(legislation_id, act_name, jurisdiction)],
    by = "legislation_id",
    all.x = TRUE
  )
  actionable_output[, legislation_id := NULL]
  setcolorder(actionable_output, c(
    "paragraph_id", "act_name", "jurisdiction", "Section", "Heading",
    "actionable_type", "responsible_official", "discretion_type", "Paragraph"
  ))
  actionable_output[, Heading := clean_legislative_text(Heading)]
  actionable_output[, Paragraph := clean_legislative_text(Paragraph)]
  setorder(actionable_output, act_name, Section)

  output_file <- here("output", "actionable_clauses.csv")
  fwrite(actionable_output, output_file, sep = ",", na = "", quote = TRUE)
  dbWriteTable(conn, "actionable_clauses", actionable_output, overwrite = TRUE)

  cat(sprintf("Saved actionable_clauses (%d rows) to DB and %s\n", nrow(actionable_output), output_file))
  invisible(actionable_output)
}

if (sys.nframe() == 0) {
  run_actionable_clauses()
  notify_done()
}
