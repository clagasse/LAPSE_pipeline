################################################################################
# Title: Screen Federal Statutes Corpus (justicecanada/laws-lois-xml)
# Purpose:
#   Scans all consolidated federal Acts and Regulations in
#   data/raw_xml/federal_repo/ against the validated tidy keyword schema
#   (data/keywords/domain_keywords.csv), flags repealed and non-BC regional
#   statutes, cross-references data/statute_manifest.csv, and writes candidate
#   review tables to output/.
################################################################################

library(here)
library(data.table)
library(xml2)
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
source(here("03_database_labels.R"))

#' Flag obvious non-BC / eastern / northern / Great Lakes regional statutes by title
is_non_bc_regional_title <- function(title) {
  pat <- paste0(
    "(?i)\\b(",
    "Atlantic|Newfoundland|Labrador|Nova\\s+Scotia|New\\s+Brunswick|",
    "Prince\\s+Edward\\s+Island|Quebec|Qu\u00e9bec|Ontario|Manitoba|",
    "Saskatchewan|Alberta|Northwest\\s+Territories|Nunavut|Yukon|",
    "Arctic|Hudson\\s+Bay|St\\.?\\s+Lawrence|Great\\s+Lakes|Bay\\s+of\\s+Fundy|",
    "Maritime\\s+Provinces|Lake\\s+Superior|Lake\\s+Huron|Lake\\s+Erie|",
    "Lake\\s+Ontario|James\\s+Bay|Gasp\u00e9|Saguenay|Mackenzie|",
    "Saskatchewan\\s+River|Ottawa\\s+River|Red\\s+River",
    ")\\b"
  )
  out <- rep(FALSE, length(title))
  ok <- !is.na(title) & nzchar(title)
  if (any(ok)) out[ok] <- stri_detect_regex(title[ok], pat)
  out
}

#' Extract metadata and operative body/schedule text from one federal XML file
extract_federal_screen_record <- function(xml_path, legislation_type) {
  instrument_id <- tools::file_path_sans_ext(basename(xml_path))
  doc <- read_xml(xml_path)
  root <- xml_root(doc)

  is_repealed <- !inherits(xml_find_first(root, "./Repealed"), "xml_missing")

  short_title <- xml_text(xml_find_first(root, "./Identification/ShortTitle"))
  long_title  <- xml_text(xml_find_first(root, "./Identification/LongTitle"))
  legislation_name <- clean_legislative_text(
    if (!is.na(short_title) && nzchar(trimws(short_title))) short_title else long_title
  )
  if (is.na(legislation_name) || !nzchar(legislation_name)) legislation_name <- instrument_id

  enabling_xref <- xml_find_first(root, "./Identification/EnablingAuthority/XRefExternal")
  enabling_act_id <- if (!inherits(enabling_xref, "xml_missing")) xml_attr(enabling_xref, "link") else NA_character_
  enabling_act_name <- if (!inherits(enabling_xref, "xml_missing")) {
    tools::toTitleCase(tolower(clean_legislative_text(xml_text(enabling_xref))))
  } else NA_character_

  last_amended <- xml_attr(root, "lastAmendedDate")
  if (is.na(last_amended) || !nzchar(last_amended)) last_amended <- xml_attr(root, "pit-date")

  operative_text <- ""
  if (!is_repealed) {
    body_node <- xml_find_first(root, "./Body")
    body_txt <- if (!inherits(body_node, "xml_missing")) xml_text(body_node) else ""

    sched_nodes <- xml_find_all(root, "./Schedule")
    sched_txts <- character()
    if (length(sched_nodes) > 0) {
      sched_titles <- xml_text(xml_find_first(sched_nodes, "./ScheduleFormHeading/TitleText"))
      keep_sched <- is.na(sched_titles) | !grepl("^(Amendments|Related Provisions|Transitional)", sched_titles, ignore.case = TRUE)
      if (any(keep_sched)) {
        sched_txts <- xml_text(sched_nodes[keep_sched])
      }
    }
    operative_text <- clean_legislative_text(paste(c(body_txt, sched_txts), collapse = " "))
  }

  list(
    instrument_id = instrument_id,
    legislation_type = legislation_type,
    legislation_name = legislation_name,
    is_repealed = is_repealed,
    enabling_act_id = ifelse(is.na(enabling_act_id) || !nzchar(enabling_act_id), NA_character_, enabling_act_id),
    enabling_act_name = ifelse(is.na(enabling_act_name) || !nzchar(enabling_act_name), NA_character_, enabling_act_name),
    last_amended_date = ifelse(is.na(last_amended) || !nzchar(last_amended), NA_character_, last_amended),
    operative_text = operative_text
  )
}

#' Score normalized corpus text vector against validated domain_keywords.csv
score_corpus_keywords <- function(texts, kw_dt) {
  n <- length(texts)
  clean_texts <- str_squish(tolower(stri_replace_all_regex(fifelse(is.na(texts), "", texts), "[[:punct:]]+", " ")))

  n_salmon_hits     <- integer(n)
  n_salmon_uniq     <- integer(n)
  salmon_kws_list   <- vector("list", n)
  n_fish_hits       <- integer(n)
  n_fish_uniq       <- integer(n)
  n_habitat_hits    <- integer(n)
  n_habitat_uniq    <- integer(n)
  n_gov_hits        <- integer(n)
  n_gov_uniq        <- integer(n)
  domains_list      <- vector("list", n)
  iucn_list         <- vector("list", n)

  # Deduplicate keywords per (keyword, scope, management_domain, activity_l2)
  kw_sub <- unique(kw_dt[, .(keyword, keyword_list, scope, management_domain, activity_l2)])

  # Precompute regex counts per unique keyword string so shared keywords are counted once
  uniq_kws <- unique(kw_sub$keyword)
  kw_counts <- matrix(0L, nrow = n, ncol = length(uniq_kws))
  colnames(kw_counts) <- uniq_kws

  non_empty <- which(nzchar(clean_texts))
  if (length(non_empty) > 0) {
    sub_texts <- clean_texts[non_empty]
    for (j in seq_along(uniq_kws)) {
      pat <- paste0("(?i)(?<![[:alnum:]_])", escape_regex(uniq_kws[j]), "(?![[:alnum:]_])")
      kw_counts[non_empty, j] <- stri_count_regex(sub_texts, pat)
    }
  }

  # Aggregate per scope / axis
  # 1 - Salmon
  sal_kws <- unique(kw_sub[scope == "1 - Salmon"]$keyword)
  if (length(sal_kws) > 0) {
    m <- kw_counts[, sal_kws, drop = FALSE]
    n_salmon_hits <- as.integer(rowSums(m))
    n_salmon_uniq <- as.integer(rowSums(m > 0L))
    hit_idx <- which(n_salmon_uniq > 0L)
    for (r in hit_idx) {
      salmon_kws_list[[r]] <- sal_kws[m[r, ] > 0L]
    }
  }

  # 2 - Fish
  fish_kws <- unique(kw_sub[scope == "2 - Fish"]$keyword)
  if (length(fish_kws) > 0) {
    m <- kw_counts[, fish_kws, drop = FALSE]
    n_fish_hits <- as.integer(rowSums(m))
    n_fish_uniq <- as.integer(rowSums(m > 0L))
  }

  # 3 - Habitat
  hab_kws <- unique(kw_sub[scope == "3 - Habitat"]$keyword)
  if (length(hab_kws) > 0) {
    m <- kw_counts[, hab_kws, drop = FALSE]
    n_habitat_hits <- as.integer(rowSums(m))
    n_habitat_uniq <- as.integer(rowSums(m > 0L))
  }

  # 4 - Governance
  gov_kws <- unique(kw_sub[scope == "4 - Governance"]$keyword)
  if (length(gov_kws) > 0) {
    m <- kw_counts[, gov_kws, drop = FALSE]
    n_gov_hits <- as.integer(rowSums(m))
    n_gov_uniq <- as.integer(rowSums(m > 0L))
  }

  # Distinct Management Domains & IUCN L2 matched
  dom_map <- unique(kw_sub[nzchar(management_domain), .(keyword, management_domain)])
  for (dom in unique(dom_map$management_domain)) {
    dkws <- dom_map[management_domain == dom]$keyword
    hit_rows <- which(rowSums(kw_counts[, dkws, drop = FALSE]) > 0L)
    for (r in hit_rows) {
      domains_list[[r]] <- c(domains_list[[r]], dom)
    }
  }

  iucn_map <- unique(kw_sub[keyword_list == "iucn_l2" & nzchar(activity_l2), .(keyword, activity_l2)])
  for (il2 in unique(iucn_map$activity_l2)) {
    ikws <- iucn_map[activity_l2 == il2]$keyword
    hit_rows <- which(rowSums(kw_counts[, ikws, drop = FALSE]) > 0L)
    for (r in hit_rows) {
      iucn_list[[r]] <- c(iucn_list[[r]], il2)
    }
  }

  data.table(
    n_salmon_hits = n_salmon_hits,
    n_salmon_unique_kw = n_salmon_uniq,
    salmon_keywords = vapply(salmon_kws_list, function(x) if (length(x)) paste(sort(unique(x)), collapse = "; ") else "", character(1)),
    n_fish_hits = n_fish_hits,
    n_fish_unique_kw = n_fish_uniq,
    n_habitat_hits = n_habitat_hits,
    n_habitat_unique_kw = n_habitat_uniq,
    n_governance_hits = n_gov_hits,
    n_governance_unique_kw = n_gov_uniq,
    n_domains_matched = lengths(domains_list),
    matched_domains = vapply(domains_list, function(x) if (length(x)) paste(sort(unique(x)), collapse = "; ") else "", character(1)),
    n_iucn_matched = lengths(iucn_list),
    matched_iucn_l2 = vapply(iucn_list, function(x) if (length(x)) paste(sort(unique(x)), collapse = "; ") else "", character(1))
  )
}

run_federal_screening <- function(repo_dir = here("data", "raw_xml", "federal_repo"),
                                  manifest_path = here("data", "statute_manifest.csv"),
                                  output_dir = here("output")) {
  t0 <- Sys.time()
  if (!dir.exists(file.path(repo_dir, "eng"))) {
    stop("Federal XML repo not found at ", repo_dir, ". Run 00_fetch_xml.R first.")
  }

  kw <- load_and_validate_keywords()
  manifest <- fread(manifest_path, colClasses = "character", encoding = "UTF-8")
  fed_manifest <- manifest[source_format == "federal_xml"]
  included_fed_acts <- fed_manifest[include == "TRUE" & legislation_type == "Act"]$instrument_id

  act_files <- sort(list.files(file.path(repo_dir, "eng", "acts"), pattern = "\\.xml$", full.names = TRUE))
  reg_files <- sort(list.files(file.path(repo_dir, "eng", "regulations"), pattern = "\\.xml$", full.names = TRUE))
  all_files <- c(act_files, reg_files)
  all_types <- c(rep("Act", length(act_files)), rep("Regulations", length(reg_files)))

  repo_sha <- tryCatch(
    trimws(system2("git", c("-C", shQuote(repo_dir), "rev-parse", "HEAD"), stdout = TRUE)[1]),
    error = function(e) NA_character_
  )
  cache_path <- here("data", "raw_xml", "federal_screen_cache.rds")
  cache_ok <- FALSE
  if (file.exists(cache_path)) {
    cached <- readRDS(cache_path)
    if (identical(cached$sha, repo_sha) && nrow(cached$meta_dt) > 0) {
      cat(sprintf("Using cached federal XML text extract (%d files, SHA: %s)...\n",
                  nrow(cached$meta_dt), substr(repo_sha %||% "unknown", 1, 8)))
      meta_dt <- cached$meta_dt
      texts <- cached$texts
      parse_errors <- cached$parse_errors %||% 0L
      cache_ok <- TRUE
    }
  }

  if (!cache_ok) {
    cat(sprintf("Screening %d federal XML files (%d Acts, %d Regulations)...\n",
                length(all_files), length(act_files), length(reg_files)))

    records <- vector("list", length(all_files))
    parse_errors <- 0L
    for (i in seq_along(all_files)) {
      records[[i]] <- tryCatch(
        extract_federal_screen_record(all_files[i], all_types[i]),
        error = function(e) {
          parse_errors <<- parse_errors + 1L
          warning(sprintf("XML error in %s: %s", basename(all_files[i]), e$message))
          list(
            instrument_id = tools::file_path_sans_ext(basename(all_files[i])),
            legislation_type = all_types[i],
            legislation_name = basename(all_files[i]),
            is_repealed = NA,
            enabling_act_id = NA_character_,
            enabling_act_name = NA_character_,
            last_amended_date = NA_character_,
            operative_text = ""
          )
        }
      )
      if (i %% 1000 == 0 || i == length(all_files)) {
        cat(sprintf("  Extracted %d/%d XML files (%.1f s)\n",
                    i, length(all_files), as.numeric(difftime(Sys.time(), t0, units = "secs"))))
      }
    }

    meta_dt <- rbindlist(lapply(records, function(r) r[names(r) != "operative_text"]))
    texts <- vapply(records, `[[`, character(1), "operative_text")
    saveRDS(list(sha = repo_sha, meta_dt = meta_dt, texts = texts, parse_errors = parse_errors), cache_path)
  }

  cat("Scoring operative text against validated domain keywords...\n")
  scores_dt <- score_corpus_keywords(texts, kw$domain_keywords)

  screen_dt <- cbind(meta_dt, scores_dt)
  screen_dt[, non_bc_region := is_non_bc_regional_title(legislation_name)]
  screen_dt[, enabling_act_in_manifest := enabling_act_id %in% included_fed_acts]
  screen_dt[, source_locator := sprintf("eng/%s/%s.xml",
                                        fifelse(legislation_type == "Act", "acts", "regulations"),
                                        instrument_id)]
  screen_dt[, url := sprintf("https://laws-lois.justice.gc.ca/eng/%s/%s/index.html",
                             fifelse(legislation_type == "Act", "acts", "regulations"),
                             instrument_id)]

  # Cross-reference statute_manifest.csv
  man_ref <- fed_manifest[, .(
    instrument_id,
    manifest_status = fifelse(include == "TRUE", "included", "excluded"),
    manifest_exclusion_reason = exclusion_reason
  )]
  screen_dt <- merge(screen_dt, man_ref, by = "instrument_id", all.x = TRUE)
  screen_dt[is.na(manifest_status), manifest_status := "new_candidate"]
  screen_dt[is.na(manifest_exclusion_reason), manifest_exclusion_reason := ""]

  # Assign recommended tier
  screen_dt[, recommended_tier := fcase(
    is_repealed == TRUE, "Excluded - Repealed",
    non_bc_region == TRUE, "Excluded - Non-BC Region",
    n_salmon_hits > 0L | n_fish_unique_kw >= 2L |
      (enabling_act_in_manifest == TRUE & (n_fish_hits > 0L | n_habitat_unique_kw >= 3L)),
    "Tier 1 - Salmon/Fish or Core Enabling Act",
    n_habitat_unique_kw >= 4L & n_domains_matched >= 2L,
    "Tier 2 - Multi-Domain Habitat",
    (n_salmon_hits + n_fish_hits + n_habitat_hits + n_governance_hits) > 0L,
    "Tier 3 - Low/Tangential Match",
    default = "No Match"
  )]

  tier_levels <- c(
    "Tier 1 - Salmon/Fish or Core Enabling Act",
    "Tier 2 - Multi-Domain Habitat",
    "Tier 3 - Low/Tangential Match",
    "Excluded - Non-BC Region",
    "Excluded - Repealed",
    "No Match"
  )
  screen_dt[, tier_rank := match(recommended_tier, tier_levels)]
  setorder(screen_dt, tier_rank, -n_salmon_hits, -enabling_act_in_manifest, -n_fish_unique_kw, -n_habitat_unique_kw, legislation_name)
  screen_dt[, tier_rank := NULL]

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  full_path <- file.path(output_dir, "federal_screening_full.csv")
  cand_path <- file.path(output_dir, "federal_screening_new_candidates.csv")

  fwrite(screen_dt, full_path, quote = TRUE, na = "")

  candidates <- screen_dt[
    manifest_status == "new_candidate" &
      recommended_tier %in% c("Tier 1 - Salmon/Fish or Core Enabling Act", "Tier 2 - Multi-Domain Habitat")
  ]
  fwrite(candidates, cand_path, quote = TRUE, na = "")

  # Summary report
  elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  cat(sprintf("\n=== FEDERAL SCREENING SUMMARY (%.1f s, %d parse errors) ===\n", elapsed, parse_errors))
  print(screen_dt[, .N, by = recommended_tier][order(-N)])

  inc_rows <- screen_dt[manifest_status == "included"]
  cat(sprintf("\nManifest recall among %d included federal statutes:\n", nrow(inc_rows)))
  print(inc_rows[, .N, by = recommended_tier][order(-N)])

  cat(sprintf("\nNew candidates written to %s: %d total (%d Tier 1, %d Tier 2)\n",
              cand_path,
              nrow(candidates),
              nrow(candidates[recommended_tier == "Tier 1 - Salmon/Fish or Core Enabling Act"]),
              nrow(candidates[recommended_tier == "Tier 2 - Multi-Domain Habitat"])))

  top_t1 <- candidates[recommended_tier == "Tier 1 - Salmon/Fish or Core Enabling Act"][1:min(25, .N)]
  if (nrow(top_t1) > 0) {
    cat("\nTop Tier 1 new candidates:\n")
    print(top_t1[, .(instrument_id, legislation_type, legislation_name, enabling_act_id,
                     n_salmon_hits, n_fish_unique_kw, n_habitat_unique_kw, n_domains_matched)])
  }

  invisible(list(full = screen_dt, candidates = candidates))
}

if (sys.nframe() == 0) {
  run_federal_screening()
  notify_done()
}
