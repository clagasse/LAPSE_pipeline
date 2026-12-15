################################################################################
# Title: Screen Federal Statutes Corpus (justicecanada/laws-lois-xml)
# Purpose:
#   Applies a documented, 5-stage PRISMA-style screening funnel to all
#   consolidated federal Acts and Regulations in data/raw_xml/federal_repo/
#   using the validated tidy keyword schema (data/keywords/domain_keywords.csv),
#   cross-references data/statute_manifest.csv, and writes candidate review
#   tables and appendix-ready summary/rule documentation to output/.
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

# ==============================================================================
# Single Source of Truth for Federal Screening Rules
# ==============================================================================
SCREENING_CONFIG <- list(
  salmon_toponym_exclusions = c(
    "salmon arm",
    "salmon cove",
    "salmon river",
    "little salmon/carmacks",
    "little salmon",
    "chum creek",
    "pink mountain"
  ),
  legacy_enabling_act_map = c(
    "N-7" = "C-15.1" # Legacy National Energy Board Act links -> Canadian Energy Regulator Act
  ),
  thresholds = list(
    tier1_fish_unique_kw = 2L,
    tier1_fish_min_density = 10.0,
    tier1_enabling_habitat_unique_kw = 3L,
    tier1_enabling_habitat_min_density = 10.0,
    tier2_habitat_unique_kw = 4L,
    tier2_domains_matched = 2L,
    tier2_min_density = 12.0
  ),
  non_bc_region_patterns = c(
    provinces_watersheds = paste0(
      "Atlantic|Newfoundland|Labrador|Nova\\s+Scotia|New\\s+Brunswick|",
      "Prince\\s+Edward\\s+Island|Quebec|Qu\u00e9bec|Ontario|Manitoba|",
      "Saskatchewan|Alberta|Northwest\\s+Territories|Nunavut|Yukon|",
      "Arctic|Hudson\\s+Bay|St\\.?\\s+Lawrence|Great\\s+Lakes|Bay\\s+of\\s+Fundy|",
      "Maritime\\s+Provinces|Lake\\s+Superior|Lake\\s+Huron|Lake\\s+Erie|",
      "Lake\\s+Ontario|James\\s+Bay|Gasp\u00e9|Saguenay|Mackenzie|",
      "Saskatchewan\\s+River|Ottawa\\s+River|Red\\s+River|",
      "Territorial\\s+Lands|Territorial\\s+Land\\s+Use|Territorial\\s+Dredging|",
      "Territorial\\s+Coal|Seaway\\s+Property|Montreal|",
      "National\\s+Capital\\s+Commission|Edmonton|Antarctic|International\\s+Rapids"
    ),
    named_sites_species = paste0(
      "Gilbert\\s+Bay|Musquash\\s+Estuary|Anguniaqvia|Banc-des-Am\u00e9ricains|",
      "St\\.?\\s+Anns\\s+Bank|Gully\\s+Marine|Laurentian\\s+Channel|Basin\\s+Head|",
      "Eastport\\s+Marine|Tarium\\s+Niryutait|Wood\\s+Buffalo|Wapusk|",
      "Gros\\s+Morne|Rouge\\s+National\\s+Urban\\s+Park|Kananaskis|",
      "Experimental\\s+Lakes|Athabasca|Wager\\s+Bay|Great\\s+Slave\\s+Lake|",
      "Greater\\s+Sage-Grouse|American\\s+Eel|Striped\\s+Bass|Elvers|Zone\\s+6|",
      "Naskapi|Cree-Naskapi|Muskowekwan|Black\\s+Lake\\s+First\\s+Nation|",
      "Fort\\s+McKay|Fort\\s+William\\s+First\\s+Nation|Little\\s+Salmon/Carmacks"
    )
  ),
  out_of_scope_families = list(
    list(
      label = "Out-of-Scope: Fiscal, Tax, Banking & Corporate Finance",
      description = paste(
        "Income/excise/customs taxation, bilateral tax treaties, federal-provincial fiscal",
        "transfers, banking, insurance, pensions, insolvency, and corporate governance statutes."
      ),
      pattern = paste0(
        "Income\\s+Tax|Excise\\s+Tax|Excise\\s+Act|",
        "Tax\\s+(?:Convention|Agreement|Arrangement|Act|System|Rebate|Collection|Regulations)|",
        "Taxation|GST/HST|Customs\\s+Tariff|Customs\\s+Act|Payments\\s+in\\s+Lieu\\s+of\\s+Taxes|",
        "Fiscal\\s+Arrangements|Financial\\s+Administration|Bank\\s+Act|Banking|",
        "Insurance\\s+Companies|Trust\\s+and\\s+Loan|Cooperative\\s+Credit|Cooperatives\\s+Act|",
        "Bankruptcy|Insolvency|Pension|Superannuation|Employment\\s+Insurance|",
        "Old\\s+Age\\s+Security|Winding-up|Business\\s+Corporations|Not-for-profit\\s+Corporations|",
        "Bretton\\s+Woods|Small\\s+Businesses\\s+Loans|Farm\\s+Improvement\\s+Loans|",
        "Agricultural\\s+Loans|Fisheries\\s+Improvement\\s+Loans|Budget\\s+\\d{4}\\s+Implementation|",
        "Uniform\\s+Accounting|Cost\\s+Recovery|Scale\\s+of\\s+Fees|Ship\\s+Construction\\s+Subsidy|",
        "Shipbuilding\\s+Industry|Extractive\\s+Sector\\s+Transparency|Country\\s+of\\s+Origin|",
        "Imported\\s+Goods|Royalty\\s+Regulations|Revenue\\s+Sharing|Remission\\s+Order"
      )
    ),
    list(
      label = "Out-of-Scope: Justice, Security, Defence, Electoral & General Admin",
      description = paste(
        "Criminal law, policing/corrections, immigration, national defence, foreign sanctions,",
        "elections/representation orders, IP/telecom, and general federal administration."
      ),
      pattern = paste0(
        "Criminal\\s+Code|Corrections|Sex\\s+Offender|Youth\\s+Criminal|Firearms\\s+Act|",
        "Immigration|Refugee|Citizenship|National\\s+Defence|Veterans|Elections|",
        "Representation\\s+Order|Access\\s+to\\s+Information|Privacy\\s+Act|Official\\s+Languages|",
        "Statistics\\s+Act|Museums\\s+Act|Special\\s+Economic\\s+Measures|United\\s+Nations\\s+Act|",
        "Geneva\\s+Conventions|Cluster\\s+Munitions|Foreign\\s+Interference|Preclearance|",
        "Privileges\\s+and\\s+Immunities|Specific\\s+Claims\\s+Tribunal|",
        "Modern\\s+Treaty\\s+Implementation|Jobs,\\s+Growth|Building\\s+Canada\\s+Act|",
        "Broadcasting|Telecommunications|Copyright|Patent|Trademark|Competition\\s+Act"
      )
    ),
    list(
      label = "Out-of-Scope: Aviation, Vehicles, Workplace Safety, Food & Consumer Products",
      description = paste(
        "Aviation/motor-vehicle safety, workplace labour codes, consumer product safety,",
        "drugs/tobacco/cannabis, and terrestrial food/seed/grain/livestock standards."
      ),
      pattern = paste0(
        "Aviation|Aeronautics|Airport|Heliport|Aircraft|Motor\\s+Vehicle|Automobile|",
        "Heavy-duty\\s+Vehicle|On-Road\\s+Vehicle|Off-Road\\s+(?:Small|Compression)|Highway\\s+Traffic|",
        "Labour\\s+Code|Occupational\\s+(?:Health\\s+and\\s+Safety|Safety\\s+and\\s+Health)|",
        "Employment\\s+Equity|Hours\\s+of\\s+Work|Consumer\\s+Chemicals|Consumer\\s+Packaging|",
        "Carriages\\s+and\\s+Strollers|Weights\\s+and\\s+Measures|Tobacco|Vaping|Cannabis|",
        "Controlled\\s+Drugs|Controlled\\s+Substances|Food\\s+and\\s+Drug|Safe\\s+Food\\s+for\\s+Canadians|",
        "Human\\s+Pathogens|Grain\\s+Act|Seeds\\s+Regulations|Feeds\\s+Regulations|Feed\\s+Grain|",
        "Hatching\\s+Egg|Potable\\s+Water\\s+on\\s+Board|Grade\\s+Crossings|",
        "Transportation\\s+Information|Transportation\\s+(?:Safety\\s+Board|Accident\\s+Investigation)|",
        "Hazardous\\s+Products"
      )
    ),
    list(
      label = "Out-of-Scope: Atmospheric Emissions & Climate Pricing (Non-Aquatic)",
      description = paste(
        "Air-quality, greenhouse-gas pricing, fuel sulphur/benzene, appliance efficiency,",
        "and engine tailpipe emissions rules without direct aquatic/fish-habitat provisions."
      ),
      pattern = paste0(
        "Greenhouse\\s+Gas|Clean\\s+Fuel|Clean\\s+Electricity|Output-Based\\s+Pricing|",
        "Energy\\s+Efficiency|Multi-Sector\\s+Air\\s+Pollutants|Volatile\\s+Organic|",
        "Ozone-depleting|Formaldehyde|Landfill\\s+Methane|Carbon\\s+Dioxide\\s+Emissions|",
        "Methane\\s+and\\s+Certain\\s+Volatile|Sulphur\\s+in\\s+(?:Gasoline|Diesel)|",
        "Benzene\\s+in\\s+Gasoline|Architectural\\s+Coatings|Marine\\s+Spark-Ignition\\s+Engine"
      )
    ),
    list(
      label = "Out-of-Scope: Vessel Safety, Crewing & Marine Commerce",
      description = paste(
        "Ship construction, crewing/certification, fire/life-saving equipment, cargo tackle,",
        "marine security, and cabotage rules (distinct from vessel pollution/habitat restrictions)."
      ),
      pattern = paste0(
        "Vessel\\s+Safety\\s+Certificates|Marine\\s+Personnel|Marine\\s+Machinery|",
        "Hull\\s+Construction|Load\\s+Line|Vessel\\s+Fire\\s+Safety|Fire\\s+and\\s+Boat|",
        "Life\\s+Saving\\s+Equipment|Tackle\\s+Regulations|Cargo,\\s+Fumigation|",
        "Safe\\s+Working\\s+Practices|Competency\\s+of\\s+Operators|Small\\s+Vessel\\s+Regulations|",
        "Collision\\s+Regulations|General\\s+Pilotage|Vessel\\s+Clearance|",
        "Marine\\s+Safety\\s+Management|Coasting\\s+Trade|Marine\\s+Transportation\\s+Security"
      )
    )
  )
)

#' Remove place-name and First Nation false positives before counting salmon keywords
scrub_salmon_toponyms <- function(texts, toponyms = SCREENING_CONFIG$salmon_toponym_exclusions) {
  out <- fifelse(is.na(texts), "", texts)
  norm_toponyms <- str_squish(tolower(stri_replace_all_regex(toponyms, "[[:punct:]]+", " ")))
  norm_toponyms <- unique(norm_toponyms[nzchar(norm_toponyms)])
  if (length(norm_toponyms) == 0L || length(out) == 0L) return(out)

  norm_toponyms <- norm_toponyms[order(-nchar(norm_toponyms))]
  phrase_pats <- vapply(norm_toponyms, function(p) {
    tokens <- strsplit(p, " ", fixed = TRUE)[[1]]
    paste(vapply(tokens, escape_regex, character(1)), collapse = "(?:[[:punct:]]|\\s)+")
  }, character(1))
  pat <- paste0("(?i)(?<![[:alnum:]_])(?:", paste(phrase_pats, collapse = "|"), ")(?![[:alnum:]_])")

  has_hit <- which(nzchar(out) & stri_detect_regex(out, "(?i)\\b(?:salmon|chum|pink)\\b"))
  if (length(has_hit) > 0L) {
    out[has_hit] <- str_squish(stri_replace_all_regex(out[has_hit], pat, " "))
  }
  out
}

#' Flag non-BC / eastern / northern / Great Lakes statutes by title and enabling Act name
is_non_bc_regional_title <- function(title, enabling_act_name = NULL) {
  n <- length(title)
  if (n == 0L) return(logical(0))
  enab <- if (is.null(enabling_act_name)) rep("", n) else fifelse(is.na(enabling_act_name), "", enabling_act_name)
  combined <- trimws(paste(fifelse(is.na(title), "", title), enab))

  pat <- paste0(
    "(?i)\\b(?:",
    paste(SCREENING_CONFIG$non_bc_region_patterns, collapse = "|"),
    ")\\b"
  )
  out <- rep(FALSE, n)
  ok <- nzchar(combined)
  if (any(ok)) out[ok] <- stri_detect_regex(combined[ok], pat)
  out
}

#' Classify statutes matching explicitly out-of-scope federal statutory families
classify_out_of_scope_family <- function(title, enabling_act_name = NULL) {
  n <- length(title)
  if (n == 0L) return(character(0))
  enab <- if (is.null(enabling_act_name)) rep("", n) else fifelse(is.na(enabling_act_name), "", enabling_act_name)
  combined <- trimws(paste(fifelse(is.na(title), "", title), enab))

  out <- rep(NA_character_, n)
  ok <- nzchar(combined)
  if (!any(ok)) return(out)

  for (fam in SCREENING_CONFIG$out_of_scope_families) {
    rem <- ok & is.na(out)
    if (!any(rem)) break
    pat <- paste0("(?i)\\b(?:", fam$pattern, ")\\b")
    matched <- stri_detect_regex(combined[rem], pat)
    if (any(matched)) {
      out[which(rem)[matched]] <- fam$label
    }
  }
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
  n_words <- fifelse(nzchar(clean_texts), as.integer(stri_count_fixed(clean_texts, " ") + 1L), 0L)
  salmon_texts <- scrub_salmon_toponyms(clean_texts)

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

  kw_sub <- unique(kw_dt[, .(keyword, keyword_list, scope, management_domain, activity_l2)])
  sal_kws <- unique(kw_sub[scope == "1 - Salmon"]$keyword)
  uniq_kws <- unique(kw_sub$keyword)

  kw_counts <- matrix(0L, nrow = n, ncol = length(uniq_kws))
  colnames(kw_counts) <- uniq_kws

  non_empty <- which(nzchar(clean_texts))
  if (length(non_empty) > 0) {
    sub_texts <- clean_texts[non_empty]
    sub_sal_texts <- salmon_texts[non_empty]
    for (j in seq_along(uniq_kws)) {
      kw_str <- uniq_kws[j]
      pat <- paste0("(?<![[:alnum:]_])", escape_regex(tolower(kw_str)), "(?![[:alnum:]_])")
      # Count Scope 1 salmon keywords on toponym-scrubbed text so place names do not pollute salmon or Fisheries hits
      target_vec <- if (kw_str %in% sal_kws) sub_sal_texts else sub_texts
      kw_counts[non_empty, j] <- stri_count_regex(target_vec, pat)
    }
  }

  # 1 - Salmon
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

  relevance_hit_density <- fifelse(
    n_words > 0L,
    round(10000 * (n_salmon_hits + n_fish_hits + n_habitat_hits) / pmax(n_words, 1L), 2),
    0.0
  )

  data.table(
    n_words = n_words,
    n_salmon_hits = n_salmon_hits,
    n_salmon_unique_kw = n_salmon_uniq,
    salmon_keywords = vapply(salmon_kws_list, function(x) if (length(x)) paste(sort(unique(x)), collapse = "; ") else "", character(1)),
    n_fish_hits = n_fish_hits,
    n_fish_unique_kw = n_fish_uniq,
    n_habitat_hits = n_habitat_hits,
    n_habitat_unique_kw = n_habitat_uniq,
    n_governance_hits = n_gov_hits,
    n_governance_unique_kw = n_gov_uniq,
    relevance_hit_density = relevance_hit_density,
    n_domains_matched = lengths(domains_list),
    matched_domains = vapply(domains_list, function(x) if (length(x)) paste(sort(unique(x)), collapse = "; ") else "", character(1)),
    n_iucn_matched = lengths(iucn_list),
    matched_iucn_l2 = vapply(iucn_list, function(x) if (length(x)) paste(sort(unique(x)), collapse = "; ") else "", character(1))
  )
}

#' Build appendix_federal_screening_summary.csv from classified screening table
build_screening_summary <- function(screen_dt) {
  th <- SCREENING_CONFIG$thresholds

  stage_order_map <- data.table(
    screening_stage = c(
      "Stage 1 - Statutory Status",
      "Stage 2 - Instrument Form",
      "Stage 3 - Geographic Scope",
      "Stage 4 - Statutory Family",
      "Stage 5 - Keyword & Density Screen",
      "Stage 5 - Keyword & Density Screen",
      "Stage 5 - Keyword & Density Screen",
      "Stage 5 - Keyword & Density Screen",
      "Stage 5 - Keyword & Density Screen",
      "Stage 5 - Keyword & Density Screen"
    ),
    screening_decision = c(
      "Excluded - Repealed",
      "Excluded - Statutory Instrument (SI)",
      "Excluded - Non-BC Region",
      "Excluded - Out-of-Scope Domain",
      "Excluded - No Keyword Match",
      "Excluded - Below Keyword Threshold",
      "Excluded - Low Keyword Density",
      "Retained - Tier 1 (Salmon/Fish or Core Enabling Act)",
      "Retained - Tier 2 (Multi-Domain Habitat)",
      "Retained - Tier 2 (Companion Enabling Act)"
    ),
    stage_order = c(1L, 2L, 3L, 4L, 5L, 6L, 7L, 8L, 9L, 10L)
  )

  rule_lookup <- function(stage, decision, ex_cat) {
    if (decision == "Excluded - Repealed") {
      return("XML contains <Repealed/> node in Justice Canada consolidation")
    }
    if (decision == "Excluded - Statutory Instrument (SI)") {
      return("Non-regulatory statutory instrument with SI- prefix (notices, proclamations, orders)")
    }
    if (decision == "Excluded - Non-BC Region") {
      return("Title or enabling Act targets non-BC province/territory, eastern/Arctic MPA/park, or non-Pacific species")
    }
    if (decision == "Excluded - Out-of-Scope Domain") {
      idx <- which(vapply(SCREENING_CONFIG$out_of_scope_families, function(f) identical(f$label, ex_cat), logical(1)))
      if (length(idx) == 1L) return(SCREENING_CONFIG$out_of_scope_families[[idx]]$description)
      return("Matched out-of-scope federal statutory family")
    }
    if (decision == "Retained - Tier 1 (Salmon/Fish or Core Enabling Act)") {
      return(sprintf(
        "Salmon hits > 0 (after toponym scrub), OR >= %d unique fish keywords with density >= %.0f/10k words, OR under included enabling Act with fish hits > 0 or >= %d unique habitat keywords & density >= %.0f/10k words",
        th$tier1_fish_unique_kw, th$tier1_fish_min_density,
        th$tier1_enabling_habitat_unique_kw, th$tier1_enabling_habitat_min_density
      ))
    }
    if (decision == "Retained - Tier 2 (Multi-Domain Habitat)") {
      return(sprintf(
        ">= %d unique habitat keywords across >= %d management domains with density >= %.0f/10k words",
        th$tier2_habitat_unique_kw, th$tier2_domains_matched, th$tier2_min_density
      ))
    }
    if (decision == "Retained - Tier 2 (Companion Enabling Act)") {
      return("Federal Act surviving Stages 1-4 that serves as the enabling Act for a Retained candidate Regulation")
    }
    if (decision == "Excluded - Low Keyword Density") {
      return(sprintf(
        "Cleared unique keyword counts but fell below density floor (%.0f/10k Tier 1 or %.0f/10k Tier 2)",
        th$tier1_fish_min_density, th$tier2_min_density
      ))
    }
    if (decision == "Excluded - Below Keyword Threshold") {
      return("Had >= 1 domain/governance match but fell below Tier 1 and Tier 2 unique keyword thresholds")
    }
    "Zero domain or governance keyword matches in operative text"
  }

  agg <- screen_dt[, .(
    n_statutes = .N,
    pct_of_corpus = round(100 * .N / nrow(screen_dt), 2),
    n_already_in_manifest = sum(manifest_status == "included"),
    n_manifest_excluded = sum(manifest_status == "excluded"),
    n_new_candidates = sum(manifest_status == "new_candidate")
  ), by = .(screening_stage, screening_decision, exclusion_category)]

  agg <- merge(agg, stage_order_map, by = c("screening_stage", "screening_decision"), all.x = TRUE)
  agg[, rule_description := mapply(rule_lookup, screening_stage, screening_decision, exclusion_category, USE.NAMES = FALSE)]
  setorder(agg, stage_order, -n_statutes, exclusion_category)
  agg[, .(stage_order, screening_stage, screening_decision, exclusion_category,
          n_statutes, pct_of_corpus, n_already_in_manifest, n_manifest_excluded,
          n_new_candidates, rule_description)]
}

#' Generate appendix_federal_screening_rules.md directly from SCREENING_CONFIG and screening output
write_screening_rules_doc <- function(doc_path, screen_dt, summary_dt, repo_sha) {
  th <- SCREENING_CONFIG$thresholds
  n_total <- nrow(screen_dt)
  n_acts <- sum(screen_dt$legislation_type == "Act")
  n_regs <- sum(screen_dt$legislation_type == "Regulations")
  n_stage1 <- sum(screen_dt$screening_stage == "Stage 1 - Statutory Status")
  n_stage2 <- sum(screen_dt$screening_stage == "Stage 2 - Instrument Form")
  n_stage3 <- sum(screen_dt$screening_stage == "Stage 3 - Geographic Scope")
  n_stage4 <- sum(screen_dt$screening_stage == "Stage 4 - Statutory Family")
  n_stage5_in <- sum(screen_dt$screening_stage == "Stage 5 - Keyword & Density Screen")
  n_retained <- sum(grepl("^Retained - Tier", screen_dt$screening_decision))
  n_new_t1 <- sum(screen_dt$manifest_status == "new_candidate" & screen_dt$screening_decision == "Retained - Tier 1 (Salmon/Fish or Core Enabling Act)")
  n_new_t2h <- sum(screen_dt$manifest_status == "new_candidate" & screen_dt$screening_decision == "Retained - Tier 2 (Multi-Domain Habitat)")
  n_new_t2c <- sum(screen_dt$manifest_status == "new_candidate" & screen_dt$screening_decision == "Retained - Tier 2 (Companion Enabling Act)")
  n_new_total <- n_new_t1 + n_new_t2h + n_new_t2c

  inc_dt <- screen_dt[manifest_status == "included"]
  inc_stage14_excl <- inc_dt[!screening_stage == "Stage 5 - Keyword & Density Screen"]
  inc_summary <- inc_dt[, .(n_included = .N, statutes = paste(instrument_id, collapse = ", ")),
                        by = .(screening_stage, screening_decision)]

  lines <- c(
    "# Federal Statute Screening Rules and PRISMA-Style Corpus Funnel",
    "",
    sprintf("- **Generated:** %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    sprintf("- **Source Corpus:** `justicecanada/laws-lois-xml` (commit `%s`)", repo_sha %||% "unknown"),
    sprintf("- **Total Consolidated XML Files Screened:** %d (%d Acts, %d Regulations)", n_total, n_acts, n_regs),
    sprintf("- **Manifest Reference:** `data/statute_manifest.csv` (%d currently included federal statutes)", nrow(inc_dt)),
    "",
    "---",
    "",
    "## 1. Pre-Scoring Normalization & Density Definition",
    "",
    "1. **Operative Text Extraction:** For non-repealed statutes, operative text combines `<Body>` and substantive `<Schedule>` nodes, excluding transitional/amending schedule titles (`Amendments`, `Related Provisions`, `Transitional`).",
    "2. **Text Normalization & Word Count (`n_words`):** Text is lowercased, punctuation is replaced with spaces, whitespace is squished, and `n_words` counts alphanumeric word tokens.",
    sprintf("3. **Salmon Toponym Scrubbing:** Before counting Scope 1 (`1 - Salmon`) keywords (so place names and non-BC First Nation names do not create false Tier 1 hits or spurious `Fisheries` domain matches), exact multi-word toponym phrases are removed: `%s`.",
            paste(SCREENING_CONFIG$salmon_toponym_exclusions, collapse = "`, `")),
    "4. **Legacy Enabling Authority Resolution:** XML `<EnablingAuthority>` links referencing legacy statute `N-7` (*National Energy Board Act*) are mapped to `C-15.1` (*Canadian Energy Regulator Act*) when checking whether a regulation falls under an included manifest Act.",
    "5. **Relevance Hit Density (`relevance_hit_density`):** Normalized keyword density per 10,000 operative words:",
    "   `relevance_hit_density = 10000 * (n_salmon_hits + n_fish_hits + n_habitat_hits) / max(n_words, 1)`",
    "",
    "---",
    "",
    "## 2. Five-Stage Mutually Exclusive Screening Funnel",
    "",
    sprintf("Statutes pass sequentially through Stages 1–4; **%d** statutes surviving Stages 1–4 enter Stage 5 keyword and density scoring, retaining **%d** statutes (**%d new candidates** outside the current manifest):", n_stage5_in, n_retained, n_new_total),
    "",
    sprintf("- **Stage 1 — Statutory Status (`%d` excluded):** Exclude statutes whose XML root contains `<Repealed/>` (`Excluded - Repealed`).", n_stage1),
    sprintf("- **Stage 2 — Instrument Form (`%d` excluded):** Exclude non-regulatory statutory instruments with `SI-` IDs, such as COSEWIC assessment receipts, decisions-not-to-add notices, and electoral proclamations (`Excluded - Statutory Instrument (SI)`).", n_stage2),
    sprintf("- **Stage 3 — Geographic Scope (`%d` excluded):** Exclude statutes whose title or enabling Act name identifies non-BC provinces/territories, eastern/Arctic watersheds or MPAs, national parks outside BC, or exclusively Atlantic/prairie species (`Excluded - Non-BC Region`).", n_stage3),
    "  - *Provinces, territories & non-BC regions pattern:* `", SCREENING_CONFIG$non_bc_region_patterns[["provinces_watersheds"]], "`",
    "  - *Named eastern/Arctic/prairie sites, MPAs, First Nations & species pattern:* `", SCREENING_CONFIG$non_bc_region_patterns[["named_sites_species"]], "`",
    sprintf("- **Stage 4 — Out-of-Scope Statutory Family (`%d` excluded):** Exclude statutes matching five explicitly defined non-salmon/non-aquatic federal regulatory families (checked against both statute title and enabling Act name):", n_stage4)
  )

  for (fam in SCREENING_CONFIG$out_of_scope_families) {
    lines <- c(lines, sprintf("  - **%s:** %s", fam$label, fam$description))
  }

  lines <- c(
    lines,
    sprintf("- **Stage 5 — Keyword & Hit-Density Retention (`%d` retained; `%d` excluded):**", n_retained, n_stage5_in - n_retained),
    sprintf("  - **Retained - Tier 1 (Salmon/Fish or Core Enabling Act):** `n_salmon_hits > 0` (toponym-scrubbed), OR (`n_fish_unique_kw >= %d` AND `relevance_hit_density >= %.1f`), OR (`enabling_act_in_manifest == TRUE` AND [`n_fish_hits > 0` OR (`n_habitat_unique_kw >= %d` AND `relevance_hit_density >= %.1f`)]).",
            th$tier1_fish_unique_kw, th$tier1_fish_min_density,
            th$tier1_enabling_habitat_unique_kw, th$tier1_enabling_habitat_min_density),
    sprintf("  - **Retained - Tier 2 (Multi-Domain Habitat):** Not Tier 1, AND `n_habitat_unique_kw >= %d` AND `n_domains_matched >= %d` AND `relevance_hit_density >= %.1f`.",
            th$tier2_habitat_unique_kw, th$tier2_domains_matched, th$tier2_min_density),
    "  - **Retained - Tier 2 (Companion Enabling Act):** Any federal Act surviving Stages 1–4 that was not already retained in Stage 5, when at least one of its subsidiary Regulations was retained in Tier 1 or Tier 2.",
    sprintf("  - **Stage 5 Exclusions:** Statutes clearing unique-keyword minimums but falling below the density floor (`Excluded - Low Keyword Density`), statutes below unique-keyword minimums (`Excluded - Below Keyword Threshold`), and zero-hit statutes (`Excluded - No Keyword Match`)."),
    "",
    "---",
    "",
    "## 3. Screening Funnel Counts (`appendix_federal_screening_summary.csv`)",
    "",
    "| Stage | Decision | Category / Family | Statutes | % Corpus | In Manifest | Excluded in Manifest | New Candidates |",
    "| :--- | :--- | :--- | ---: | ---: | ---: | ---: | ---: |"
  )

  for (i in seq_len(nrow(summary_dt))) {
    r <- summary_dt[i]
    cat_txt <- if (nzchar(r$exclusion_category)) r$exclusion_category else "—"
    lines <- c(lines, sprintf(
      "| %s | %s | %s | %d | %.2f%% | %d | %d | %d |",
      r$screening_stage, r$screening_decision, cat_txt,
      r$n_statutes, r$pct_of_corpus, r$n_already_in_manifest,
      r$n_manifest_excluded, r$n_new_candidates
    ))
  }
  lines <- c(lines, sprintf("| **Total** | | | **%d** | **100.00%%** | **%d** | **%d** | **%d** |",
                            sum(summary_dt$n_statutes),
                            sum(summary_dt$n_already_in_manifest),
                            sum(summary_dt$n_manifest_excluded),
                            sum(summary_dt$n_new_candidates)))

  lines <- c(
    lines,
    "",
    "---",
    "",
    "## 4. Validation Against Currently Included Federal Statutes",
    "",
    sprintf("- **False exclusions in Stages 1–4 among the %d included Federal statutes:** **%d**",
            nrow(inc_dt), nrow(inc_stage14_excl)),
    "",
    "| Stage | Screening Decision | Included Statutes | IDs |",
    "| :--- | :--- | ---: | :--- |"
  )
  for (i in seq_len(nrow(inc_summary))) {
    r <- inc_summary[i]
    id_preview <- if (nchar(r$statutes) > 120) paste0(substr(r$statutes, 1, 117), "...") else r$statutes
    lines <- c(lines, sprintf("| %s | %s | %d | `%s` |", r$screening_stage, r$screening_decision, r$n_included, id_preview))
  }

  lines <- c(
    lines,
    "",
    "> **Note on included statutes falling below Stage 5 thresholds:** Short institutional/enabling Acts (e.g., *Department of Fisheries and Oceans Act*, *Canada Water Agency Act*, *Fisheries Development Act*, *Tla'amin Final Agreement Act*, *Impact Assessment Act*) contain high-level governance or enabling powers with fewer domain-specific keywords per clause than technical regulations; they are already anchored in `data/statute_manifest.csv` by institutional domain knowledge.",
    "",
    "---",
    "",
    "## 5. New Candidate Review Files",
    "",
    sprintf("- **Total new candidates for expert review:** **%d** (%d Tier 1, %d Tier 2 Multi-Domain Habitat, %d Tier 2 Companion Enabling Acts)",
            n_new_total, n_new_t1, n_new_t2h, n_new_t2c),
    "- **Candidate review table:** `output/federal_screening_new_candidates.csv` (includes blank `review_decision` and `review_notes` columns for co-author sign-off).",
    "- **Appendix disposition table:** `output/appendix_federal_screening_disposition.csv` (lists every manifest statute, retained candidate, and Stage 5 borderline density exclusion with supporting counts and links).",
    "- **Full 5,888-row master audit table:** `output/federal_screening_full.csv` (local/gitignored)."
  )

  writeLines(lines, doc_path, useBytes = FALSE)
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

  cat("Scoring operative text against validated domain keywords (with toponym scrub & density)...\n")
  scores_dt <- score_corpus_keywords(texts, kw$domain_keywords)

  screen_dt <- cbind(meta_dt, scores_dt)
  legacy_map <- SCREENING_CONFIG$legacy_enabling_act_map
  screen_dt[, enabling_act_resolved := fifelse(
    !is.na(enabling_act_id) & enabling_act_id %in% names(legacy_map),
    unname(legacy_map[enabling_act_id]),
    enabling_act_id
  )]
  screen_dt[, enabling_act_in_manifest := enabling_act_resolved %in% included_fed_acts]
  screen_dt[, is_si_instrument := grepl("^SI-", instrument_id)]
  screen_dt[, non_bc_region := is_non_bc_regional_title(legislation_name, enabling_act_name)]
  screen_dt[, oos_family := classify_out_of_scope_family(legislation_name, enabling_act_name)]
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

  # 5-stage mutually exclusive screening funnel
  th <- SCREENING_CONFIG$thresholds
  screen_dt[, screening_stage := fcase(
    is_repealed == TRUE, "Stage 1 - Statutory Status",
    is_si_instrument == TRUE, "Stage 2 - Instrument Form",
    non_bc_region == TRUE, "Stage 3 - Geographic Scope",
    !is.na(oos_family), "Stage 4 - Statutory Family",
    default = "Stage 5 - Keyword & Density Screen"
  )]

  screen_dt[, screening_decision := fcase(
    screening_stage == "Stage 1 - Statutory Status", "Excluded - Repealed",
    screening_stage == "Stage 2 - Instrument Form", "Excluded - Statutory Instrument (SI)",
    screening_stage == "Stage 3 - Geographic Scope", "Excluded - Non-BC Region",
    screening_stage == "Stage 4 - Statutory Family", "Excluded - Out-of-Scope Domain",
    n_salmon_hits > 0L |
      (n_fish_unique_kw >= th$tier1_fish_unique_kw & relevance_hit_density >= th$tier1_fish_min_density) |
      (enabling_act_in_manifest == TRUE &
        (n_fish_hits > 0L | (n_habitat_unique_kw >= th$tier1_enabling_habitat_unique_kw &
                              relevance_hit_density >= th$tier1_enabling_habitat_min_density))),
    "Retained - Tier 1 (Salmon/Fish or Core Enabling Act)",
    n_habitat_unique_kw >= th$tier2_habitat_unique_kw &
      n_domains_matched >= th$tier2_domains_matched &
      relevance_hit_density >= th$tier2_min_density,
    "Retained - Tier 2 (Multi-Domain Habitat)",
    default = NA_character_
  )]

  # Companion Enabling Act promotion for Acts whose subsidiary Regulations were retained
  candidate_parent_ids <- unique(na.omit(
    screen_dt[grepl("^Retained - Tier", screening_decision) & legislation_type == "Regulations"]$enabling_act_resolved
  ))
  screen_dt[, companion_for_candidate_reg := (
    screening_stage == "Stage 5 - Keyword & Density Screen" &
      is.na(screening_decision) &
      legislation_type == "Act" &
      instrument_id %in% candidate_parent_ids
  )]
  screen_dt[companion_for_candidate_reg == TRUE,
            screening_decision := "Retained - Tier 2 (Companion Enabling Act)"]

  # Assign remaining Stage 5 exclusion subcategories
  screen_dt[is.na(screening_decision), screening_decision := fcase(
    (n_fish_unique_kw >= th$tier1_fish_unique_kw |
       (enabling_act_in_manifest == TRUE & n_habitat_unique_kw >= th$tier1_enabling_habitat_unique_kw) |
       (n_habitat_unique_kw >= th$tier2_habitat_unique_kw & n_domains_matched >= th$tier2_domains_matched)),
    "Excluded - Low Keyword Density",
    (n_salmon_hits + n_fish_hits + n_habitat_hits + n_governance_hits) > 0L,
    "Excluded - Below Keyword Threshold",
    default = "Excluded - No Keyword Match"
  )]

  screen_dt[, exclusion_category := fcase(
    screening_decision == "Excluded - Repealed", "Repealed in Justice Canada XML",
    screening_decision == "Excluded - Statutory Instrument (SI)", "Non-regulatory Statutory Instrument (SI- prefix)",
    screening_decision == "Excluded - Non-BC Region", "Non-BC province, territory, watershed, MPA, park, or eastern/northern species",
    screening_decision == "Excluded - Out-of-Scope Domain", oos_family,
    screening_decision == "Excluded - Low Keyword Density",
    sprintf("Below density floor (%.0f/10k Tier 1 or %.0f/10k Tier 2)", th$tier1_fish_min_density, th$tier2_min_density),
    screening_decision == "Excluded - Below Keyword Threshold", "Below Tier 1/Tier 2 unique keyword thresholds",
    screening_decision == "Excluded - No Keyword Match", "Zero domain keyword matches",
    default = ""
  )]

  screen_dt[, recommended_tier := screening_decision]

  decision_order <- c(
    "Retained - Tier 1 (Salmon/Fish or Core Enabling Act)",
    "Retained - Tier 2 (Multi-Domain Habitat)",
    "Retained - Tier 2 (Companion Enabling Act)",
    "Excluded - Low Keyword Density",
    "Excluded - Below Keyword Threshold",
    "Excluded - Out-of-Scope Domain",
    "Excluded - Non-BC Region",
    "Excluded - Statutory Instrument (SI)",
    "Excluded - Repealed",
    "Excluded - No Keyword Match"
  )
  screen_dt[, decision_rank := match(screening_decision, decision_order)]
  setorder(screen_dt, decision_rank, -enabling_act_in_manifest, -n_salmon_hits, -relevance_hit_density, legislation_name)
  screen_dt[, decision_rank := NULL]

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  full_path <- file.path(output_dir, "federal_screening_full.csv")
  cand_path <- file.path(output_dir, "federal_screening_new_candidates.csv")
  sum_path  <- file.path(output_dir, "appendix_federal_screening_summary.csv")
  disp_path <- file.path(output_dir, "appendix_federal_screening_disposition.csv")
  doc_path  <- file.path(output_dir, "appendix_federal_screening_rules.md")

  full_cols <- c(
    "instrument_id", "legislation_type", "legislation_name", "is_repealed",
    "enabling_act_id", "enabling_act_name", "enabling_act_resolved", "enabling_act_in_manifest",
    "last_amended_date", "n_words", "n_salmon_hits", "n_salmon_unique_kw", "salmon_keywords",
    "n_fish_hits", "n_fish_unique_kw", "n_habitat_hits", "n_habitat_unique_kw",
    "n_governance_hits", "n_governance_unique_kw", "relevance_hit_density",
    "n_domains_matched", "matched_domains", "n_iucn_matched", "matched_iucn_l2",
    "manifest_status", "manifest_exclusion_reason",
    "screening_stage", "screening_decision", "exclusion_category",
    "source_locator", "url"
  )
  fwrite(screen_dt[, ..full_cols], full_path, quote = TRUE, na = "")

  candidates <- screen_dt[
    manifest_status == "new_candidate" & grepl("^Retained - Tier", screening_decision)
  ][, ..full_cols]
  candidates[, `:=`(review_decision = "", review_notes = "")]
  cand_cols <- c("review_decision", "review_notes", full_cols)
  fwrite(candidates[, ..cand_cols], cand_path, quote = TRUE, na = "")

  summary_dt <- build_screening_summary(screen_dt)
  stopifnot(sum(summary_dt$n_statutes) == nrow(screen_dt))
  fwrite(summary_dt, sum_path, quote = TRUE, na = "")

  disp_cols <- c(
    "instrument_id", "legislation_type", "legislation_name", "enabling_act_id", "enabling_act_name",
    "manifest_status", "screening_stage", "screening_decision", "exclusion_category",
    "n_words", "n_salmon_hits", "n_fish_unique_kw", "n_habitat_unique_kw",
    "relevance_hit_density", "n_domains_matched", "matched_domains", "url"
  )
  disposition_dt <- screen_dt[
    manifest_status %in% c("included", "excluded") |
      grepl("^Retained - Tier", screening_decision) |
      screening_decision == "Excluded - Low Keyword Density",
    ..disp_cols
  ]
  fwrite(disposition_dt, disp_path, quote = TRUE, na = "")

  write_screening_rules_doc(doc_path, screen_dt, summary_dt, repo_sha)

  # Summary console report
  elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  cat(sprintf("\n=== FEDERAL SCREENING FUNNEL SUMMARY (%.1f s, %d parse errors) ===\n", elapsed, parse_errors))
  print(summary_dt[, .(stage_order, screening_stage, screening_decision, exclusion_category,
                       n_statutes, n_already_in_manifest, n_new_candidates)])

  inc_rows <- screen_dt[manifest_status == "included"]
  cat(sprintf("\nManifest validation among %d included federal statutes (Stages 1-4 exclusions: %d):\n",
              nrow(inc_rows), nrow(inc_rows[screening_stage != "Stage 5 - Keyword & Density Screen"])))
  print(inc_rows[, .N, by = .(screening_stage, screening_decision)][order(-N)])

  cat(sprintf("\nOutputs written:\n  - %s (%d rows)\n  - %s (%d new candidates)\n  - %s (%d funnel rows)\n  - %s (%d disposition rows)\n  - %s\n",
              full_path, nrow(screen_dt),
              cand_path, nrow(candidates),
              sum_path, nrow(summary_dt),
              disp_path, nrow(disposition_dt),
              doc_path))

  invisible(list(full = screen_dt, candidates = candidates, summary = summary_dt, disposition = disposition_dt))
}

if (sys.nframe() == 0) {
  run_federal_screening()
  notify_done()
}
