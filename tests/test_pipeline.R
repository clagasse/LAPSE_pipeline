################################################################################
# Title: Unit & Integration Tests for LAPSE Pipeline
# Run with: Rscript tests/test_pipeline.R
################################################################################

library(testthat)
library(here)
library(data.table)
library(DBI)
library(RSQLite)

utils_candidates <- c("R/utils.R", "../R/utils.R", "LAPSE_pipeline/R/utils.R")
utils_path <- utils_candidates[file.exists(utils_candidates)][1]
if (is.na(utils_path)) stop("Cannot locate R/utils.R")
source(utils_path)
init_pipeline_root()

source(here("R", "validate_keywords.R"))
source(here("R", "parse_federal_xml.R"))
source(here("R", "parse_bc_xml.R"))
source(here("03_database_labels.R"))
source(here("05_actionable_clauses.R"))
source(here("00a_screen_federal_statutes.R"))
source(here("00b_screen_bc_statutes.R"))

test_that("Tidy keyword schema validates with zero errors", {
  kw <- load_and_validate_keywords()
  expect_true(nrow(kw$taxonomy) >= 40)
  expect_true(nrow(kw$domain_keywords) >= 350)
  expect_true(nrow(kw$clause_intent_keywords) >= 140)
  expect_false(any(grepl(";", kw$domain_keywords$keyword, fixed = TRUE)))
  expect_false(any(grepl("[\r\n]", kw$domain_keywords$keyword)))
})

test_that("Word-boundary matching prevents substring false positives and cross-axis collisions", {
  kw <- load_and_validate_keywords()
  dom_enriched <- merge(
    kw$domain_keywords,
    unique(kw$taxonomy[, .(activity_l2, management_domain, activity_l1)]),
    by = c("activity_l2", "management_domain"),
    all.x = TRUE
  )
  iucn_kw <- dom_enriched[keyword_list == "iucn_l2"]
  sal_kw <- dom_enriched[keyword_list == "salmon_scope"]
  ct_kw <- kw$clause_intent_keywords[source_group == "clause_type"]

  test_texts <- c(
    "A person who harvested salmon must report the catch.",
    "A person shall not fish and must not cause damage to habitat.",
    "The operator must determine whether pesticide runoff affects water quality."
  )
  ids <- 1:3

  m_iucn <- match_keyword_table(test_texts, ids, iucn_kw, "IUCN", "activity_l2", "paragraph")
  m_sal  <- match_keyword_table(test_texts, ids, sal_kw, "Salmon Scope", NULL, "paragraph")
  m_ct   <- match_keyword_table(test_texts, ids, ct_kw, "Clause Type", "category", "paragraph")

  # 1. "harvested salmon" matches BOTH Fisheries (5.4) AND 1 - Salmon
  expect_true("5.4 Fishing, Harvesting & Controlling Aquatic Species" %in% m_iucn[paragraph_id == 1]$label_value)
  expect_true("salmon" %in% m_sal[paragraph_id == 1]$keyword)

  # 2. "shall" / "must not" in #2 triggers Restrictions & Prohibitions ONLY, NOT Instruction
  expect_true("Restrictions & Prohibitions" %in% m_ct[paragraph_id == 2]$label_value)
  expect_false("Instruction" %in% m_ct[paragraph_id == 2]$label_value)

  # 3. "damage" does NOT match "dam"
  expect_false("dam" %in% m_iucn[paragraph_id == 2]$keyword)

  # 4. "determine" does NOT match "mine"; "pesticide" matches 9.1 ONLY, NOT 8.2 "pest"
  expect_false("mine" %in% m_iucn[paragraph_id == 3]$keyword)
  expect_false("pest" %in% m_iucn[paragraph_id == 3]$keyword)
  expect_true("9.1 Water-Borne & Other Effluent Pollution" %in% m_iucn[paragraph_id == 3]$label_value)
})

test_that("Federal XML parser extracts Fisheries Act s.29, SOR-93-54 EnablingAuthority, and SOR-2019-320", {
  repo_dir <- here("data", "raw_xml", "federal_repo")
  skip_if_not(dir.exists(file.path(repo_dir, "eng")), "Federal XML repo not cloned")

  f14_path <- file.path(repo_dir, "eng", "acts", "F-14.xml")
  f14 <- parse_federal_xml(f14_path, 1L)
  s29 <- f14$paragraphs[Section == "29"]
  expect_true(nrow(s29) >= 3)
  expect_true(any(s29$paragraph_label == "(a)"))
  expect_true(any(s29$paragraph_label == "(b)"))
  expect_true(nrow(f14$definitions) >= 10)

  sor_path <- file.path(repo_dir, "eng", "regulations", "SOR-93-54.xml")
  sor_meta <- parse_federal_metadata(sor_path)
  expect_equal(sor_meta$enabling_act_id, "F-14")
  sor_parsed <- parse_federal_xml(sor_path, 2L)
  expect_true(nrow(sor_parsed$paragraphs) > 50)

  ord_path <- file.path(repo_dir, "eng", "regulations", "SOR-2019-320.xml")
  ord_parsed <- parse_federal_xml(ord_path, 3L)
  expect_true(nrow(ord_parsed$paragraphs) > 5)

  tox_path <- file.path(repo_dir, "eng", "regulations", "SOR-2025-270.xml")
  tox_parsed <- parse_federal_xml(tox_path, 4L)
  expect_true(nrow(tox_parsed$paragraphs) > 20)

  tdg_path <- file.path(repo_dir, "eng", "regulations", "SOR-2001-286.xml")
  tdg_parsed <- parse_federal_xml(tdg_path, 5L)
  expect_true(nrow(tdg_parsed$paragraphs) > 5000)
})

test_that("Actionable clause negation guard excludes must not / shall not from mandatory", {
  disc_dt <- data.table(keyword = c("must", "shall", "may"), type = c("mandatory", "mandatory", "discretionary"))
  expect_true(is.na(extract_discretion_type("The Minister must not issue a permit.", disc_dt)))
  expect_true(is.na(extract_discretion_type("A fisheries officer shall not seize gear.", disc_dt)))
  expect_equal(extract_discretion_type("The Minister must issue a permit.", disc_dt), "mandatory")
  expect_equal(extract_discretion_type("The Minister may issue a permit.", disc_dt), "discretionary")
})

test_that("BC CiviX XML parser extracts single-doc, regulation, and multi-part statutes", {
  bc_dir <- here("data", "raw_xml", "provincial")
  skip_if_not(file.exists(file.path(bc_dir, "14015.xml")), "BC XML files not fetched yet")

  wsa <- parse_bc_xml(file.path(bc_dir, "14015.xml"), 1L)
  expect_true(nrow(wsa$paragraphs) > 100)
  expect_true(nrow(wsa$definitions) >= 10)

  fppr <- parse_bc_xml(file.path(bc_dir, "14_2004.xml"), 2L)
  expect_true(nrow(fppr$paragraphs) > 100)

  ema_parts <- sort(list.files(file.path(bc_dir, "03053"), pattern = "\\.xml$", full.names = TRUE))
  expect_true(length(ema_parts) >= 5)
  ema <- parse_bc_xml(ema_parts, 3L)
  expect_true(nrow(ema$paragraphs) > 500)

  cc_parts <- sort(list.files(file.path(bc_dir, "1237548975"), pattern = "\\.xml$", full.names = TRUE))
  expect_true(length(cc_parts) >= 5)
  cc <- parse_bc_xml(cc_parts, 4L)
  expect_true(nrow(cc$paragraphs) > 500)

  if (dir.exists(file.path(bc_dir, "180_90_00"))) {
    pcra_parts <- sort(list.files(file.path(bc_dir, "180_90_00"), pattern = "\\.xml$", full.names = TRUE))
    expect_true(length(pcra_parts) >= 1)
    pcra <- parse_bc_xml(pcra_parts, 5L)
    expect_true(nrow(pcra$paragraphs) > 10)
  }
})

test_that("Federal screening detects non-BC regions, repealed statutes, and operative text", {
  expect_true(is_non_bc_regional_title("Atlantic Fishery Regulations, 1985"))
  expect_true(is_non_bc_regional_title("Ontario Fishery Regulations, 2007"))
  expect_true(is_non_bc_regional_title("Gilbert Bay Marine Protected Area Regulations"))
  expect_true(is_non_bc_regional_title("Wood Buffalo National Park Game Regulations"))
  expect_true(is_non_bc_regional_title(
    "Assessable Activities, Exceptions and Executive Committee Projects Regulations",
    "Yukon Environmental and Socio-economic Assessment Act"
  ))
  expect_false(is_non_bc_regional_title("Pacific Fishery Regulations, 1993"))
  expect_false(is_non_bc_regional_title("Hecate Strait and Queen Charlotte Sound Glass Sponge Reefs Marine Protected Areas Regulations"))

  repo_dir <- here("data", "raw_xml", "federal_repo")
  skip_if_not(dir.exists(file.path(repo_dir, "eng")), "Federal XML repo not cloned")

  f14_rec <- extract_federal_screen_record(file.path(repo_dir, "eng", "acts", "F-14.xml"), "Act")
  expect_false(f14_rec$is_repealed)
  expect_true(nzchar(f14_rec$operative_text))

  rep_rec <- extract_federal_screen_record(file.path(repo_dir, "eng", "regulations", "SOR-2012-285.xml"), "Regulations")
  expect_true(rep_rec$is_repealed)
  expect_equal(rep_rec$operative_text, "")
})

test_that("Toponym scrubbing, out-of-scope classification, and screening outputs validate", {
  scrubbed <- scrub_salmon_toponyms(c(
    "near Salmon Arm and Salmon Cove for chinook salmon",
    "Little Salmon/Carmacks and Chum Creek reserve",
    "chum salmon spawning in the Fraser River"
  ))
  expect_false(grepl("salmon arm", scrubbed[1], ignore.case = TRUE))
  expect_false(grepl("salmon cove", scrubbed[1], ignore.case = TRUE))
  expect_true(grepl("chinook salmon", scrubbed[1], ignore.case = TRUE))
  expect_false(grepl("little salmon", scrubbed[2], ignore.case = TRUE))
  expect_false(grepl("chum creek", scrubbed[2], ignore.case = TRUE))
  expect_true(grepl("chum salmon", scrubbed[3], ignore.case = TRUE))

  expect_equal(classify_out_of_scope_family("Income Tax Act"), "Out-of-Scope: Fiscal, Tax, Banking & Corporate Finance")
  expect_equal(classify_out_of_scope_family("Criminal Code"), "Out-of-Scope: Justice, Security, Defence, Electoral & General Admin")
  expect_equal(classify_out_of_scope_family("Carriages and Strollers Regulations"), "Out-of-Scope: Aviation, Vehicles, Workplace Safety, Food & Consumer Products")
  expect_equal(classify_out_of_scope_family("Clean Fuel Regulations"), "Out-of-Scope: Atmospheric Emissions & Climate Pricing (Non-Aquatic)")
  expect_equal(classify_out_of_scope_family("Life Saving Equipment Regulations"), "Out-of-Scope: Vessel Safety, Crewing & Marine Commerce")

  expect_true(is.na(classify_out_of_scope_family("Fisheries Act")))
  expect_true(is.na(classify_out_of_scope_family("Health of Animals Regulations")))
  expect_true(is.na(classify_out_of_scope_family("Contraventions Regulations")))
  expect_true(is.na(classify_out_of_scope_family("Tang.\u0262wan - \u1e25a\u010dx\u02b7iqak - Tsigis Marine Protected Area Regulations")))

  sum_path <- here("output", "appendix_federal_screening_summary.csv")
  full_path <- here("output", "federal_screening_full.csv")
  doc_path <- here("output", "appendix_federal_screening_rules.md")
  if (file.exists(sum_path) && file.exists(full_path)) {
    sum_dt <- fread(sum_path)
    full_dt <- fread(full_path)
    expect_equal(sum(sum_dt$n_statutes), nrow(full_dt))
    inc_stage14 <- full_dt[manifest_status == "included" & screening_stage != "Stage 5 - Keyword & Density Screen"]
    expect_equal(nrow(inc_stage14), 0L)
    expect_true(file.exists(doc_path))
    expect_true(file.info(doc_path)$size > 500)
  }
})

test_that("BC screening family classifier and outputs validate cleanly", {
  oos <- classify_bc_out_of_scope_family(c(
    "Provincial Sales Tax Act",
    "Family Law Act",
    "Hospital Act",
    "School Act",
    "Residential Tenancy Act",
    "Employment Standards Act",
    "Liquor Control and Licensing Act",
    "Water Sustainability Act",
    "Environmental Management Act",
    "Forest and Range Practices Act",
    "Community Charter",
    "Assessment Act",
    "Professional Governance Act",
    "Fishing Collective Bargaining Act",
    "Public Health Act",
    "Off-Road Vehicle Act",
    "Wildlife Act"
  ))

  expect_equal(oos$oos_family[1], "Out-of-Scope: Provincial Taxation, Revenue, Finance & Pensions")
  expect_equal(oos$oos_family[2], "Out-of-Scope: Courts, Civil/Family Law, Estates & Policing")
  expect_equal(oos$oos_family[3], "Out-of-Scope: Health Care, Hospitals & Social Services")
  expect_equal(oos$oos_family[4], "Out-of-Scope: Education, Universities & Non-Resource Professions")
  expect_equal(oos$oos_family[5], "Out-of-Scope: Business, Corporations, Strata, Tenancy & Motor Vehicles")
  expect_equal(oos$oos_family[6], "Out-of-Scope: Labour, Employment, Workers Compensation & Public Service")
  expect_equal(oos$oos_family[7], "Out-of-Scope: Liquor, Cannabis, Gaming, Elections & Legislature")
  expect_true(all(nzchar(oos$matched_exclusion_term[1:7])))
  expect_true(all(is.na(oos$oos_family[8:17])))

  bc_sum_path <- here("output", "appendix_bc_screening_summary.csv")
  bc_skip_path <- here("output", "appendix_bc_screening_skipped.csv")
  bc_full_path <- here("output", "bc_screening_full.csv")
  bc_doc_path <- here("output", "appendix_bc_screening_rules.md")
  if (file.exists(bc_sum_path) && file.exists(bc_full_path) && file.exists(bc_skip_path)) {
    sum_dt <- fread(bc_sum_path)
    full_dt <- fread(bc_full_path)
    skip_dt <- fread(bc_skip_path)
    expect_equal(sum(sum_dt$n_statutes), nrow(full_dt))
    inc_stage12 <- full_dt[manifest_status == "included" & screening_stage != "Stage 3 - Keyword & Density Screen"]
    expect_equal(nrow(inc_stage12), 0L)
    expect_equal(nrow(skip_dt), nrow(full_dt[screening_stage %in% c("Stage 1 - Statutory Status", "Stage 2 - Provincial Statutory Family")]))
    expect_true(all(nzchar(skip_dt$exclusion_category)))
    expect_true(all(nzchar(skip_dt$matched_exclusion_term)))
    expect_true(file.exists(bc_doc_path))
    expect_true(file.info(bc_doc_path)$size > 500)
  }
})
