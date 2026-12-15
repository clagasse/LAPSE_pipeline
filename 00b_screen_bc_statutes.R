################################################################################
# Title: Screen BC Statutes Corpus (BC Laws CiviX XML API)
# Purpose:
#   Applies Strategy 1 (catalog-first enumeration -> pre-download Stages 1-2
#   exclusion audit -> selective XML download -> Stage 3 keyword & density
#   screening) across all consolidated British Columbia Acts and Regulations in
#   BC Laws (/civix/content/complete/statreg/), cross-references
#   data/statute_manifest.csv, and writes candidate review tables plus full
#   skipped-statute and appendix documentation to output/.
################################################################################

library(here)
library(data.table)
library(xml2)
library(stringi)
library(stringr)
library(jsonlite)

if (!exists("init_pipeline_root", mode = "function")) {
  utils_candidates <- c("R/utils.R", "LAPSE_pipeline/R/utils.R")
  utils_path <- utils_candidates[file.exists(utils_candidates)][1]
  if (is.na(utils_path)) stop("Cannot locate R/utils.R")
  source(utils_path)
}
init_pipeline_root()

source(here("R", "validate_keywords.R"))
source(here("00_fetch_xml.R"))
source(here("03_database_labels.R"))
source(here("00a_screen_federal_statutes.R"))

# ==============================================================================
# Single Source of Truth for BC Screening Rules
# ==============================================================================
BC_SCREENING_CONFIG <- list(
  civix_base = "https://www.bclaws.gov.bc.ca/civix/",
  thresholds = SCREENING_CONFIG$thresholds,
  out_of_scope_families = list(
    list(
      label = "Out-of-Scope: Provincial Taxation, Revenue, Finance & Pensions",
      description = paste(
        "Provincial income, sales, fuel, property-transfer, carbon, speculation, and employer-health",
        "taxes; financial administration/institutions; securities; public-sector pensions; budgets; and real-estate finance."
      ),
      pattern = paste0(
        "Income\\s+Tax|Provincial\\s+Sales\\s+Tax|Property\\s+Transfer\\s+Tax|Carbon\\s+Tax|",
        "Motor\\s+Fuel\\s+Tax|Tobacco\\s+Tax|Speculation\\s+and\\s+Vacancy\\s+Tax|",
        "Employer\\s+Health\\s+Tax|Home\\s+Owner\\s+Grant|Logging\\s+Tax|Mineral\\s+Tax|",
        "School\\s+Tax|Corporation\\s+Capital\\s+Tax|Insurance\\s+Premium\\s+Tax|Hotel\\s+Room\\s+Tax|",
        "Social\\s+Service\\s+Tax|Financial\\s+Administration|Financial\\s+Institutions|",
        "Financial\\s+Services\\s+Authority|Credit\\s+Union|Securities\\s+Act|Pension\\s+Benefits|",
        "Public\\s+Sector\\s+Pension|Teachers\\s+Pension|Municipal\\s+Pension|College\\s+Pension|",
        "Public\\s+Service\\s+Pension|Budget\\s+Measures|Supply\\s+Act|Auditor\\s+General|",
        "Balanced\\s+Budget|Unclaimed\\s+Property|Mortgage\\s+Brokers|Real\\s+Estate\\s+Services|",
        "Real\\s+Estate\\s+Development|Homeowner\\s+Protection|Pooled\\s+Registered\\s+Pension|",
        "International\\s+Business\\s+Activity|Small\\s+Business\\s+Venture|Taxation\\s+\\(Rural\\s+Area\\)|",
        "Special\\s+Accounts\\s+Appropriation|Local\\s+Government\\s+Grants|Municipal\\s+Aid"
      )
    ),
    list(
      label = "Out-of-Scope: Courts, Civil/Family Law, Estates & Policing",
      description = paste(
        "Provincial courts, civil procedure, limitation periods, family/child law, wills and estates,",
        "policing, corrections, human rights, coroners, commercial liens, and property/creditor remedies."
      ),
      pattern = paste0(
        "Family\\s+Law|Family\\s+Maintenance|Adoption\\s+Act|Child,\\s+Family\\s+and\\s+Community\\s+Service|",
        "Wills,\\s+Estates|Estate\\s+Administration|Supreme\\s+Court|Provincial\\s+Court|",
        "Court\\s+of\\s+Appeal|Court\\s+Order|Court\\s+Rules|Small\\s+Claims|Evidence\\s+Act|",
        "Limitation\\s+Act|Jury\\s+Act|Sheriff\\s+Act|Police\\s+Act|Correction\\s+Act|Offence\\s+Act|",
        "Human\\s+Rights\\s+Code|Ombudsperson|Coroners\\s+Act|Crime\\s+Victim|Victims\\s+of\\s+Crime|",
        "Civil\\s+Resolution\\s+Tribunal|Arbitration\\s+Act|Class\\s+Proceedings|Libel\\s+and\\s+Slander|",
        "Negligence\\s+Act|Occupiers\\s+Liability|Personal\\s+Property\\s+Security|Fraudulent|",
        "Creditor\\s+Assistance|Debtor|Enforcement\\s+of\\s+Canadian\\s+Judgments|Name\\s+Act|",
        "Vital\\s+Statistics|Marriage\\s+Act|Cremation,\\s+Interment|Missing\\s+Persons|",
        "Power\\s+of\\s+Attorney|Representation\\s+Agreement|Patients\\s+Property|",
        "Public\\s+Guardian\\s+and\\s+Trustee|Trustee\\s+Act|Parental\\s+Liability|Intimate\\s+Images|",
        "Protection\\s+of\\s+Public\\s+Participation|Legal\\s+Services\\s+Society|Crown\\s+Counsel|",
        "Judicial\\s+Review|Attorney\\s+General\\s+Statutes|Justice\\s+Administration|Civil\\s+Forfeiture|",
        "Adult\\s+Guardianship|Health\\s+Care\\s+\\(Consent\\)|Law\\s+and\\s+Equity|",
        "Criminal\\s+Records\\s+Review|Expropriation\\s+Act"
      )
    ),
    list(
      label = "Out-of-Scope: Health Care, Hospitals & Social Services",
      description = paste(
        "Health authorities, hospitals, medical/pharmaceutical/mental-health delivery, regulated health",
        "professions, income/disability assistance, child care, and social advocacy statutes."
      ),
      pattern = paste0(
        "Health\\s+Professions|Health\\s+Authorities|Hospital\\s+Act|Hospital\\s+Insurance|",
        "Hospital\\s+District|Medicare\\s+Protection|Pharmaceutical\\s+Services|Pharmacy\\s+Operations|",
        "Mental\\s+Health|Emergency\\s+Health\\s+Services|Community\\s+Care\\s+and\\s+Assisted\\s+Living|",
        "Continuing\\s+Care|Laboratory\\s+Services|E-Health|Human\\s+Tissue\\s+Gift|Blood\\s+Donation|",
        "Employment\\s+and\\s+Assistance|Child\\s+Care|Early\\s+Childhood|Representative\\s+for\\s+Children|",
        "Seniors\\s+Advocate|Poverty\\s+Reduction|Accessible\\s+British\\s+Columbia|Access\\s+to\\s+Abortion|",
        "Medical\\s+Practitioners|Nurses|Dentists|Midwives|Optometrists|Psychologists|",
        "Chiropractors|Podiatrists|Safe\\s+Access\\s+to\\s+Schools|Residential\\s+Care|Social\\s+Development"
      )
    ),
    list(
      label = "Out-of-Scope: Education, Universities & Non-Resource Professions",
      description = paste(
        "K-12 schools, universities, colleges, student aid, libraries, and non-natural-resource",
        "professional regulation (law, accounting, architecture, veterinary, social work)."
      ),
      pattern = paste0(
        "School\\s+Act|Independent\\s+School|University\\s+Act|College\\s+and\\s+Institute|",
        "Royal\\s+Roads\\s+University|Thompson\\s+Rivers\\s+University|Teachers\\s+Act|Post-Secondary|",
        "Degree\\s+Authorization|Private\\s+Training|StudentAid|Legal\\s+Profession|Notaries\\s+Act|",
        "Chartered\\s+Professional\\s+Accountants|Accountants\\s+\\([^)]+\\)|Architects\\s+Act|",
        "Veterinarians\\s+Act|Social\\s+Workers\\s+Act|Music\\s+Teachers|Library\\s+Act|",
        "First\\s+Nations\\s+Education|Education\\s+Statutes|Public\\s+Education\\s+Labour"
      )
    ),
    list(
      label = "Out-of-Scope: Business, Corporations, Strata, Tenancy & Motor Vehicles",
      description = paste(
        "Corporate/society/partnership governance, consumer protection, residential/commercial tenancy,",
        "strata property, vehicle insurance/licensing, commercial road transport, and private commercial liens."
      ),
      pattern = paste0(
        "Business\\s+Corporations|Societies\\s+Act|Cooperative\\s+Association|Partnership\\s+Act|",
        "Business\\s+Practices\\s+and\\s+Consumer\\s+Protection|Sale\\s+of\\s+Goods|Consumer\\s+Protection|",
        "Residential\\s+Tenancy|Manufactured\\s+Home\\s+Park\\s+Tenancy|Strata\\s+Property|",
        "Commercial\\s+Tenancy|Hotel\\s+Keepers|Rent\\s+Distress|Insurance\\s+Act|Insurance\\s+\\(Vehicle\\)|",
        "Insurance\\s+Corporation|Motor\\s+Vehicle\\s+Act|Commercial\\s+Transport|Passenger\\s+Transportation|",
        "Motor\\s+Dealer|Payday\\s+Loans|Motion\\s+Picture|Ticket\\s+Sales|Travel\\s+Assurance|",
        "Warehouse\\s+Lien|Warehouse\\s+Receipt|Repairers\\s+Lien|Builders\\s+Lien|Franchises\\s+Act|",
        "Electronic\\s+Transactions|International\\s+Sale\\s+of\\s+Goods|Business\\s+Number|Short-Term\\s+Rental"
      )
    ),
    list(
      label = "Out-of-Scope: Labour, Employment, Workers Compensation & Public Service",
      description = paste(
        "General employment standards, labour relations, public-sector collective bargaining,",
        "workers compensation, pay transparency, and skilled trades administration."
      ),
      pattern = paste0(
        "Employment\\s+Standards|Labour\\s+Relations\\s+Code|Workers\\s+Compensation|",
        "Public\\s+Service\\s+Act|Public\\s+Service\\s+Labour|Public\\s+Sector\\s+Employers|",
        "Pay\\s+Transparency|Temporary\\s+Foreign\\s+Worker|Skills\\s+Development|SkilledTradesBC|",
        "Apprenticeship|Fire\\s+and\\s+Police\\s+Services\\s+Collective\\s+Bargaining|",
        "Health\\s+Authorities\\s+Collective"
      )
    ),
    list(
      label = "Out-of-Scope: Liquor, Cannabis, Gaming, Elections & Legislature",
      description = paste(
        "Liquor/cannabis/tobacco/gaming regulation, provincial and local elections, legislative",
        "assembly/ethics, FOIA/privacy, statutory interpretation, emblems, and statutory holidays."
      ),
      pattern = paste0(
        "Liquor\\s+Control|Liquor\\s+Distribution|Cannabis\\s+Control|Cannabis\\s+Distribution|",
        "Gaming\\s+Control|Lottery\\s+Corporation|Horse\\s+Racing|Election\\s+Act|",
        "Local\\s+Elections\\s+Campaign|Recall\\s+and\\s+Initiative|Constitution\\s+Act|",
        "Legislative\\s+Assembly|Members'\\s+Conflict|Members'\\s+Remuneration|",
        "Lobbyists\\s+Transparency|Freedom\\s+of\\s+Information|Personal\\s+Information\\s+Protection|",
        "Information\\s+Management|Statistics\\s+Act|Document\\s+Disposal|Interpretation\\s+Act|",
        "Statute\\s+Revision|Regulations\\s+Act|Crown\\s+Proceeding|Escheat\\s+Act|Flag\\s+Act|",
        "Floral\\s+Emblem|Holiday\\s+Act|Time\\s+Act|Tobacco\\s+and\\s+Vapour|Boxing|",
        "Athletic\\s+Commissioner|B\\.C\\.\\s+Day|Family\\s+Day|National\\s+Day\\s+for\\s+Truth"
      )
    )
  )
)

#' Normalize BC statute/regulation titles for manifest and parent-Act matching
norm_bc_title <- function(x) {
  y <- tolower(fifelse(is.na(x), "", x))
  y <- gsub("\\s*\\[r?sbc[^\\]]*\\]\\s*c\\.\\s*[a-z0-9.-]+\\s*$", "", y)
  y <- gsub("\\s*-\\s*\\d+/\\d+\\s*$", "", y)
  y <- gsub("\\s+bc\\s*$", "", y)
  y <- gsub("[^a-z0-9]+", " ", y)
  str_squish(y)
}

#' Classify BC statutes matching out-of-scope provincial statutory families
classify_bc_out_of_scope_family <- function(title, parent_act_name = NULL) {
  n <- length(title)
  if (n == 0L) {
    return(data.table(oos_family = character(0), matched_exclusion_term = character(0)))
  }
  parent <- if (is.null(parent_act_name)) rep("", n) else fifelse(is.na(parent_act_name), "", parent_act_name)
  combined <- trimws(paste(fifelse(is.na(title), "", title), parent))

  oos_family <- rep(NA_character_, n)
  matched_term <- rep("", n)
  ok <- nzchar(combined)
  if (!any(ok)) {
    return(data.table(oos_family = oos_family, matched_exclusion_term = matched_term))
  }

  for (fam in BC_SCREENING_CONFIG$out_of_scope_families) {
    rem <- ok & is.na(oos_family)
    if (!any(rem)) break
    pat <- paste0("(?i)(?<![[:alnum:]_])(?:", fam$pattern, ")(?![[:alnum:]_])")
    hit <- stri_extract_first_regex(combined[rem], pat)
    idx <- which(rem)[!is.na(hit)]
    if (length(idx) > 0L) {
      oos_family[idx] <- fam$label
      matched_term[idx] <- hit[!is.na(hit)]
    }
  }

  data.table(oos_family = oos_family, matched_exclusion_term = matched_term)
}

#' Crawl BC Laws CiviX consolidated statreg catalog via Python urllib (with cache)
crawl_bc_civix_catalog <- function(cache_path = here("data", "raw_xml", "bc_catalog_cache.rds"),
                                   refresh = FALSE) {
  if (file.exists(cache_path) && !isTRUE(refresh)) {
    cached <- readRDS(cache_path)
    if (!is.null(cached$catalog_dt) && nrow(cached$catalog_dt) > 0L) {
      cat(sprintf("Using cached BC Laws CiviX catalog (%d statutes, crawled %s)...\n",
                  nrow(cached$catalog_dt), cached$crawl_date %||% "unknown"))
      return(cached)
    }
  }

  cat("Crawling BC Laws CiviX catalog (/civix/content/complete/statreg/)...\n")
  out_json <- tempfile(fileext = ".json")
  py_script <- tempfile(fileext = ".py")
  on.exit({
    if (file.exists(out_json)) unlink(out_json)
    if (file.exists(py_script)) unlink(py_script)
  }, add = TRUE)

  py_code <- c(
    "import concurrent.futures, json, re, sys, time, urllib.request, xml.etree.ElementTree as ET",
    "BASE = 'https://www.bclaws.gov.bc.ca/civix/content/complete/statreg/'",
    "HEADERS = {'User-Agent': 'LAPSE-Research-Pipeline/1.0 (DFO Pacific Science)'}",
    "SKIP_DIR_TITLES = re.compile(r'^(Tables? of Legislative Changes|Historical Table|Act Point in Time|Regulations Point in Time|Point in Time|Table of Contents)$', re.I)",
    "SKIP_DOC_TITLES = re.compile(r'^(Table of Legislative Changes|Historical Table)', re.I)",
    "REP_PAT = re.compile(r'(?:rep(?:$|_)|\\bRepealed\\b)', re.I)",
    "",
    "def fetch_xml(url, retries=3):",
    "    for attempt in range(retries):",
    "        try:",
    "            req = urllib.request.Request(url, headers=HEADERS)",
    "            data = urllib.request.urlopen(req, timeout=25).read()",
    "            return ET.fromstring(data)",
    "        except Exception:",
    "            if attempt == retries - 1: raise",
    "            time.sleep(0.5 * (attempt + 1))",
    "",
    "def clean_act_title(t):",
    "    return re.sub(r'\\s*\\[R?SBC[^\\]]*\\]\\s*c\\.\\s*[A-Za-z0-9.-]+\\s*$', '', t or '').strip()",
    "",
    "def clean_reg_title(t):",
    "    return re.sub(r'\\s*-\\s*\\d+/\\d+(?:\\s*\\(.*?\\))?\\s*$', '', t or '').strip()",
    "",
    "def parse_entries(root):",
    "    dirs, docs = [], []",
    "    for ch in root:",
    "        did = ch.findtext('CIVIX_DOCUMENT_ID') or ''",
    "        title = (ch.findtext('CIVIX_DOCUMENT_TITLE') or '').strip()",
    "        ext = (ch.findtext('CIVIX_DOCUMENT_EXT') or '').strip().lower()",
    "        dtype = (ch.findtext('CIVIX_DOCUMENT_TYPE') or ch.tag).strip().lower()",
    "        if ch.tag == 'dir' or dtype == 'dir':",
    "            dirs.append((did, title))",
    "        elif ch.tag == 'document' or dtype == 'document':",
    "            docs.append((did, title, ext))",
    "    return dirs, docs",
    "",
    "root = fetch_xml(BASE)",
    "letter_dirs, _ = parse_entries(root)",
    "act_jobs = []",
    "direct_rows = []",
    "for lid, _ in letter_dirs:",
    "    lroot = fetch_xml(f'{BASE}{lid}/')",
    "    ldirs, ldocs = parse_entries(lroot)",
    "    for did, title in ldirs:",
    "        act_jobs.append((lid, did, title))",
    "    for doc_id, title, ext in ldocs:",
    "        if ext == 'xml' and not SKIP_DOC_TITLES.search(title):",
    "            direct_rows.append({",
    "                'civix_id': doc_id,",
    "                'act_dir_id': doc_id,",
    "                'letter_id': lid,",
    "                'legislation_type': 'Act',",
    "                'raw_title': title,",
    "                'legislation_name': clean_act_title(title) or title,",
    "                'parent_act_civix_id': '',",
    "                'parent_act_name': '',",
    "                'is_multipart': False,",
    "                'is_repealed_catalog': bool(REP_PAT.search(doc_id) or REP_PAT.search(title)),",
    "                'source_locator': f'document/id/complete/statreg/{doc_id}/xml',",
    "                'url': f'https://www.bclaws.gov.bc.ca/civix/document/id/complete/statreg/{doc_id}'",
    "            })",
    "",
    "def crawl_act(job):",
    "    lid, aid, raw_act_title = job",
    "    rows = []",
    "    act_name = clean_act_title(raw_act_title) or raw_act_title",
    "    act_rep = bool(re.search(r'rep(?:$|_)', aid, re.I) or re.search(r'\\bRepealed\\b', raw_act_title, re.I))",
    "    aroot = fetch_xml(f'{BASE}{lid}/{aid}/')",
    "    adirs, adocs = parse_entries(aroot)",
    "    act_xml_docs = [(d, t) for d, t, e in adocs if e == 'xml' and not SKIP_DOC_TITLES.search(t)]",
    "    act_sub = [d for d, t in adirs if t.lower() == 'act']",
    "    if act_xml_docs:",
    "        did, dtitle = act_xml_docs[0]",
    "        rows.append({",
    "            'civix_id': did,",
    "            'act_dir_id': aid,",
    "            'letter_id': lid,",
    "            'legislation_type': 'Act',",
    "            'raw_title': raw_act_title,",
    "            'legislation_name': act_name,",
    "            'parent_act_civix_id': '',",
    "            'parent_act_name': '',",
    "            'is_multipart': False,",
    "            'is_repealed_catalog': act_rep or bool(re.search(r'\\bRepealed\\b', dtitle, re.I)),",
    "            'source_locator': f'document/id/complete/statreg/{did}/xml',",
    "            'url': f'https://www.bclaws.gov.bc.ca/civix/document/id/complete/statreg/{did}'",
    "        })",
    "    elif act_sub:",
    "        sub_id = act_sub[0]",
    "        rows.append({",
    "            'civix_id': sub_id,",
    "            'act_dir_id': aid,",
    "            'letter_id': lid,",
    "            'legislation_type': 'Act',",
    "            'raw_title': raw_act_title,",
    "            'legislation_name': act_name,",
    "            'parent_act_civix_id': '',",
    "            'parent_act_name': '',",
    "            'is_multipart': True,",
    "            'is_repealed_catalog': act_rep,",
    "            'source_locator': f'content/complete/statreg/{lid}/{aid}/{sub_id}',",
    "            'url': f'https://www.bclaws.gov.bc.ca/civix/content/complete/statreg/{lid}/{aid}/{sub_id}'",
    "        })",
    "    else:",
    "        # Some folders only contain repealed metadata/TLC",
    "        rows.append({",
    "            'civix_id': aid,",
    "            'act_dir_id': aid,",
    "            'letter_id': lid,",
    "            'legislation_type': 'Act',",
    "            'raw_title': raw_act_title,",
    "            'legislation_name': act_name,",
    "            'parent_act_civix_id': '',",
    "            'parent_act_name': '',",
    "            'is_multipart': False,",
    "            'is_repealed_catalog': True,",
    "            'source_locator': '',",
    "            'url': f'https://www.bclaws.gov.bc.ca/civix/content/complete/statreg/{lid}/{aid}'",
    "        })",
    "    reg_dirs = [d for d, t in adirs if t.lower() == 'regulations']",
    "    for reg_dir_id in reg_dirs:",
    "        rroot = fetch_xml(f'{BASE}{lid}/{aid}/{reg_dir_id}/')",
    "        rdirs, rdocs = parse_entries(rroot)",
    "        for rdid, rtitle, rext in rdocs:",
    "            if rext == 'xml' and not SKIP_DOC_TITLES.search(rtitle):",
    "                rname = clean_reg_title(rtitle) or rtitle",
    "                rrep = act_rep or bool(re.search(r'rep(?:$|_)', rdid, re.I) or re.search(r'\\bRepealed\\b', rtitle, re.I))",
    "                rows.append({",
    "                    'civix_id': rdid,",
    "                    'act_dir_id': aid,",
    "                    'letter_id': lid,",
    "                    'legislation_type': 'Regulations',",
    "                    'raw_title': rtitle,",
    "                    'legislation_name': rname,",
    "                    'parent_act_civix_id': aid,",
    "                    'parent_act_name': act_name,",
    "                    'is_multipart': False,",
    "                    'is_repealed_catalog': rrep,",
    "                    'source_locator': f'document/id/complete/statreg/{rdid}/xml',",
    "                    'url': f'https://www.bclaws.gov.bc.ca/civix/document/id/complete/statreg/{rdid}'",
    "                })",
    "        for rsub_id, rtitle in rdirs:",
    "            if not SKIP_DIR_TITLES.search(rtitle):",
    "                rname = clean_reg_title(rtitle) or rtitle",
    "                rrep = act_rep or bool(re.search(r'rep(?:$|_)', rsub_id, re.I) or re.search(r'\\bRepealed\\b', rtitle, re.I))",
    "                rows.append({",
    "                    'civix_id': rsub_id,",
    "                    'act_dir_id': aid,",
    "                    'letter_id': lid,",
    "                    'legislation_type': 'Regulations',",
    "                    'raw_title': rtitle,",
    "                    'legislation_name': rname,",
    "                    'parent_act_civix_id': aid,",
    "                    'parent_act_name': act_name,",
    "                    'is_multipart': True,",
    "                    'is_repealed_catalog': rrep,",
    "                    'source_locator': f'content/complete/statreg/{lid}/{aid}/{reg_dir_id}/{rsub_id}',",
    "                    'url': f'https://www.bclaws.gov.bc.ca/civix/content/complete/statreg/{lid}/{aid}/{reg_dir_id}/{rsub_id}'",
    "                })",
    "    return rows",
    "",
    "all_rows = list(direct_rows)",
    "with concurrent.futures.ThreadPoolExecutor(max_workers=6) as ex:",
    "    for batch in ex.map(crawl_act, act_jobs):",
    "        all_rows.extend(batch)",
    "with open(sys.argv[1], 'w', encoding='utf-8') as f:",
    "    json.dump(all_rows, f, ensure_ascii=False)"
  )
  writeLines(py_code, py_script)
  rc <- system2("python", c(shQuote(py_script), shQuote(out_json)))
  if (rc != 0) stop("BC Laws CiviX catalog crawl failed with exit code ", rc)

  catalog_dt <- as.data.table(jsonlite::fromJSON(out_json))
  catalog_dt[, parent_act_civix_id := fifelse(is.na(parent_act_civix_id), "", parent_act_civix_id)]
  catalog_dt[, parent_act_name := fifelse(is.na(parent_act_name), "", parent_act_name)]
  catalog_dt[, source_locator := fifelse(is.na(source_locator), "", source_locator)]

  # Resolve exact parent Act civix_id for Regulations to match their parent Act row
  act_lookup <- unique(catalog_dt[legislation_type == "Act", .(act_dir_id, parent_civix = civix_id)])
  act_lookup <- act_lookup[!duplicated(act_dir_id)]
  catalog_dt <- merge(catalog_dt, act_lookup, by = "act_dir_id", all.x = TRUE)
  catalog_dt[legislation_type == "Regulations" & !is.na(parent_civix), parent_act_civix_id := parent_civix]
  catalog_dt[, parent_civix := NULL]

  res <- list(
    crawl_date = format(Sys.time(), "%Y-%m-%d %H:%M UTC", tz = "UTC"),
    catalog_dt = catalog_dt
  )
  dir.create(dirname(cache_path), recursive = TRUE, showWarnings = FALSE)
  saveRDS(res, cache_path)
  cat(sprintf("Cached %d BC Laws CiviX catalog entries (%d Acts, %d Regulations).\n",
              nrow(catalog_dt),
              sum(catalog_dt$legislation_type == "Act"),
              sum(catalog_dt$legislation_type == "Regulations")))
  res
}

#' Extract clean operative text and XML repealed flag from one or more BC XML files
extract_bc_screen_text <- function(xml_paths) {
  if (length(xml_paths) == 0L || !any(file.exists(xml_paths))) {
    return(list(is_repealed_xml = FALSE, last_amended_date = NA_character_, operative_text = ""))
  }
  xml_paths <- xml_paths[file.exists(xml_paths)]
  is_rep_xml <- FALSE
  dates <- character()
  text_parts <- character()

  for (p in xml_paths) {
    doc <- tryCatch(read_xml(p), error = function(e) NULL)
    if (is.null(doc)) next

    if (!inherits(xml_find_first(doc, "/*/*[local-name()='repealed']"), "xml_missing")) {
      is_rep_xml <- TRUE
    }

    ams_node <- xml_find_first(doc, "/*/*[local-name()='amsincluded']")
    if (!inherits(ams_node, "xml_missing")) {
      ams_txt <- clean_legislative_text(xml_text(ams_node))
      m <- str_match(ams_txt, "(?i)last amended\\s+([A-Za-z]+\\s+\\d{1,2},\\s+\\d{4})")
      if (!is.na(m[1, 2])) {
        parsed <- suppressWarnings(as.Date(m[1, 2], format = "%B %d, %Y"))
        if (!is.na(parsed)) dates <- c(dates, format(parsed, "%Y-%m-%d"))
      }
    }
    eff_attrs <- xml_attr(xml_find_all(doc, "/*/*[local-name()='amend']"), "effective")
    eff_attrs <- eff_attrs[!is.na(eff_attrs) & grepl("^\\d{4}-\\d{2}-\\d{2}$", eff_attrs)]
    if (length(eff_attrs) > 0L) dates <- c(dates, eff_attrs)

    content_nodes <- xml_find_all(doc, "/*/*[local-name()='content' or local-name()='schedule']")
    if (length(content_nodes) > 0L) {
      # Join individual text nodes with spaces so adjacent table cells never concatenate
      txt <- clean_legislative_text(paste(xml_text(xml_find_all(content_nodes, ".//text()")), collapse = " "))
    } else {
      txt <- clean_legislative_text(paste(xml_text(xml_find_all(xml_root(doc), ".//text()")), collapse = " "))
    }
    if (nzchar(txt)) text_parts <- c(text_parts, txt)
  }

  op_txt <- clean_legislative_text(paste(text_parts, collapse = " "))
  if (!is_rep_xml && nchar(op_txt) < 400L && grepl("^\\s*\\[\\s*Repealed\\b", op_txt, ignore.case = TRUE)) {
    is_rep_xml <- TRUE
  }
  if (is_rep_xml) op_txt <- ""

  list(
    is_repealed_xml = is_rep_xml,
    last_amended_date = if (length(dates) > 0L) max(dates) else NA_character_,
    operative_text = op_txt
  )
}

#' Download and parse operative text for BC statutes surviving Stages 1-2 (with cache)
fetch_and_extract_bc_texts <- function(surviving_dt,
                                       prov_dir = here("data", "raw_xml", "provincial"),
                                       screen_xml_dir = here("data", "raw_xml", "bc_screen_xml"),
                                       cache_path = here("data", "raw_xml", "bc_screen_cache.rds"),
                                       refresh = FALSE) {
  cache_dt <- if (file.exists(cache_path) && !isTRUE(refresh)) {
    readRDS(cache_path)
  } else {
    data.table(source_locator = character(), is_repealed_xml = logical(),
               last_amended_date = character(), operative_text = character(), xml_source = character())
  }

  # 1. Check which surviving rows already have XML cached in bc_screen_cache.rds or provincial/
  surv <- copy(surviving_dt)
  surv[, xml_paths := vector("list", .N)]
  surv[, xml_source := NA_character_]

  for (i in seq_len(nrow(surv))) {
    loc <- surv$source_locator[i]
    if (!nzchar(loc)) next
    # Check manifest provincial/ cache first (never use act_dir_id for Regulations!)
    mid <- surv$manifest_instrument_id[i]
    cand_ids <- if (surv$legislation_type[i] == "Act") {
      unique(na.omit(c(mid, surv$civix_id[i], surv$act_dir_id[i])))
    } else {
      unique(na.omit(c(mid, surv$civix_id[i])))
    }
    cid <- cand_ids[nzchar(cand_ids)]
    found_paths <- character()
    src_lbl <- NA_character_

    for (id_try in cid) {
      f1 <- file.path(prov_dir, paste0(id_try, ".xml"))
      d1 <- file.path(prov_dir, id_try)
      if (file.exists(f1) && file.info(f1)$size > 100) {
        found_paths <- f1; src_lbl <- "provincial_cache"; break
      }
      if (dir.exists(d1)) {
        parts <- sort(list.files(d1, pattern = "\\.xml$", full.names = TRUE))
        if (length(parts) > 0L) {
          found_paths <- parts; src_lbl <- "provincial_cache"; break
        }
      }
    }

    if (length(found_paths) == 0L) {
      # Check bc_screen_xml cache on disk
      cid2 <- surv$civix_id[i]
      f2 <- file.path(screen_xml_dir, paste0(cid2, ".xml"))
      d2 <- file.path(screen_xml_dir, cid2)
      if (!isTRUE(refresh) && file.exists(f2) && file.info(f2)$size > 100) {
        found_paths <- f2; src_lbl <- "bc_screen_download"
      } else if (!isTRUE(refresh) && dir.exists(d2)) {
        parts <- sort(list.files(d2, pattern = "\\.xml$", full.names = TRUE))
        if (length(parts) > 0L) {
          found_paths <- parts; src_lbl <- "bc_screen_download"
        }
      }
    }

    if (length(found_paths) > 0L) {
      surv$xml_paths[[i]] <- found_paths
      surv$xml_source[i] <- src_lbl
    }
  }

  # Match already-cached operative text in bc_screen_cache.rds
  cached_locs <- cache_dt$source_locator
  need_dl_idx <- which(
    nzchar(surv$source_locator) &
      lengths(surv$xml_paths) == 0L &
      !(surv$source_locator %in% cached_locs)
  )

  if (length(need_dl_idx) > 0L) {
    cat(sprintf("Downloading %d surviving BC XML instruments to %s (polite 4-worker pool)...\n",
                length(need_dl_idx), screen_xml_dir))
    dir.create(screen_xml_dir, recursive = TRUE, showWarnings = FALSE)
    jobs_json <- tempfile(fileext = ".json")
    py_dl <- tempfile(fileext = ".py")
    on.exit({
      if (file.exists(jobs_json)) unlink(jobs_json)
      if (file.exists(py_dl)) unlink(py_dl)
    }, add = TRUE)

    jobs <- surv[need_dl_idx, .(civix_id, is_multipart, source_locator)]
    writeLines(jsonlite::toJSON(jobs, auto_unbox = TRUE), jobs_json)

    py_code <- c(
      "import concurrent.futures, json, os, sys, time, urllib.request, xml.etree.ElementTree as ET",
      "BASE = 'https://www.bclaws.gov.bc.ca/civix/'",
      "HEADERS = {'User-Agent': 'LAPSE-Research-Pipeline/1.0 (DFO Pacific Science)'}",
      "out_dir = sys.argv[2]",
      "with open(sys.argv[1], 'r', encoding='utf-8') as f: jobs = json.load(f)",
      "",
      "def fetch_bytes(url, retries=3):",
      "    for attempt in range(retries):",
      "        try:",
      "            req = urllib.request.Request(url, headers=HEADERS)",
      "            return urllib.request.urlopen(req, timeout=30).read()",
      "        except Exception:",
      "            if attempt == retries - 1: raise",
      "            time.sleep(0.5 * (attempt + 1))",
      "",
      "def download_one(job):",
      "    cid = job['civix_id']",
      "    loc = job['source_locator'].rstrip('/')",
      "    if not job['is_multipart']:",
      "        dest = os.path.join(out_dir, f'{cid}.xml')",
      "        if not os.path.exists(dest) or os.path.getsize(dest) < 100:",
      "            data = fetch_bytes(BASE + loc)",
      "            if b'<html' in data[:300].lower():",
      "                return (cid, 'html_toc')",
      "            with open(dest, 'wb') as out: out.write(data)",
      "        return (cid, 'ok')",
      "    else:",
      "        sdir = os.path.join(out_dir, cid)",
      "        os.makedirs(sdir, exist_ok=True)",
      "        idx_root = ET.fromstring(fetch_bytes(BASE + loc + '/'))",
      "        parts = []",
      "        for d in idx_root.findall('.//document'):",
      "            did = d.findtext('CIVIX_DOCUMENT_ID') or ''",
      "            ext = (d.findtext('CIVIX_DOCUMENT_EXT') or '').lower()",
      "            dtype = (d.findtext('CIVIX_DOCUMENT_TYPE') or '').lower()",
      "            ord_s = d.findtext('CIVIX_DOCUMENT_ORDER') or '0'",
      "            if dtype == 'document' and ext == 'xml' and did:",
      "                parts.append((int(ord_s) if ord_s.isdigit() else 0, did))",
      "        parts.sort()",
      "        for order_i, pid in parts:",
      "            dest = os.path.join(sdir, f'{order_i:03d}_{pid}.xml')",
      "            if not os.path.exists(dest) or os.path.getsize(dest) < 100:",
      "                data = fetch_bytes(f'{BASE}document/id/complete/statreg/{pid}/xml')",
      "                with open(dest, 'wb') as out: out.write(data)",
      "        return (cid, f'ok_multi:{len(parts)}')",
      "",
      "with concurrent.futures.ThreadPoolExecutor(max_workers=4) as ex:",
      "    for i, res in enumerate(ex.map(download_one, jobs), 1):",
      "        if i % 100 == 0 or i == len(jobs):",
      "            print(f'  Downloaded {i}/{len(jobs)} BC XML instruments', flush=True)"
    )
    writeLines(py_code, py_dl)
    rc <- system2("python", c(shQuote(py_dl), shQuote(jobs_json), shQuote(screen_xml_dir)))
    if (rc != 0) warning("Some BC XML downloads returned non-zero status: ", rc)

    # Re-populate disk paths for newly downloaded items
    for (i in need_dl_idx) {
      cid2 <- surv$civix_id[i]
      f2 <- file.path(screen_xml_dir, paste0(cid2, ".xml"))
      d2 <- file.path(screen_xml_dir, cid2)
      if (file.exists(f2) && file.info(f2)$size > 100) {
        surv$xml_paths[[i]] <- f2; surv$xml_source[i] <- "bc_screen_download"
      } else if (dir.exists(d2)) {
        parts <- sort(list.files(d2, pattern = "\\.xml$", full.names = TRUE))
        if (length(parts) > 0L) {
          surv$xml_paths[[i]] <- parts; surv$xml_source[i] <- "bc_screen_download"
        }
      }
    }
  }

  # Extract operative text for any rows not yet in bc_screen_cache.rds
  out <- data.table(
    source_locator = surv$source_locator,
    is_repealed_xml = FALSE,
    last_amended_date = NA_character_,
    operative_text = "",
    xml_source = fifelse(is.na(surv$xml_source), "missing", surv$xml_source)
  )

  # Fill from cache first where available
  if (nrow(cache_dt) > 0L && !isTRUE(refresh)) {
    m_idx <- match(out$source_locator, cache_dt$source_locator)
    hit <- which(!is.na(m_idx))
    if (length(hit) > 0L) {
      out$is_repealed_xml[hit] <- cache_dt$is_repealed_xml[m_idx[hit]]
      out$last_amended_date[hit] <- cache_dt$last_amended_date[m_idx[hit]]
      out$operative_text[hit] <- cache_dt$operative_text[m_idx[hit]]
      out$xml_source[hit] <- cache_dt$xml_source[m_idx[hit]]
    }
  }

  need_parse <- which(lengths(surv$xml_paths) > 0L & (!nzchar(out$operative_text) & !out$is_repealed_xml))
  if (length(need_parse) > 0L) {
    cat(sprintf("Extracting operative text from %d BC XML instruments...\n", length(need_parse)))
    for (k in seq_along(need_parse)) {
      idx <- need_parse[k]
      ext <- extract_bc_screen_text(surv$xml_paths[[idx]])
      out$is_repealed_xml[idx] <- ext$is_repealed_xml
      out$last_amended_date[idx] <- ext$last_amended_date
      out$operative_text[idx] <- ext$operative_text
      if (!is.na(surv$xml_source[idx])) out$xml_source[idx] <- surv$xml_source[idx]
    }
    # Update bc_screen_cache.rds
    new_cache <- rbindlist(list(cache_dt, out[xml_source != "missing"]), use.names = TRUE, fill = TRUE)
    new_cache <- new_cache[!duplicated(source_locator, fromLast = TRUE)]
    saveRDS(new_cache, cache_path)
  }

  out
}

#' Build appendix_bc_screening_summary.csv from classified BC screening table
build_bc_screening_summary <- function(screen_dt) {
  th <- BC_SCREENING_CONFIG$thresholds

  stage_order_map <- data.table(
    screening_stage = c(
      "Stage 1 - Statutory Status",
      "Stage 2 - Provincial Statutory Family",
      "Stage 3 - Keyword & Density Screen",
      "Stage 3 - Keyword & Density Screen",
      "Stage 3 - Keyword & Density Screen",
      "Stage 3 - Keyword & Density Screen",
      "Stage 3 - Keyword & Density Screen",
      "Stage 3 - Keyword & Density Screen"
    ),
    screening_decision = c(
      "Excluded - Repealed",
      "Excluded - Out-of-Scope Domain",
      "Excluded - No Keyword Match",
      "Excluded - Below Keyword Threshold",
      "Excluded - Low Keyword Density",
      "Retained - Tier 1 (Salmon/Fish or Core Enabling Act)",
      "Retained - Tier 2 (Multi-Domain Habitat)",
      "Retained - Tier 2 (Companion Enabling Act)"
    ),
    stage_order = c(1L, 2L, 3L, 4L, 5L, 6L, 7L, 8L)
  )

  rule_lookup <- function(decision, ex_cat) {
    if (decision == "Excluded - Repealed") {
      return("Repealed/spent status in BC Laws CiviX catalog (*rep ID or [Repealed] marker)")
    }
    if (decision == "Excluded - Out-of-Scope Domain") {
      idx <- which(vapply(BC_SCREENING_CONFIG$out_of_scope_families, function(f) identical(f$label, ex_cat), logical(1)))
      if (length(idx) == 1L) return(BC_SCREENING_CONFIG$out_of_scope_families[[idx]]$description)
      return("Matched out-of-scope provincial statutory family")
    }
    if (decision == "Retained - Tier 1 (Salmon/Fish or Core Enabling Act)") {
      return(sprintf(
        "Salmon hits > 0 (after toponym scrub), OR >= %d unique fish keywords with density >= %.0f/10k words, OR under included BC parent Act with fish hits > 0 or >= %d unique habitat keywords & density >= %.0f/10k words",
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
      return("BC Act surviving Stages 1-2 that serves as the parent Act for a Retained candidate Regulation")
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
    xml_downloaded = all(xml_downloaded),
    n_statutes = .N,
    pct_of_corpus = round(100 * .N / nrow(screen_dt), 2),
    n_already_in_manifest = sum(manifest_status == "included"),
    n_manifest_excluded = sum(manifest_status == "excluded"),
    n_new_candidates = sum(manifest_status == "new_candidate")
  ), by = .(screening_stage, screening_decision, exclusion_category)]

  agg <- merge(agg, stage_order_map, by = c("screening_stage", "screening_decision"), all.x = TRUE)
  agg[, rule_description := mapply(rule_lookup, screening_decision, exclusion_category, USE.NAMES = FALSE)]
  setorder(agg, stage_order, -n_statutes, exclusion_category)
  agg[, .(stage_order, screening_stage, screening_decision, exclusion_category, xml_downloaded,
          n_statutes, pct_of_corpus, n_already_in_manifest, n_manifest_excluded,
          n_new_candidates, rule_description)]
}

#' Generate appendix_bc_screening_rules.md directly from BC_SCREENING_CONFIG and screening output
write_bc_screening_rules_doc <- function(doc_path, screen_dt, summary_dt, skipped_dt, crawl_date) {
  th <- BC_SCREENING_CONFIG$thresholds
  n_total <- nrow(screen_dt)
  n_acts <- sum(screen_dt$legislation_type == "Act")
  n_regs <- sum(screen_dt$legislation_type == "Regulations")
  n_stage1 <- sum(screen_dt$screening_stage == "Stage 1 - Statutory Status")
  n_stage2 <- sum(screen_dt$screening_stage == "Stage 2 - Provincial Statutory Family")
  n_stage3_in <- sum(screen_dt$screening_stage == "Stage 3 - Keyword & Density Screen")
  n_retained <- sum(grepl("^Retained - Tier", screen_dt$screening_decision))
  n_new_t1 <- sum(screen_dt$manifest_status == "new_candidate" & screen_dt$screening_decision == "Retained - Tier 1 (Salmon/Fish or Core Enabling Act)")
  n_new_t2h <- sum(screen_dt$manifest_status == "new_candidate" & screen_dt$screening_decision == "Retained - Tier 2 (Multi-Domain Habitat)")
  n_new_t2c <- sum(screen_dt$manifest_status == "new_candidate" & screen_dt$screening_decision == "Retained - Tier 2 (Companion Enabling Act)")
  n_new_total <- n_new_t1 + n_new_t2h + n_new_t2c

  inc_dt <- screen_dt[manifest_status == "included"]
  inc_stage12_excl <- inc_dt[screening_stage != "Stage 3 - Keyword & Density Screen"]
  inc_summary <- inc_dt[, .(n_included = .N, statutes = paste(manifest_instrument_id, collapse = ", ")),
                        by = .(screening_stage, screening_decision)]

  lines <- c(
    "# BC Legislation Screening Rules and PRISMA-Style Corpus Funnel",
    "",
    sprintf("- **Generated:** %s", format(Sys.time(), "%Y-%m-%d %H:%M UTC", tz = "UTC")),
    sprintf("- **Source Corpus:** BC Laws CiviX consolidated `statreg` catalog (`https://www.bclaws.gov.bc.ca/civix/content/complete/statreg/`, crawled %s)", crawl_date %||% "unknown"),
    sprintf("- **Total Consolidated BC Statutes Enumerated:** %d (%d Acts, %d Regulations)", n_total, n_acts, n_regs),
    sprintf("- **Manifest Reference:** `data/statute_manifest.csv` (%d currently included BC statutes matched in CiviX catalog)", nrow(inc_dt)),
    "",
    "---",
    "",
    "## 1. Strategy 1 Workflow & Pre-Scoring Normalization",
    "",
    "1. **Full Catalog Enumeration First:** All 26 letter folders (`A`–`Z`), Act folders, and `Regulations` subfolders in BC Laws `statreg` were enumerated to establish a complete provincial denominator and link every Regulation to its parent Act.",
    "2. **Pre-Download Exclusion Audit (`appendix_bc_screening_skipped.csv`):** Stages 1–2 run on catalog titles and parent-Act links *before* bulk XML download, recording every skipped statute alongside the exact family label and matched exclusion term (`matched_exclusion_term`).",
    "3. **Operative Text Extraction (`n_words` & Density):** For all Stage 3 survivors, consolidated XML `<content>` and `<schedule>` nodes are normalized using the exact same word counter, salmon toponym scrub list, and `relevance_hit_density` formula (hits per 10,000 words) as `00a_screen_federal_statutes.R`.",
    "",
    "---",
    "",
    "## 2. Three-Stage Mutually Exclusive Screening Funnel",
    "",
    sprintf("All **%d** BC statutes pass sequentially through Stages 1–2; **%d** statutes surviving Stages 1–2 enter Stage 3 XML download and keyword/density scoring, retaining **%d** statutes (**%d new candidates** outside the current manifest):", n_total, n_stage3_in, n_retained, n_new_total),
    "",
    sprintf("- **Stage 1 — Statutory Status (`%d` excluded):** Exclude repealed or spent Acts/Regulations identified in the CiviX catalog (`*rep` folder/document IDs or `[Repealed]` markers) or repealed XML nodes (`Excluded - Repealed`).", n_stage1),
    sprintf("- **Stage 2 — Out-of-Scope Provincial Statutory Family (`%d` excluded):** Exclude statutes matching seven explicitly defined non-salmon/non-habitat provincial domains (checked against both statute title and parent Act name):", n_stage2)
  )

  for (fam in BC_SCREENING_CONFIG$out_of_scope_families) {
    lines <- c(lines, sprintf("  - **%s:** %s", fam$label, fam$description))
  }

  lines <- c(
    lines,
    sprintf("- **Stage 3 — Keyword & Hit-Density Retention (`%d` retained; `%d` excluded):**", n_retained, n_stage3_in - n_retained),
    sprintf("  - **Retained - Tier 1 (Salmon/Fish or Core Enabling Act):** `n_salmon_hits > 0` (toponym-scrubbed), OR (`n_fish_unique_kw >= %d` AND `relevance_hit_density >= %.1f`), OR (`enabling_act_in_manifest == TRUE` AND [`n_fish_hits > 0` OR (`n_habitat_unique_kw >= %d` AND `relevance_hit_density >= %.1f`)]).",
            th$tier1_fish_unique_kw, th$tier1_fish_min_density,
            th$tier1_enabling_habitat_unique_kw, th$tier1_enabling_habitat_min_density),
    sprintf("  - **Retained - Tier 2 (Multi-Domain Habitat):** Not Tier 1, AND `n_habitat_unique_kw >= %d` AND `n_domains_matched >= %d` AND `relevance_hit_density >= %.1f`.",
            th$tier2_habitat_unique_kw, th$tier2_domains_matched, th$tier2_min_density),
    "  - **Retained - Tier 2 (Companion Enabling Act):** Any BC Act surviving Stages 1–2 not already retained in Stage 3 when at least one of its subsidiary Regulations was retained in Tier 1 or Tier 2.",
    "",
    "---",
    "",
    "## 3. Screening Funnel Counts (`appendix_bc_screening_summary.csv`)",
    "",
    "| Stage | Decision | Category / Family | XML Downloaded | Statutes | % Corpus | In Manifest | Excluded in Manifest | New Candidates |",
    "| :--- | :--- | :--- | :---: | ---: | ---: | ---: | ---: | ---: |"
  )

  for (i in seq_len(nrow(summary_dt))) {
    r <- summary_dt[i]
    cat_txt <- if (nzchar(r$exclusion_category)) r$exclusion_category else "—"
    dl_txt <- if (isTRUE(r$xml_downloaded)) "Yes" else "No"
    lines <- c(lines, sprintf(
      "| %s | %s | %s | %s | %d | %.2f%% | %d | %d | %d |",
      r$screening_stage, r$screening_decision, cat_txt, dl_txt,
      r$n_statutes, r$pct_of_corpus, r$n_already_in_manifest,
      r$n_manifest_excluded, r$n_new_candidates
    ))
  }
  lines <- c(lines, sprintf("| **Total** | | | | **%d** | **100.00%%** | **%d** | **%d** | **%d** |",
                            sum(summary_dt$n_statutes),
                            sum(summary_dt$n_already_in_manifest),
                            sum(summary_dt$n_manifest_excluded),
                            sum(summary_dt$n_new_candidates)))

  lines <- c(
    lines,
    "",
    "---",
    "",
    "## 4. Validation Against Currently Included BC Statutes",
    "",
    sprintf("- **False exclusions in Stages 1–2 among matched included BC statutes:** **%d**", nrow(inc_stage12_excl)),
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
    "---",
    "",
    "## 5. Audit & Candidate Review Files",
    "",
    sprintf("- **Skipped-statutes audit (`%d` rows):** `output/appendix_bc_screening_skipped.csv` lists every statute excluded in Stages 1–2 (repealed or out-of-scope provincial family) with its parent Act, `exclusion_category`, exact `matched_exclusion_term`, and BC Laws URL.", nrow(skipped_dt)),
    sprintf("- **New candidates for expert review (`%d` rows):** `output/bc_screening_new_candidates.csv` (%d Tier 1, %d Tier 2 Multi-Domain Habitat, %d Tier 2 Companion Enabling Acts) with blank `review_decision` and `review_notes` columns.", n_new_total, n_new_t1, n_new_t2h, n_new_t2c),
    "- **Appendix disposition table:** `output/appendix_bc_screening_disposition.csv` (all BC manifest statutes, retained candidates, and Stage 3 low-density borderline statutes).",
    "- **Full catalog master audit table:** `output/bc_screening_full.csv` (local/gitignored)."
  )

  writeLines(lines, doc_path, useBytes = FALSE)
}

run_bc_screening <- function(manifest_path = here("data", "statute_manifest.csv"),
                             output_dir = here("output"),
                             refresh_catalog = FALSE,
                             refresh_xml = FALSE) {
  t0 <- Sys.time()
  kw <- load_and_validate_keywords()
  manifest <- fread(manifest_path, colClasses = "character", encoding = "UTF-8")
  bc_manifest <- manifest[source_format == "bc_civix_xml"]

  # 1. Crawl/load full BC Laws catalog
  cat_res <- crawl_bc_civix_catalog(refresh = refresh_catalog)
  cat_dt <- copy(cat_res$catalog_dt)

  # Ensure unique source_locator per catalog row (in rare edge cases)
  cat_dt[, row_key := fifelse(nzchar(source_locator), source_locator, paste0(act_dir_id, "::", civix_id))]
  cat_dt <- cat_dt[!duplicated(row_key)]
  cat_dt[, row_key := NULL]

  # 2. Match catalog rows to statute_manifest.csv (3-tier: exact source_locator, civix_id/act_dir_id, normalized title)
  cat_dt[, norm_name := norm_bc_title(legislation_name)]
  cat_dt[, norm_parent := norm_bc_title(parent_act_name)]
  bc_manifest[, norm_name := norm_bc_title(legislation_name)]

  cat_dt[, `:=`(
    manifest_instrument_id = NA_character_,
    manifest_status = "new_candidate",
    manifest_exclusion_reason = ""
  )]

  for (j in seq_len(nrow(bc_manifest))) {
    m_id <- bc_manifest$instrument_id[j]
    m_loc <- sub("/+$", "", bc_manifest$source_locator[j])
    m_name <- bc_manifest$norm_name[j]
    m_type <- fifelse(bc_manifest$legislation_type[j] == "Act", "Act", "Regulations")
    m_stat <- fifelse(bc_manifest$include[j] == "TRUE", "included", "excluded")
    m_excl <- bc_manifest$exclusion_reason[j]

    hits <- which(sub("/+$", "", cat_dt$source_locator) == m_loc)
    if (length(hits) == 0L) {
      hits <- which(cat_dt$civix_id == m_id | (cat_dt$legislation_type == "Act" & cat_dt$act_dir_id == m_id))
    }
    if (length(hits) == 0L) {
      hits <- which(cat_dt$norm_name == m_name & cat_dt$legislation_type == m_type)
    }
    if (length(hits) == 0L) {
      hits <- which(cat_dt$norm_name == m_name)
    }

    if (length(hits) >= 1L) {
      h <- hits[1L]
      cat_dt$manifest_instrument_id[h] <- m_id
      cat_dt$manifest_status[h] <- m_stat
      cat_dt$manifest_exclusion_reason[h] <- m_excl
    } else {
      warning(sprintf("BC manifest row not found in CiviX statreg catalog: %s (%s)", m_id, bc_manifest$legislation_name[j]))
    }
  }

  included_bc_acts <- bc_manifest[include == "TRUE" & legislation_type == "Act"]
  included_act_norms <- unique(included_bc_acts$norm_name)
  included_act_ids <- unique(c(
    included_bc_acts$instrument_id,
    na.omit(cat_dt[manifest_status == "included" & legislation_type == "Act"]$civix_id),
    na.omit(cat_dt[manifest_status == "included" & legislation_type == "Act"]$act_dir_id)
  ))
  cat_dt[, enabling_act_in_manifest := (
    legislation_type == "Regulations" &
      (norm_parent %in% included_act_norms | parent_act_civix_id %in% included_act_ids | act_dir_id %in% included_act_ids)
  )]

  # 3. Apply Pre-Download Stages 1 & 2
  oos_dt <- classify_bc_out_of_scope_family(cat_dt$legislation_name, cat_dt$parent_act_name)
  cat_dt[, `:=`(
    oos_family = oos_dt$oos_family,
    matched_exclusion_term = oos_dt$matched_exclusion_term
  )]

  cat_dt[, screening_stage := fcase(
    is_repealed_catalog == TRUE, "Stage 1 - Statutory Status",
    !is.na(oos_family), "Stage 2 - Provincial Statutory Family",
    default = "Stage 3 - Keyword & Density Screen"
  )]

  cat_dt[screening_stage == "Stage 1 - Statutory Status", `:=`(
    screening_decision = "Excluded - Repealed",
    exclusion_category = "Repealed in BC Laws catalog",
    matched_exclusion_term = fifelse(nzchar(matched_exclusion_term), matched_exclusion_term, "Repealed ID/title in BC Laws CiviX catalog")
  )]
  cat_dt[screening_stage == "Stage 2 - Provincial Statutory Family", `:=`(
    screening_decision = "Excluded - Out-of-Scope Domain",
    exclusion_category = oos_family
  )]

  # Safety check: assert ZERO included BC manifest statutes are excluded in Stages 1-2
  false_excl <- cat_dt[manifest_status == "included" & screening_stage != "Stage 3 - Keyword & Density Screen"]
  if (nrow(false_excl) > 0L) {
    print(false_excl[, .(manifest_instrument_id, legislation_name, screening_stage, exclusion_category, matched_exclusion_term)])
    stop("Stage 1-2 exclusion caught ", nrow(false_excl), " currently included BC statute(s)!")
  }

  # 4. Selectively download & parse XMLs ONLY for Stage 3 survivors
  surv_idx <- which(cat_dt$screening_stage == "Stage 3 - Keyword & Density Screen")
  cat(sprintf("Pre-download Stages 1-2 excluded %d/%d statutes; %d survivors proceeding to XML fetch & Stage 3...\n",
              nrow(cat_dt) - length(surv_idx), nrow(cat_dt), length(surv_idx)))

  ext_dt <- fetch_and_extract_bc_texts(cat_dt[surv_idx], refresh = refresh_xml)

  # Initialize score/text columns for full table
  cat_dt[, `:=`(
    xml_downloaded = FALSE,
    last_amended_date = NA_character_,
    n_words = 0L,
    n_salmon_hits = 0L,
    n_salmon_unique_kw = 0L,
    salmon_keywords = "",
    n_fish_hits = 0L,
    n_fish_unique_kw = 0L,
    n_habitat_hits = 0L,
    n_habitat_unique_kw = 0L,
    n_governance_hits = 0L,
    n_governance_unique_kw = 0L,
    relevance_hit_density = 0.0,
    n_domains_matched = 0L,
    matched_domains = "",
    n_iucn_matched = 0L,
    matched_iucn_l2 = ""
  )]
  cat_dt[surv_idx, `:=`(
    xml_downloaded = ext_dt$xml_source != "missing",
    last_amended_date = ext_dt$last_amended_date
  )]

  # Reclassify any Stage 3 row found to be repealed inside its XML
  xml_rep_sub <- which(ext_dt$is_repealed_xml == TRUE)
  if (length(xml_rep_sub) > 0L) {
    rep_rows <- surv_idx[xml_rep_sub]
    cat_dt[rep_rows, `:=`(
      screening_stage = "Stage 1 - Statutory Status",
      screening_decision = "Excluded - Repealed",
      exclusion_category = "Repealed in BC Laws XML",
      matched_exclusion_term = "Repealed marker/notice in BC Laws XML"
    )]
  }

  score_idx <- surv_idx[!ext_dt$is_repealed_xml]
  if (length(score_idx) > 0L) {
    cat(sprintf("Scoring %d active Stage 3 BC statutes against validated domain keywords...\n", length(score_idx)))
    op_vec <- ext_dt$operative_text[!ext_dt$is_repealed_xml]
    scores_dt <- score_corpus_keywords(op_vec, kw$domain_keywords)
    score_cols <- names(scores_dt)
    cat_dt[score_idx, (score_cols) := scores_dt]
  }

  # 5. Assign Stage 3 Tiers & Exclusions
  th <- BC_SCREENING_CONFIG$thresholds
  cat_dt[screening_stage == "Stage 3 - Keyword & Density Screen", screening_decision := fcase(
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

  # Companion Enabling Act promotion
  cand_parent_dirs <- unique(na.omit(
    cat_dt[grepl("^Retained - Tier", screening_decision) & legislation_type == "Regulations"]$act_dir_id
  ))
  cat_dt[, companion_for_candidate_reg := (
    screening_stage == "Stage 3 - Keyword & Density Screen" &
      is.na(screening_decision) &
      legislation_type == "Act" &
      act_dir_id %in% cand_parent_dirs
  )]
  cat_dt[companion_for_candidate_reg == TRUE,
         screening_decision := "Retained - Tier 2 (Companion Enabling Act)"]

  # Remaining Stage 3 exclusions
  cat_dt[screening_stage == "Stage 3 - Keyword & Density Screen" & is.na(screening_decision),
         screening_decision := fcase(
           (n_fish_unique_kw >= th$tier1_fish_unique_kw |
              (enabling_act_in_manifest == TRUE & n_habitat_unique_kw >= th$tier1_enabling_habitat_unique_kw) |
              (n_habitat_unique_kw >= th$tier2_habitat_unique_kw & n_domains_matched >= th$tier2_domains_matched)),
           "Excluded - Low Keyword Density",
           (n_salmon_hits + n_fish_hits + n_habitat_hits + n_governance_hits) > 0L,
           "Excluded - Below Keyword Threshold",
           default = "Excluded - No Keyword Match"
         )]

  cat_dt[screening_stage == "Stage 3 - Keyword & Density Screen", exclusion_category := fcase(
    screening_decision == "Excluded - Low Keyword Density",
    sprintf("Below density floor (%.0f/10k Tier 1 or %.0f/10k Tier 2)", th$tier1_fish_min_density, th$tier2_min_density),
    screening_decision == "Excluded - Below Keyword Threshold", "Below Tier 1/Tier 2 unique keyword thresholds",
    screening_decision == "Excluded - No Keyword Match", "Zero domain keyword matches",
    default = ""
  )]

  decision_order <- c(
    "Retained - Tier 1 (Salmon/Fish or Core Enabling Act)",
    "Retained - Tier 2 (Multi-Domain Habitat)",
    "Retained - Tier 2 (Companion Enabling Act)",
    "Excluded - Low Keyword Density",
    "Excluded - Below Keyword Threshold",
    "Excluded - Out-of-Scope Domain",
    "Excluded - Repealed",
    "Excluded - No Keyword Match"
  )
  cat_dt[, decision_rank := match(screening_decision, decision_order)]
  setorder(cat_dt, decision_rank, -enabling_act_in_manifest, -n_salmon_hits, -relevance_hit_density, legislation_name)
  cat_dt[, decision_rank := NULL]

  # 6. Write outputs
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  full_path <- file.path(output_dir, "bc_screening_full.csv")
  cand_path <- file.path(output_dir, "bc_screening_new_candidates.csv")
  skip_path <- file.path(output_dir, "appendix_bc_screening_skipped.csv")
  sum_path  <- file.path(output_dir, "appendix_bc_screening_summary.csv")
  disp_path <- file.path(output_dir, "appendix_bc_screening_disposition.csv")
  doc_path  <- file.path(output_dir, "appendix_bc_screening_rules.md")

  full_cols <- c(
    "civix_id", "act_dir_id", "legislation_type", "legislation_name", "raw_title",
    "parent_act_civix_id", "parent_act_name", "enabling_act_in_manifest", "is_multipart",
    "is_repealed_catalog", "xml_downloaded", "last_amended_date", "n_words",
    "n_salmon_hits", "n_salmon_unique_kw", "salmon_keywords",
    "n_fish_hits", "n_fish_unique_kw", "n_habitat_hits", "n_habitat_unique_kw",
    "n_governance_hits", "n_governance_unique_kw", "relevance_hit_density",
    "n_domains_matched", "matched_domains", "n_iucn_matched", "matched_iucn_l2",
    "manifest_instrument_id", "manifest_status", "manifest_exclusion_reason",
    "screening_stage", "screening_decision", "exclusion_category", "matched_exclusion_term",
    "source_locator", "url"
  )
  fwrite(cat_dt[, ..full_cols], full_path, quote = TRUE, na = "")

  candidates <- cat_dt[manifest_status == "new_candidate" & grepl("^Retained - Tier", screening_decision), ..full_cols]
  candidates[, `:=`(review_decision = "", review_notes = "")]
  cand_cols <- c("review_decision", "review_notes", full_cols)
  fwrite(candidates[, ..cand_cols], cand_path, quote = TRUE, na = "")

  skip_cols <- c(
    "civix_id", "act_dir_id", "legislation_type", "legislation_name", "parent_act_name",
    "xml_downloaded", "screening_stage", "screening_decision", "exclusion_category",
    "matched_exclusion_term", "manifest_status", "url"
  )
  skipped_dt <- cat_dt[screening_stage %in% c("Stage 1 - Statutory Status", "Stage 2 - Provincial Statutory Family"), ..skip_cols]
  setorder(skipped_dt, screening_stage, exclusion_category, parent_act_name, legislation_name)
  fwrite(skipped_dt, skip_path, quote = TRUE, na = "")

  summary_dt <- build_bc_screening_summary(cat_dt)
  stopifnot(sum(summary_dt$n_statutes) == nrow(cat_dt))
  fwrite(summary_dt, sum_path, quote = TRUE, na = "")

  disp_cols <- c(
    "civix_id", "manifest_instrument_id", "legislation_type", "legislation_name", "parent_act_name",
    "manifest_status", "xml_downloaded", "screening_stage", "screening_decision", "exclusion_category",
    "matched_exclusion_term", "n_words", "n_salmon_hits", "n_fish_unique_kw",
    "n_habitat_unique_kw", "relevance_hit_density", "n_domains_matched", "matched_domains", "url"
  )
  disposition_dt <- cat_dt[
    manifest_status %in% c("included", "excluded") |
      grepl("^Retained - Tier", screening_decision) |
      screening_decision == "Excluded - Low Keyword Density",
    ..disp_cols
  ]
  fwrite(disposition_dt, disp_path, quote = TRUE, na = "")

  write_bc_screening_rules_doc(doc_path, cat_dt, summary_dt, skipped_dt, cat_res$crawl_date)

  elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  cat(sprintf("\n=== BC LEGISLATION SCREENING FUNNEL SUMMARY (%.1f s) ===\n", elapsed))
  print(summary_dt[, .(stage_order, screening_stage, screening_decision, exclusion_category,
                       xml_downloaded, n_statutes, n_already_in_manifest, n_new_candidates)])

  cat(sprintf("\nOutputs written:\n  - %s (%d rows)\n  - %s (%d skipped audit rows)\n  - %s (%d new candidates)\n  - %s (%d funnel rows)\n  - %s (%d disposition rows)\n  - %s\n",
              full_path, nrow(cat_dt),
              skip_path, nrow(skipped_dt),
              cand_path, nrow(candidates),
              sum_path, nrow(summary_dt),
              disp_path, nrow(disposition_dt),
              doc_path))

  invisible(list(full = cat_dt, skipped = skipped_dt, candidates = candidates,
                 summary = summary_dt, disposition = disposition_dt))
}

if (sys.nframe() == 0) {
  run_bc_screening()
  notify_done()
}
