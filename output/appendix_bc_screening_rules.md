# BC Legislation Screening Rules and PRISMA-Style Corpus Funnel

- **Generated:** 2026-12-15 00:49 UTC
- **Source Corpus:** BC Laws CiviX consolidated `statreg` catalog (`https://www.bclaws.gov.bc.ca/civix/content/complete/statreg/`, crawled 2026-12-15 00:27 UTC)
- **Total Consolidated BC Statutes Enumerated:** 3459 (890 Acts, 2569 Regulations)
- **Manifest Reference:** `data/statute_manifest.csv` (111 currently included BC statutes matched in CiviX catalog)

---

## 1. Strategy 1 Workflow & Pre-Scoring Normalization

1. **Full Catalog Enumeration First:** All 26 letter folders (`A`–`Z`), Act folders, and `Regulations` subfolders in BC Laws `statreg` were enumerated to establish a complete provincial denominator and link every Regulation to its parent Act.
2. **Pre-Download Exclusion Audit (`appendix_bc_screening_skipped.csv`):** Stages 1–2 run on catalog titles and parent-Act links *before* bulk XML download, recording every skipped statute alongside the exact family label and matched exclusion term (`matched_exclusion_term`).
3. **Operative Text Extraction (`n_words` & Density):** For all Stage 3 survivors, consolidated XML `<content>` and `<schedule>` nodes are normalized using the exact same word counter, salmon toponym scrub list, and `relevance_hit_density` formula (hits per 10,000 words) as `00a_screen_federal_statutes.R`.

---

## 2. Three-Stage Mutually Exclusive Screening Funnel

All **3459** BC statutes pass sequentially through Stages 1–2; **1754** statutes surviving Stages 1–2 enter Stage 3 XML download and keyword/density scoring, retaining **259** statutes (**161 new candidates** outside the current manifest):

- **Stage 1 — Statutory Status (`257` excluded):** Exclude repealed or spent Acts/Regulations identified in the CiviX catalog (`*rep` folder/document IDs or `[Repealed]` markers) or repealed XML nodes (`Excluded - Repealed`).
- **Stage 2 — Out-of-Scope Provincial Statutory Family (`1448` excluded):** Exclude statutes matching seven explicitly defined non-salmon/non-habitat provincial domains (checked against both statute title and parent Act name):
  - **Out-of-Scope: Provincial Taxation, Revenue, Finance & Pensions:** Provincial income, sales, fuel, property-transfer, carbon, speculation, and employer-health taxes; financial administration/institutions; securities; public-sector pensions; budgets; and real-estate finance.
  - **Out-of-Scope: Courts, Civil/Family Law, Estates & Policing:** Provincial courts, civil procedure, limitation periods, family/child law, wills and estates, policing, corrections, human rights, coroners, commercial liens, and property/creditor remedies.
  - **Out-of-Scope: Health Care, Hospitals & Social Services:** Health authorities, hospitals, medical/pharmaceutical/mental-health delivery, regulated health professions, income/disability assistance, child care, and social advocacy statutes.
  - **Out-of-Scope: Education, Universities & Non-Resource Professions:** K-12 schools, universities, colleges, student aid, libraries, and non-natural-resource professional regulation (law, accounting, architecture, veterinary, social work).
  - **Out-of-Scope: Business, Corporations, Strata, Tenancy & Motor Vehicles:** Corporate/society/partnership governance, consumer protection, residential/commercial tenancy, strata property, vehicle insurance/licensing, commercial road transport, and private commercial liens.
  - **Out-of-Scope: Labour, Employment, Workers Compensation & Public Service:** General employment standards, labour relations, public-sector collective bargaining, workers compensation, pay transparency, and skilled trades administration.
  - **Out-of-Scope: Liquor, Cannabis, Gaming, Elections & Legislature:** Liquor/cannabis/tobacco/gaming regulation, provincial and local elections, legislative assembly/ethics, FOIA/privacy, statutory interpretation, emblems, and statutory holidays.
- **Stage 3 — Keyword & Hit-Density Retention (`259` retained; `1495` excluded):**
  - **Retained - Tier 1 (Salmon/Fish or Core Enabling Act):** `n_salmon_hits > 0` (toponym-scrubbed), OR (`n_fish_unique_kw >= 2` AND `relevance_hit_density >= 10.0`), OR (`enabling_act_in_manifest == TRUE` AND [`n_fish_hits > 0` OR (`n_habitat_unique_kw >= 3` AND `relevance_hit_density >= 10.0`)]).
  - **Retained - Tier 2 (Multi-Domain Habitat):** Not Tier 1, AND `n_habitat_unique_kw >= 4` AND `n_domains_matched >= 2` AND `relevance_hit_density >= 12.0`.
  - **Retained - Tier 2 (Companion Enabling Act):** Any BC Act surviving Stages 1–2 not already retained in Stage 3 when at least one of its subsidiary Regulations was retained in Tier 1 or Tier 2.

---

## 3. Screening Funnel Counts (`appendix_bc_screening_summary.csv`)

| Stage | Decision | Category / Family | XML Downloaded | Statutes | % Corpus | In Manifest | Excluded in Manifest | New Candidates |
| :--- | :--- | :--- | :---: | ---: | ---: | ---: | ---: | ---: |
| Stage 1 - Statutory Status | Excluded - Repealed | Repealed in BC Laws catalog | No | 257 | 7.43% | 0 | 0 | 257 |
| Stage 2 - Provincial Statutory Family | Excluded - Out-of-Scope Domain | Out-of-Scope: Provincial Taxation, Revenue, Finance & Pensions | No | 637 | 18.42% | 0 | 0 | 637 |
| Stage 2 - Provincial Statutory Family | Excluded - Out-of-Scope Domain | Out-of-Scope: Courts, Civil/Family Law, Estates & Policing | No | 222 | 6.42% | 0 | 0 | 222 |
| Stage 2 - Provincial Statutory Family | Excluded - Out-of-Scope Domain | Out-of-Scope: Business, Corporations, Strata, Tenancy & Motor Vehicles | No | 175 | 5.06% | 0 | 0 | 175 |
| Stage 2 - Provincial Statutory Family | Excluded - Out-of-Scope Domain | Out-of-Scope: Health Care, Hospitals & Social Services | No | 160 | 4.63% | 0 | 0 | 160 |
| Stage 2 - Provincial Statutory Family | Excluded - Out-of-Scope Domain | Out-of-Scope: Liquor, Cannabis, Gaming, Elections & Legislature | No | 117 | 3.38% | 0 | 0 | 117 |
| Stage 2 - Provincial Statutory Family | Excluded - Out-of-Scope Domain | Out-of-Scope: Education, Universities & Non-Resource Professions | No | 73 | 2.11% | 0 | 0 | 73 |
| Stage 2 - Provincial Statutory Family | Excluded - Out-of-Scope Domain | Out-of-Scope: Labour, Employment, Workers Compensation & Public Service | No | 64 | 1.85% | 0 | 0 | 64 |
| Stage 3 - Keyword & Density Screen | Excluded - No Keyword Match | Zero domain keyword matches | Yes | 903 | 26.11% | 2 | 0 | 901 |
| Stage 3 - Keyword & Density Screen | Excluded - Below Keyword Threshold | Below Tier 1/Tier 2 unique keyword thresholds | Yes | 586 | 16.94% | 12 | 0 | 574 |
| Stage 3 - Keyword & Density Screen | Excluded - Low Keyword Density | Below density floor (10/10k Tier 1 or 12/10k Tier 2) | Yes | 6 | 0.17% | 0 | 0 | 6 |
| Stage 3 - Keyword & Density Screen | Retained - Tier 1 (Salmon/Fish or Core Enabling Act) | — | Yes | 154 | 4.45% | 63 | 1 | 90 |
| Stage 3 - Keyword & Density Screen | Retained - Tier 2 (Multi-Domain Habitat) | — | Yes | 84 | 2.43% | 25 | 0 | 59 |
| Stage 3 - Keyword & Density Screen | Retained - Tier 2 (Companion Enabling Act) | — | Yes | 21 | 0.61% | 9 | 0 | 12 |
| **Total** | | | | **3459** | **100.00%** | **111** | **1** | **3347** |

---

## 4. Validation Against Currently Included BC Statutes

- **False exclusions in Stages 1–2 among matched included BC statutes:** **0**

| Stage | Screening Decision | Included Statutes | IDs |
| :--- | :--- | ---: | :--- |
| Stage 3 - Keyword & Density Screen | Retained - Tier 1 (Salmon/Fish or Core Enabling Act) | 63 | `302_91, 125_90, 261_2016, 14_2004, 340_82, 7_2015, 21_2004, 470_90, 40_2016, 187_2017, 196_2023, 200_2010, 186_2017, ...` |
| Stage 3 - Keyword & Density Screen | Retained - Tier 2 (Multi-Domain Habitat) | 25 | `96095_01, 03058_01, 96293_01, 02069_01, 14015, 96103_01, 96344_01, 03053, 08036_01, 96395_01, 02036_01, 96131_01, 964...` |
| Stage 3 - Keyword & Density Screen | Retained - Tier 2 (Companion Enabling Act) | 9 | `96487_01, 97021_01, 14016, 15014, 18051, 23037, 18047, 96134_01, 11021_01` |
| Stage 3 - Keyword & Density Screen | Excluded - Below Keyword Threshold | 12 | `268_2005, 70_2004, 305_2002, 12_2021, 261_83, 38_2016, 301_90, 96485_01, 96151_01, 96262_01, 96458_01, 96117_01` |
| Stage 3 - Keyword & Density Screen | Excluded - No Keyword Match | 2 | `2_2015, 64_96` |

---

## 5. Audit & Candidate Review Files

- **Skipped-statutes audit (`1705` rows):** `output/appendix_bc_screening_skipped.csv` lists every statute excluded in Stages 1–2 (repealed or out-of-scope provincial family) with its parent Act, `exclusion_category`, exact `matched_exclusion_term`, and BC Laws URL.
- **New candidates for expert review (`161` rows):** `output/bc_screening_new_candidates.csv` (90 Tier 1, 59 Tier 2 Multi-Domain Habitat, 12 Tier 2 Companion Enabling Acts) with blank `review_decision` and `review_notes` columns.
- **Appendix disposition table:** `output/appendix_bc_screening_disposition.csv` (all BC manifest statutes, retained candidates, and Stage 3 low-density borderline statutes).
- **Full catalog master audit table:** `output/bc_screening_full.csv` (local/gitignored).
