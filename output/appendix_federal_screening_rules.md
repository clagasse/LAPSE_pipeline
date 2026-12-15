# Federal Statute Screening Rules and PRISMA-Style Corpus Funnel

- **Generated:** 2026-12-15 00:01:54
- **Source Corpus:** `justicecanada/laws-lois-xml` (commit `37bd482b1bbcff2da542853f6b14c7cf5b6f836f`)
- **Total Consolidated XML Files Screened:** 5888 (975 Acts, 4913 Regulations)
- **Manifest Reference:** `data/statute_manifest.csv` (85 currently included federal statutes)

---

## 1. Pre-Scoring Normalization & Density Definition

1. **Operative Text Extraction:** For non-repealed statutes, operative text combines `<Body>` and substantive `<Schedule>` nodes, excluding transitional/amending schedule titles (`Amendments`, `Related Provisions`, `Transitional`).
2. **Text Normalization & Word Count (`n_words`):** Text is lowercased, punctuation is replaced with spaces, whitespace is squished, and `n_words` counts alphanumeric word tokens.
3. **Salmon Toponym Scrubbing:** Before counting Scope 1 (`1 - Salmon`) keywords (so place names and non-BC First Nation names do not create false Tier 1 hits or spurious `Fisheries` domain matches), exact multi-word toponym phrases are removed: `salmon arm`, `salmon cove`, `salmon river`, `little salmon/carmacks`, `little salmon`, `chum creek`, `pink mountain`.
4. **Legacy Enabling Authority Resolution:** XML `<EnablingAuthority>` links referencing legacy statute `N-7` (*National Energy Board Act*) are mapped to `C-15.1` (*Canadian Energy Regulator Act*) when checking whether a regulation falls under an included manifest Act.
5. **Relevance Hit Density (`relevance_hit_density`):** Normalized keyword density per 10,000 operative words:
   `relevance_hit_density = 10000 * (n_salmon_hits + n_fish_hits + n_habitat_hits) / max(n_words, 1)`

---

## 2. Five-Stage Mutually Exclusive Screening Funnel

Statutes pass sequentially through Stages 1–4; **1689** statutes surviving Stages 1–4 enter Stage 5 keyword and density scoring, retaining **166** statutes (**92 new candidates** outside the current manifest):

- **Stage 1 — Statutory Status (`1066` excluded):** Exclude statutes whose XML root contains `<Repealed/>` (`Excluded - Repealed`).
- **Stage 2 — Instrument Form (`1047` excluded):** Exclude non-regulatory statutory instruments with `SI-` IDs, such as COSEWIC assessment receipts, decisions-not-to-add notices, and electoral proclamations (`Excluded - Statutory Instrument (SI)`).
- **Stage 3 — Geographic Scope (`443` excluded):** Exclude statutes whose title or enabling Act name identifies non-BC provinces/territories, eastern/Arctic watersheds or MPAs, national parks outside BC, or exclusively Atlantic/prairie species (`Excluded - Non-BC Region`).
  - *Provinces, territories & non-BC regions pattern:* `
Atlantic|Newfoundland|Labrador|Nova\s+Scotia|New\s+Brunswick|Prince\s+Edward\s+Island|Quebec|Québec|Ontario|Manitoba|Saskatchewan|Alberta|Northwest\s+Territories|Nunavut|Yukon|Arctic|Hudson\s+Bay|St\.?\s+Lawrence|Great\s+Lakes|Bay\s+of\s+Fundy|Maritime\s+Provinces|Lake\s+Superior|Lake\s+Huron|Lake\s+Erie|Lake\s+Ontario|James\s+Bay|Gaspé|Saguenay|Mackenzie|Saskatchewan\s+River|Ottawa\s+River|Red\s+River|Territorial\s+Lands|Territorial\s+Land\s+Use|Territorial\s+Dredging|Territorial\s+Coal|Seaway\s+Property|Montreal|National\s+Capital\s+Commission|Edmonton|Antarctic|International\s+Rapids
`
  - *Named eastern/Arctic/prairie sites, MPAs, First Nations & species pattern:* `
Gilbert\s+Bay|Musquash\s+Estuary|Anguniaqvia|Banc-des-Américains|St\.?\s+Anns\s+Bank|Gully\s+Marine|Laurentian\s+Channel|Basin\s+Head|Eastport\s+Marine|Tarium\s+Niryutait|Wood\s+Buffalo|Wapusk|Gros\s+Morne|Rouge\s+National\s+Urban\s+Park|Kananaskis|Experimental\s+Lakes|Athabasca|Wager\s+Bay|Great\s+Slave\s+Lake|Greater\s+Sage-Grouse|American\s+Eel|Striped\s+Bass|Elvers|Zone\s+6|Naskapi|Cree-Naskapi|Muskowekwan|Black\s+Lake\s+First\s+Nation|Fort\s+McKay|Fort\s+William\s+First\s+Nation|Little\s+Salmon/Carmacks
`
- **Stage 4 — Out-of-Scope Statutory Family (`1643` excluded):** Exclude statutes matching five explicitly defined non-salmon/non-aquatic federal regulatory families (checked against both statute title and enabling Act name):
  - **Out-of-Scope: Fiscal, Tax, Banking & Corporate Finance:** Income/excise/customs taxation, bilateral tax treaties, federal-provincial fiscal transfers, banking, insurance, pensions, insolvency, and corporate governance statutes.
  - **Out-of-Scope: Justice, Security, Defence, Electoral & General Admin:** Criminal law, policing/corrections, immigration, national defence, foreign sanctions, elections/representation orders, IP/telecom, and general federal administration.
  - **Out-of-Scope: Aviation, Vehicles, Workplace Safety, Food & Consumer Products:** Aviation/motor-vehicle safety, workplace labour codes, consumer product safety, drugs/tobacco/cannabis, and terrestrial food/seed/grain/livestock standards.
  - **Out-of-Scope: Atmospheric Emissions & Climate Pricing (Non-Aquatic):** Air-quality, greenhouse-gas pricing, fuel sulphur/benzene, appliance efficiency, and engine tailpipe emissions rules without direct aquatic/fish-habitat provisions.
  - **Out-of-Scope: Vessel Safety, Crewing & Marine Commerce:** Ship construction, crewing/certification, fire/life-saving equipment, cargo tackle, marine security, and cabotage rules (distinct from vessel pollution/habitat restrictions).
- **Stage 5 — Keyword & Hit-Density Retention (`166` retained; `1523` excluded):**
  - **Retained - Tier 1 (Salmon/Fish or Core Enabling Act):** `n_salmon_hits > 0` (toponym-scrubbed), OR (`n_fish_unique_kw >= 2` AND `relevance_hit_density >= 10.0`), OR (`enabling_act_in_manifest == TRUE` AND [`n_fish_hits > 0` OR (`n_habitat_unique_kw >= 3` AND `relevance_hit_density >= 10.0`)]).
  - **Retained - Tier 2 (Multi-Domain Habitat):** Not Tier 1, AND `n_habitat_unique_kw >= 4` AND `n_domains_matched >= 2` AND `relevance_hit_density >= 12.0`.
  - **Retained - Tier 2 (Companion Enabling Act):** Any federal Act surviving Stages 1–4 that was not already retained in Stage 5, when at least one of its subsidiary Regulations was retained in Tier 1 or Tier 2.
  - **Stage 5 Exclusions:** Statutes clearing unique-keyword minimums but falling below the density floor (`Excluded - Low Keyword Density`), statutes below unique-keyword minimums (`Excluded - Below Keyword Threshold`), and zero-hit statutes (`Excluded - No Keyword Match`).

---

## 3. Screening Funnel Counts (`appendix_federal_screening_summary.csv`)

| Stage | Decision | Category / Family | Statutes | % Corpus | In Manifest | Excluded in Manifest | New Candidates |
| :--- | :--- | :--- | ---: | ---: | ---: | ---: | ---: |
| Stage 1 - Statutory Status | Excluded - Repealed | Repealed in Justice Canada XML | 1066 | 18.10% | 0 | 1 | 1065 |
| Stage 2 - Instrument Form | Excluded - Statutory Instrument (SI) | Non-regulatory Statutory Instrument (SI- prefix) | 1047 | 17.78% | 0 | 0 | 1047 |
| Stage 3 - Geographic Scope | Excluded - Non-BC Region | Non-BC province, territory, watershed, MPA, park, or eastern/northern species | 443 | 7.52% | 0 | 0 | 443 |
| Stage 4 - Statutory Family | Excluded - Out-of-Scope Domain | Out-of-Scope: Fiscal, Tax, Banking & Corporate Finance | 979 | 16.63% | 0 | 0 | 979 |
| Stage 4 - Statutory Family | Excluded - Out-of-Scope Domain | Out-of-Scope: Justice, Security, Defence, Electoral & General Admin | 327 | 5.55% | 0 | 0 | 327 |
| Stage 4 - Statutory Family | Excluded - Out-of-Scope Domain | Out-of-Scope: Aviation, Vehicles, Workplace Safety, Food & Consumer Products | 290 | 4.93% | 0 | 0 | 290 |
| Stage 4 - Statutory Family | Excluded - Out-of-Scope Domain | Out-of-Scope: Atmospheric Emissions & Climate Pricing (Non-Aquatic) | 25 | 0.42% | 0 | 0 | 25 |
| Stage 4 - Statutory Family | Excluded - Out-of-Scope Domain | Out-of-Scope: Vessel Safety, Crewing & Marine Commerce | 22 | 0.37% | 0 | 0 | 22 |
| Stage 5 - Keyword & Density Screen | Excluded - No Keyword Match | Zero domain keyword matches | 675 | 11.46% | 1 | 2 | 672 |
| Stage 5 - Keyword & Density Screen | Excluded - Below Keyword Threshold | Below Tier 1/Tier 2 unique keyword thresholds | 843 | 14.32% | 14 | 0 | 829 |
| Stage 5 - Keyword & Density Screen | Excluded - Low Keyword Density | Below density floor (10/10k Tier 1 or 12/10k Tier 2) | 5 | 0.08% | 1 | 0 | 4 |
| Stage 5 - Keyword & Density Screen | Retained - Tier 1 (Salmon/Fish or Core Enabling Act) | — | 100 | 1.70% | 53 | 5 | 42 |
| Stage 5 - Keyword & Density Screen | Retained - Tier 2 (Multi-Domain Habitat) | — | 48 | 0.82% | 10 | 0 | 38 |
| Stage 5 - Keyword & Density Screen | Retained - Tier 2 (Companion Enabling Act) | — | 18 | 0.31% | 6 | 0 | 12 |
| **Total** | | | **5888** | **100.00%** | **85** | **8** | **5795** |

---

## 4. Validation Against Currently Included Federal Statutes

- **False exclusions in Stages 1–4 among the 85 included Federal statutes:** **0**

| Stage | Screening Decision | Included Statutes | IDs |
| :--- | :--- | ---: | :--- |
| Stage 5 - Keyword & Density Screen | Retained - Tier 1 (Salmon/Fish or Core Enabling Act) | 53 | `SOR-93-54, SOR-96-137, C.R.C.,_c._1120, SOR-93-53, SOR-93-332, SOR-2007-77, C.R.C.,_c._413, SOR-2012-69, SOR-2002-222...` |
| Stage 5 - Keyword & Density Screen | Retained - Tier 2 (Multi-Domain Habitat) | 10 | `P-9.01, C-11, C-15.1, C-15.31, P-0.4, W-4, O-7, I-17, C-6.7, N-22` |
| Stage 5 - Keyword & Density Screen | Retained - Tier 2 (Companion Enabling Act) | 6 | `F-24, I-20, W-9, T-19.01, O-2.4, I-2.75` |
| Stage 5 - Keyword & Density Screen | Excluded - Low Keyword Density | 1 | `W-12.3` |
| Stage 5 - Keyword & Density Screen | Excluded - Below Keyword Threshold | 14 | `SOR-2000-107, SOR-2019-286, SOR-2013-140, SOR-2011-91, SOR-2008-124, SOR-2019-252, E-10, C.R.C.,_c._1232, M-0.55, T-2...` |
| Stage 5 - Keyword & Density Screen | Excluded - No Keyword Match | 1 | `T-11.2` |

> **Note on included statutes falling below Stage 5 thresholds:** Short institutional/enabling Acts (e.g., *Department of Fisheries and Oceans Act*, *Canada Water Agency Act*, *Fisheries Development Act*, *Tla'amin Final Agreement Act*, *Impact Assessment Act*) contain high-level governance or enabling powers with fewer domain-specific keywords per clause than technical regulations; they are already anchored in `data/statute_manifest.csv` by institutional domain knowledge.

---

## 5. New Candidate Review Files

- **Total new candidates for expert review:** **92** (42 Tier 1, 38 Tier 2 Multi-Domain Habitat, 12 Tier 2 Companion Enabling Acts)
- **Candidate review table:** `output/federal_screening_new_candidates.csv` (includes blank `review_decision` and `review_notes` columns for co-author sign-off).
- **Appendix disposition table:** `output/appendix_federal_screening_disposition.csv` (lists every manifest statute, retained candidate, and Stage 5 borderline density exclusion with supporting counts and links).
- **Full 5,888-row master audit table:** `output/federal_screening_full.csv` (local/gitignored).
