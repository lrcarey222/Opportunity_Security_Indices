# Prioritized backlog (Industrial Capability Space)

Ordered by what most limits the pilot's evidence today. P1 = blocks a diagnostic or a claim; P2 = widens coverage; P3 = refinement.

## P1: data gaps that limit the diagnostics

| # | Item | Why it matters | How |
|---|---|---|---|
| 1 | **NBER-CES Manufacturing Industry Database** (1958–2018, 6-digit NAICS: TFP, capital, energy, deflators) | Only long consistent detailed-industry productivity and capital series. Without it, Output A has no TFP before 1987 (BLS) and no 6-digit capital. | The host refused connections from this network (2026-12-15). Download from another network and drop the files into `data/raw/capability_space/nber_ces/<date>/`. The source fragment is already written (`documented_not_acquired`). |
| 2 | **Historical OEWS by industry** (1997–2023) | The occupational profile (Output C) is one year (latest OEWS via the BLS API). It cannot show how the auto workforce's composition changed. | `download.bls.gov` bulk files return 403 to scripted clients, and spoofing a browser is not allowed. Options: ask BLS for access via the API team, or download manually and place the files under the raw folder with a MANIFEST row. |
| 3 | **Researcher verification of the capability mappings** | All 81 pilot requirements and 55 capabilities are AI-drafted from engineering literature (status `draft`). The preservation matrix and capability map inherit that. | Sector-expert review session using `outputs/capability_space/review/capability_space_review_packet.xlsx` (`scripts/capability_space/build_review_packet.R`; sheets for capabilities, requirements, link tags and overrides, each with a decision dropdown). Apply decisions in the source YAML/CSV, flip `status` to `reviewed`, rerun 66 and 67. |
| 4 | **Capability-level literature links** | All 117 relationship links are tagged at family level (`CAP-MFG`, `CAP-PRO`, …). Output I therefore shows inherited evidence for most cells. | **Drafted 2026-12-16:** `literature/link_capability_tags.csv` resolves all 242 (link, family) pairs: 41 specific, 161 family_general, 40 family_tag_doubtful. The pairs were AI-drafted, then an AI verifier accepted 224, revised 12 and was unsure on 6. Output I uses them (92 of 670 cells change, 27 change status; `I_preservation_matrix/preservation_tag_effect.csv`). Still needs expert review on the Link tags sheet. Doubtful family tags keep inheriting until a reviewer removes the family from the link. |
| 5 | **Full-text verification of abstract-only studies** | Several of the new studies were read from abstracts only (paywalled; see each link note). Their estimates stay `ai_extracted`. | Library access, then the Evidence Base verification ladder. |

## P2: coverage

| # | Item | Notes |
|---|---|---|
| 6 | CBP suppressed cells after 2017 | Census dropped noise-infused suppressed cells. Use QCEW county 3361/3363 from the AIZ module for 2017+ and keep both. |
| 7 | ASM after 2021 | ASM was replaced by the Annual Business Survey / AIES; add an AIES adapter when 2022+ tables publish at 6-digit. |
| 8 | Detail I-O beyond 2007/2012/2017 | BEA publishes detail benchmarks only; summary tables are annual. Keep the methods separate in Output F. |
| 9 | AMNE before 2007 and minority-owned affiliates | BEA public tables cover majority-owned affiliates from 2007. Earlier data need the historical PDFs. |
| 10 | Korea as a full second country | The demo uses Atlas and USPTO only. Next: KOSIS mining and manufacturing survey (KSIC 10th rev.), KSIC→ISIC concordance, OECD STAN for productivity. |
| 11 | OECD STAN / TiVA / patent statistics | Fragments exist (`oecd_patent_statistics` documented). Add an SDMX fetcher (sdmx.oecd.org works when oecd.org 403s). |
| 12 | Plant-level capability evidence | The plant and ownership tables (`curated/us_light_vehicle_assembly_plants.csv`, `us_battery_cell_plants_ownership.csv`) are curated from public sources; verify capacities against company filings. |
| 13 | O*NET 31.1 skill names | The 31.1 release split Skills. In the 2026-12-16 build every ontology element name resolves (no `ambiguous` rows in `tables/capability_concordances.csv`; `C_occupational_profile/capability_element_names_unresolved.csv` is empty); re-check on each O*NET release and re-map to element ids if names stop resolving. |

## P3: refinement

| # | Item |
|---|---|
| 14 | Include `source_series_id` in the `observation_id` hash (two series with the same code and period can collide today if a source ships both). |
| 15 | Add an `industry` dimension for occupation × industry cells instead of carrying NAICS in `counterpart_geo_id`-style fields. |
| 16 | Add an `uncertainty_type` vocabulary (CI, SE, relative standard error, noise-infusion flag). |
| 17 | ~~Register every source in `config/source_register.yml` at merge.~~ Done 2026-12-16: 25 module sources registered (`atlas_hs92` is the manifest file `hs92_country_product_year_6`; `cs_derived_bea_io` and `oecd_patent_statistics` need no row). Add a row for each new source. |
| 18 | Vintage-stamp the module through the change layer before it feeds the Explorer. |
| 19 | Grid power electronics as a full pilot: add NAICS 335999/335311 to `industries:` and a power-electronics HS basket to the Census trade pull. |
| 20 | Network component for the Explorer (no force-directed graph exists in the dashboard today). |

## Not in scope, by design

- A composite capability index, an optimal tariff or policy recommendations (brief constraint).
- Merging relatedness methods into one number (Output E keeps occupation, patent, I-O and co-location relatedness separate).
