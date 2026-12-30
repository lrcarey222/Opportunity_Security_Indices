# Prioritized backlog (Industrial Capability Space)

Ordered by what most limits the pilot's evidence today. P1 = blocks a diagnostic or a claim; P2 = widens coverage; P3 = refinement.

## P1: data gaps that limit the diagnostics

| # | Item | Why it matters | How |
|---|---|---|---|
| 1 | **NBER-CES Manufacturing Industry Database** (1958–2018, 6-digit NAICS: TFP, capital, energy, deflators) | Only long consistent detailed-industry productivity and capital series. Without it, Output A has no TFP before 1987 (BLS) and no 6-digit capital. | The host refused connections from this network (2026-12-15). Download from another network and drop the files into `data/raw/capability_space/nber_ces/<date>/`. The source fragment is already written (`documented_not_acquired`). |
| 2 | **Historical OEWS by industry** (1997–2023) | The occupational profile (Output C) is one year (latest OEWS via the BLS API). It cannot show how the auto workforce's composition changed. | `download.bls.gov` bulk files return 403 to scripted clients, and spoofing a browser is not allowed. Options: ask BLS for access via the API team, or download manually and place the files under the raw folder with a MANIFEST row. |
| 3 | **Researcher verification of the capability mappings** | All 81 pilot requirements and 56 capabilities are AI-drafted from engineering literature (status `draft`). The preservation matrix and capability map inherit that. | Sector-expert review session using `outputs/capability_space/review/capability_space_review_packet.xlsx` (`scripts/capability_space/build_review_packet.R`; sheets for capabilities, requirements, link tags and overrides, each with a decision dropdown). Apply decisions in the source YAML/CSV, flip `status` to `reviewed`, rerun 66 and 67. |
| 4 | **Capability-level literature links** | All 136 relationship links are tagged at family level (`CAP-MFG`, `CAP-PRO`, …). Output I therefore shows inherited evidence for most cells. | **Drafted 2026-12-16:** `literature/link_capability_tags.csv` resolves the 242 (link, family) pairs of the first 117 links (the 19 anchor-exit links added on 2026-12-20 have no draft tag yet and keep inheriting): 41 specific, 161 family_general, 40 family_tag_doubtful. The pairs were AI-drafted, then an AI verifier accepted 224, revised 12 and was unsure on 6. Output I uses them (97 of 680 cells change, 22 change status; `I_preservation_matrix/preservation_tag_effect.csv`). Still needs expert review on the Link tags sheet. Doubtful family tags keep inheriting until a reviewer removes the family from the link. |
| 5 | **Full-text verification of abstract-only studies** | Several of the new studies were read from abstracts only (paywalled; see each link note). Their estimates stay `ai_extracted`. | Library access, then the Evidence Base verification ladder. |

## P2: coverage

| # | Item | Notes |
|---|---|---|
| 6 | CBP suppressed cells after 2017 | Census dropped noise-infused suppressed cells. Use QCEW county 3361/3363 from the AIZ module for 2017+ and keep both. |
| 7 | ASM after 2021 | ASM was replaced by the Annual Business Survey / AIES; add an AIES adapter when 2022+ tables publish at 6-digit. |
| 8 | Detail I-O beyond 2007/2012/2017 | BEA publishes detail benchmarks only; summary tables are annual. Keep the methods separate in Output F. |
| 9 | AMNE before 2007 and minority-owned affiliates | BEA public tables cover majority-owned affiliates from 2007. Earlier data need the historical PDFs. |
| 10 | Korea as a full second country | **OECD STAN acquired 2026-12-16** (`fetch_oecd_stan.R`, 15 countries, ISIC Rev. 4; X3/X4 in the demo). STAN has no C29 volume for Korea (only C29_30) and no Korean GFCF by activity, which KOSIS could fill. Still missing: the KOSIS Mining and Manufacturing Survey (KSIC 10th rev. 5-digit) and a KSIC→ISIC concordance. KOSIS needs a free OpenAPI key, which the user must register; the requirements are in `config/capability_space/sources/kosis_mining_manufacturing.yml`. |
| 11 | OECD STAN / TiVA / patent statistics | STAN done (`oecd_stan`, keyless SDMX). Still to do: TiVA (domestic value added in exports by industry), PPPs for cross-country levels, and the `oecd_patent_statistics` benchmark. All use the same SDMX route. |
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
| 19 | Grid equipment pilot. Done 2026-12-22 (`GRID_PILOT.md`): activity mapping, eight new capabilities, patents, occupations, producer prices, lead-time evidence and Outputs A-I. Still to do: expert review of the mapping, literature links (Output H is empty) and grid-specific HS splits. |
| 20 | Network component for the Explorer (no force-directed graph exists in the dashboard today). |
| 21 | ~~Anchor role (J): add a county-to-commuting-zone crosswalk.~~ Done 2026-12-20: USDA ERS 2020 commuting zones (`fetch_commuting_zones.R`, `concordances/county_cz2020.csv`); J2 and J4 report CZ results next to county ones. 2020 boundaries are held fixed for 1998-2023. |
| 22 | Anchor role (J4): pre-trend matching done 2026-12-20 (10 nearest counties or CZs nationwide on the rel. -5..-2 path). Still open: winner and runner-up sites for openings (as in Greenstone, Hornbeck and Moretti 2010) and FSRDC plant microdata for causal estimates. |
| 23 | Anchor role (J3): expert review of the four AI-drafted technology mappings (storage, robotics, defense ground vehicles, heat pumps). Also add their non-auto capabilities to the registry: it was built from the auto pilot, so overlap is largely by construction (only the grid pilot and the battery chain have added their own). Several of their HS6 codes are not HS92 codes, so Atlas finds no rows for them. |
| 24 | Anchor role (J2): from 2017 CBP does not publish county size classes for small cells. Bounding 2017+ would need QCEW size-class data (also suppressed) or restricted microdata. |
| 25 | Curated plants: Van Nuys closure set to 1992 and Buffalo's corrected to 1958 (assembly ended then; Buffalo Stamping continues), both sourced, 2026-12-20. Still open: the county of USLV031 (Rivian Georgia), whose site straddles Morgan and Walton counties with no source assigning the main building. |
| 26 | Anchor-literature gaps: Feyrer, Sacerdote and Stern (2007) and Goolsbee and Krueger (2015) were found but could not be read (access blocked), so they are not in the Evidence Base. |
| 27 | Anchor role (J5): BERD flag 'r' is read as relative standard error above 50% from a summary of the BERD Technical Notes; confirm it against the verbatim notes (the xlsx tables carry no symbol key). NCSES sampling errors per cell are available on request only. |
| 28 | Anchor role (J6): ACES 2019 uses X where 2020-2022 use Z (value) and the reverse in the RSE tables; confirm against a 2019 symbol key. The 1997 capital flow table is the latest benchmark: a newer equipment-by-buyer source (e.g. ACES by equipment type, or a future BEA capital flow table) would update J6b. Where auto equipment is made (imported vs domestic machine tools and robots) is not measured. |
| 29 | Battery chain (K): sector-expert review of the 18 draft battery activities, the new capability CAP-PRO-010 (mineral extraction and beneficiation), the seven new sub-capabilities, and every stage tag (HS6, NAICS, CPC, IEA tables, events). |
| 30 | Battery chain (K5): settle the redistribution terms of GCIM-linked facility fields (57 of 135 records), then keep, restrict or drop the capacities. The NAATBatt notice wording was taken from the repo's own notes and should be checked against the source workbook. |
| 31 | Battery chain (K5): the facility table has no stand-alone mines, no nickel, cobalt or manganese refineries, no binder or cell-can plants and one recycling record, because the tracked inputs have none. The NAATBatt workbook's raw-material and recycling sheets are the obvious next source. |
| 32 | Battery chain (K7): 17 earlier events carry no stage tag (the seven grid events do not need one). Several bear on batteries (the IRA, the 2024 Section 301 increases, China's NEV programme) and should be tagged. |
| 33 | Battery chain (K1): IEA's 2025 base-year column does not say whether it is actual production or an estimate, and IEA gives no earlier year. An earlier edition of the dataset would add a time path and settle this. Manganese refining and synthetic graphite are not covered. |
| 34 | Battery chain (K2): eight HS6 codes cited by the battery activities are not in the trade basket (280300, 391231, 750210, 750400, 811100, 847982, 847989, 903089). Partner detail for exports is pulled only for NAICS 33. |
| 35 | Auto spillovers (L): the tests are descriptive and patent-based. Shop-floor know-how needs linked worker-employer records (Census LEHD) or plant records in a Federal Statistical Research Data Center; both need an approved project. |
| 36 | Auto spillovers (L, B2): the 2008-09 collapse is not usable because foreign auto patenting fell too. A usable shock must cut US auto R&D and not foreign auto R&D by at least 10% in patent terms. Fix the plan before looking at results. |
| 37 | Auto spillovers (L): rerun A1 with the hardware industries as the main comparison only on new data (for example grants after 2025), since that comparison was chosen after seeing these results. Merge split firm ids (GM, Ford, Toyota) first. |

## Not in scope, by design

- A composite capability index, an optimal tariff or policy recommendations (brief constraint).
- Merging relatedness methods into one number (Output E keeps occupation, patent, I-O and co-location relatedness separate).
