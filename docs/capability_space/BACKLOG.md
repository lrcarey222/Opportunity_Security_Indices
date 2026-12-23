# Prioritized backlog (Industrial Capability Space)

Ordered by what most limits the pilot's evidence today. P1 = blocks a diagnostic or a claim; P2 = widens coverage; P3 = refinement.

## P1: data gaps that limit the diagnostics

| # | Item | Why it matters | How |
|---|---|---|---|
| 1 | **NBER-CES Manufacturing Industry Database** (1958–2018, 6-digit NAICS: TFP, capital, energy, deflators) | Only long consistent detailed-industry productivity and capital series. Without it, Output A has no TFP before 1987 (BLS) and no 6-digit capital. | The host refused connections from this network (2026-12-15). Download from another network and drop the files into `data/raw/capability_space/nber_ces/<date>/`. The source fragment is already written (`documented_not_acquired`). |
| 2 | **Historical OEWS by industry** (1997–2023) | The occupational profile (Output C) is one year (latest OEWS via the BLS API). It cannot show how the auto workforce's composition changed. | `download.bls.gov` bulk files return 403 to scripted clients, and spoofing a browser is not allowed. Options: ask BLS for access via the API team, or download manually and place the files under the raw folder with a MANIFEST row. |
| 3 | **Researcher verification of the capability mappings** | All 81 pilot requirements and 55 capabilities are AI-drafted from engineering literature (status `draft`). The preservation matrix and capability map inherit that. | Sector-expert review session; flip `status` to `reviewed` per capability; record changes in the YAML history. |
| 4 | **Capability-level literature links** | All 117 relationship links are tagged at family level (`CAP-MFG`, `CAP-PRO`, …). Output I therefore shows inherited evidence for most cells. | Re-tag links where the study's setting names the capability (e.g. battery learning → CAP-PRO-003). Nine cells are already curated in `curated/preservation_overrides.csv`. |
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

## Not in scope, by design

- A composite capability index, an optimal tariff or policy recommendations (brief constraint).
- Merging relatedness methods into one number (Output E keeps occupation, patent, I-O and co-location relatedness separate).
