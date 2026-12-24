# K. The battery supply chain in eight stages

How much of the lithium-ion battery supply chain does the module now cover, and what do its sources say about each stage: where mining and refining are concentrated, where US imports come from, which countries export each stage's products intensively, how large the US industries are, what US facilities exist or are planned, how much patenting there is, and which policy events touch each stage? Everything is descriptive. Each table holds one measure. Nothing is a score, an index or a ranking of stages, and nothing here estimates an effect. Industry, trade and patent data describe codes tagged with a stage. They are never assigned to capability nodes.

Stages (ids used across the module): BSC-S1 mining and extraction; S2 refining and conversion; S3 components and materials (pCAM/CAM, anode material, electrolyte, separators, foils, binders, cans); S4 cell manufacturing; S5 modules, packs and BMS; S6 end uses (EV, stationary storage); S7 recycling and recovery; S8 production equipment.

## Files

| File | Measure |
|---|---|
| `K0_coverage_matrix.csv`, `K0_coverage_matrix_wide.csv` | Counts per stage of activities, capabilities, manifestations, HS6 codes (with Census / Atlas / no data), NAICS codes (with CBP / ASM observations), CPC scopes, facility records, mineral indicators and events; `n_before` where the pre-build state can be reconstructed |
| `K0b_hs6_coverage_by_code.csv` | One row per HS6 code: Census data, Atlas series, HS92 meaningfulness |
| `K1a_mineral_supply_country_shares.csv` | Country share of the published world total (IEA base-year value from the base-case table, 2025; USGS 2024-2025) |
| `K1b_mineral_concentration_summary.csv` | Largest country, three largest, US value/status/share, residual, per mineral x stage x year |
| `K1c_..._PROJECTION_country_shares.csv`, `K1d_..._PROJECTION_summary.csv` | The same for the IEA base-case projection (2030, 2035, 2040), kept apart from K1a/K1b |
| `K2a_us_imports_value_by_stage.csv` | US general imports (USD) by stage x code class x year |
| `K2b_us_imports_china_share.csv` | China's share of US imports, by stage x code class and by HS6 code |
| `K2c_us_imports_top_partners.csv` | Five largest partner countries per stage, first and last year |
| `K2d_us_imports_fta_partner_share.csv` | Share of US FTA partners in force (existing repo list) |
| `K2e_us_imports_value_by_code.csv` | US general imports (USD) by HS6 code |
| `K3_export_rca_by_stage.csv`, `K3_stage_hs92_codes_used.csv` | Balassa export RCA per stage for the 25 core countries, Atlas HS92 1995-2024 |
| `K4_naics_stage_map.csv`, `K4a_cbp_establishments.csv`, `K4b_cbp_employment.csv`, `K4c_asm_shipments.csv` | US establishments, employment (CBP) and shipments (ASM) for the battery-chain NAICS codes |
| `K5a_...owner_hq.csv`, `K5b_..._segment_status.csv`, `K5c_facility_capacity_by_unit.csv` | US facility records by stage x status x owner HQ; by segment; nameplate capacity within one unit with licence class |
| `K6a_patent_grants_by_stage.csv`, `K6b_patent_us_inventor_share_by_stage.csv` | USPTO grants per stage per year; US inventor share |
| `K7_events_by_stage.csv` | Policy and market events tagged to each stage |
| `K1_mineral_concentration.png`, `K2_us_imports_china_share.png`, `K3_export_rca_by_stage.png`, `K5_facilities_by_stage_status.png` | Charts |

Every CSV has a `unit_note` column.

## K0. How much of the battery chain the module covers

Counts now, with the pre-build count in brackets where it differs and can be reconstructed (see `before_basis` in the CSV). The mapping layer has 29 activities tagged to a stage (11 before: the pilot's ACT-08/09/10/11/15/16/20 and the storage extension's BES-01..04), using 52 distinct capability ids (40 before). 9 requirements are listed as unmapped instead of being forced onto a capability.

| dimension | S1 | S2 | S3 | S4 | S5 | S6 | S7 | S8 |
|---|---|---|---|---|---|---|---|---|
| activities (ACT, BES, BSC) | 3 (0) | 4 (0) | 8 (1) | 1 | 4 | 3 | 3 (1) | 3 (1) |
| capabilities used (CAP-XXX-NNN) | 4 (0) | 6 (0) | 14 (4) | 5 | 16 | 13 | 7 (2) | 9 (3) |
| manifestations used (sub-capabilities) | 2 (0) | 3 (0) | 5 (1) | 1 | 3 | 1 | 3 (1) | 2 (0) |
| HS6 codes in battery_chain_hs6.csv | 6 | 14 | 18 | 2 | 0 | 6 | 7 | 5 |
| HS6 codes with Census trade data | 6 (2) | 14 (8) | 18 (4) | 2 | 0 | 6 | 7 (0) | 5 (1) |
| HS6 codes with usable Atlas HS92 data (hs92_meaningful = yes) | 5 | 9 | 9 | 0 | 0 | 0 | 1 | 3 |
| HS6 codes with neither Census nor usable Atlas data | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| NAICS codes assigned to the stage | 12 (0) | 4 (0) | 13 (1) | 3 (2) | 0 | 0 | 4 (0) | 4 (1) |
| NAICS codes with CBP observations | 10 (0) | 4 (0) | 13 (1) | 2 (1) | 0 | 0 | 4 (0) | 4 (1) |
| CPC battery-stage scopes | 0 | 10 (0) | 16 (0) | 6 (0) | 8 (0) | 2 (0) | 3 (0) | 2 (0) |
| facility records (curated, primary stage) | 0 | 23 (0) | 73 (0) | 38 (37) | 0 | 0 | 1 (0) | 0 |
| mineral supply indicators, not projected (IEA base-year value from the base-case table; USGS) | 9 (0) | 4 (0) | 0 | 0 | 0 | 0 | 0 | 0 |
| events tagged to the stage | 5 (0) | 4 (0) | 5 (0) | 2 (0) | 1 (0) | 1 (0) | 1 (0) | 1 (0) |

- HS6: 58 codes in `battery_chain_hs6.csv`; 58 have Census trade data (23 of them were in the Census basket before), 27 have a usable (meaningful) Atlas HS92 series, and 0 have neither (none).
- The extension's activities also cite HS codes not in `battery_chain_hs6.csv`: 280300, 391231, 750210, 750400, 811100, 847982, 847989, 903089. They are not in K2 or K3.
- NAICS: 35 codes assigned to stages (some to several stages); 32 have CBP observations, 20 have ASM observations. Codes without observations: 212290, 212390, 335910.
- Patents: 47 battery-stage CPC scopes (none for S1: ore winning sits in C22B and is filed under S2), 47 with counts. Before the build the core scope set had battery and battery-material scopes (BAT-H01M, BAT-H01M4, BAT-H01M10, BAT-H01M50, MAT-C01D15, MAT-C01G51, MAT-C01G53, Y02-Y02E60-10) but none was tagged to a stage.
- Events: 9 events carry `affected_stages`; 24 other events are untagged and are not assigned a stage here (EVT-AUS-EXIT-2013, EVT-CHN-JV-1994, EVT-CHN-JVL-2018, EVT-CHN-NEV-2009, EVT-CHN-USA-TSL-2019, EVT-CHN-WTO-2001, EVT-EUU-CHN-CVD-2023, EVT-USA-CHN-301-2018, EVT-USA-CHN-301-2024, EVT-USA-GRID-232STL-2018, EVT-USA-GRID-232STL-2025, EVT-USA-GRID-232XFMR-2020, EVT-USA-GRID-CHN301-2018, EVT-USA-GRID-DOEDT-2024, EVT-USA-GRID-DPA-2022, EVT-USA-GRID-IIJA-2021, EVT-USA-IRA-2022, EVT-USA-JPN-FDI-1982, EVT-USA-JPN-IMP-1974, EVT-USA-JPN-VER-1981, EVT-USA-KOR-ENT-1986, EVT-USA-KOR-FDI-2005, EVT-USA-MEX-NAFTA-1994, EVT-USA-MEX-USMCA-2020).

## K1. Global concentration of mining and refining (IEA, USGS)

Latest year of each source that is not a projection. IEA 2025 is labelled the IEA base-year value (from the base-case table): it is the earliest year column of IEA's 'base case' supply table, and the sheet does not state whether it is actual production or an estimate (these rows carry quality_flag caution). USGS 2025 is mine production as published. Shares are of the table's own published world total. IEA lists the largest countries plus 'rest of world'; USGS lists more countries plus 'other countries'.

| Mineral | Measure | Stage | Year | Largest | Three largest (ids) | US | World total |
|---|---|---|---|---|---|---|---|
| Cobalt | Mining | S1 | 2025 | COD 65.6% | 83.1% (COD;IDN;RUS) | not listed | 320 |
| Graphite | Mining (natural) | S1 | 2025 | CHN 80.4% | 88.1% (CHN;MDG;MOZ) | not listed | 1,781 |
| Lithium | Mining | S1 | 2025 | AUS 34.4% | 74.8% (AUS;CHN;CHL) | not listed | 302 |
| Nickel | Mining | S1 | 2025 | IDN 62.7% | 78.7% (IDN;PHL;RUS) | not listed | 4,207 |
| Cobalt | Refining | S2 | 2025 | CHN 75.6% | 86.8% (CHN;FIN;CAN) | not listed | 238 |
| Graphite | Battery grade | S2 | 2025 | CHN 94.4% | 98.8% (CHN;JPN;IDN) | 0.58% | 2,266 |
| Lithium | Refining | S2 | 2025 | CHN 73.7% | 94.9% (CHN;CHL;ARG) | 0.43% | 319 |
| Nickel | Refining | S2 | 2025 | IDN 45.1% | 79.5% (IDN;CHN;CAN) | not listed | 3,729 |
| Cobalt | Mine production | S1 | 2025 | COD 74.2% | 90.9% (COD;IDN;RUS) | 0.10% | 310,000 |
| Graphite | Mine production | S1 | 2025 | CHN 77.8% | 86.4% (CHN;MDG;TZA) | 0.00% | 1,800,000 |
| Lithium | Mine production | S1 | 2025 | AUS 31.7% | 72.4% (AUS;CHN;CHL) | withheld_disclosure | 290,000 |
| Manganese | Mine production | S1 | 2025 | ZAF 38.0% | 73.0% (ZAF;GAB;GHA) | 0.00% | 20,000 |
| Nickel | Mine production | S1 | 2025 | IDN 66.7% | 78.7% (IDN;PHL;RUS) | 0.26% | 3,900,000 |

World totals are in the indicator's unit (IEA: kt as published; USGS: metric tons of content, manganese thousand metric tons, natural graphite gross weight). USGS three-largest share, first to last year: cobalt 89.1% (2024) to 90.9% (2025); graphite 91.2% (2024) to 86.4% (2025); lithium 77.9% (2024) to 72.4% (2025); manganese 73.4% (2024) to 73.0% (2025); nickel 77.3% (2024) to 78.7% (2025).

**Projection (modeled), IEA base case 2040** (`K1c`, `K1d`): Cobalt mining: largest COD 44.0%, three largest 81.6%; Graphite mining (natural): largest CHN 54.3%, three largest 80.8%; Lithium mining: largest CHN 31.1%, three largest 68.2%; Nickel mining: largest IDN 73.4%, three largest 84.3%; Cobalt refining: largest CHN 77.6%, three largest 88.7%; Graphite battery grade: largest CHN 90.4%, three largest 96.4%; Lithium refining: largest CHN 65.8%, three largest 85.7%; Nickel refining: largest IDN 50.0%, three largest 82.2%. The base case weights operating and announced projects by their probability of coming online; it is not a forecast of shares.

IEA's workbook has no year before its 2025 base-year column, so IEA gives no time path before the projection years; the time path available is USGS 2024-2025 and the IEA projection years.

Source: IEA (2024), Critical Minerals Data Explorer, IEA, Paris https://www.iea.org/data-and-statistics/data-tools/critical-minerals-data-explorer (Critical Minerals Dataset 2026 workbook), CC BY 4.0; shares computed by OSI. Source: USGS Mineral Commodity Summaries 2026 (public domain); shares computed by OSI.

## K2. US imports by stage, 2013-2025 (Census)

General imports, USD current, all HS6 codes of the stage. FTA partners: the 20 US FTA partners in force listed in `data/reference/economic_security_agreements.csv` (AUS, BHR, CAN, CHL, COL, CRI, DOM, GTM, HND, ISR, JOR, KOR, MAR, MEX, NIC, OMN, PAN, PER, SGP, SLV). No allied or other grouping is applied.

| Stage | Imports 2013 | Imports 2025 | China share 2013 | China share 2025 | FTA-partner share 2025 | Top 3 partners 2025 |
|---|---|---|---|---|---|---|
| S1 Mining and extraction | $0.30 bn | $0.31 bn | 9.8% | 15.1% | 28.6% | GAB 17.9%, CAN 15.8%, CHN 15.1% |
| S2 Refining and conversion | $0.71 bn | $1.15 bn | 19.5% | 7.9% | 35.1% | CAN 13.3%, ARG 8.3%, CHN 7.9% |
| S3 Components and materials | $1.97 bn | $5.92 bn | 24.1% | 21.4% | 28.5% | CHN 21.4%, KOR 19.6%, JPN 10.0% |
| S4 Cell manufacturing | $2.09 bn | $20.36 bn | 34.0% | 57.6% | 13.9% | CHN 57.6%, JPN 15.1%, KOR 11.1% |
| S6 End uses (EV, storage) | n/a | $24.08 bn | n/a | 0.5% | 45.2% | MEX 35.1%, DEU 22.6%, JPN 21.8% |
| S7 Recycling and recovery | $0.69 bn | $0.67 bn | 1.0% | 2.5% | 29.1% | ZAF 24.2%, GBR 16.6%, CAN 13.3% |
| S8 Production equipment | $3.22 bn | $5.25 bn | 14.8% | 6.2% | 33.4% | MEX 16.4%, DEU 13.6%, JPN 8.3% |

Battery-specific codes only (China's share, first year with data to 2025): S3 Components and materials 21.0% (2013) to 35.2% (2025); S4 Cell manufacturing 34.0% (2013) to 57.6% (2025); S6 End uses (EV, storage) 0.4% (2017) to 0.0% (2025); S7 Recycling and recovery 0.3% (2022) to 6.5% (2025).
S4's battery-specific codes are not Li-ion only: they are 850750 and 850760, and 850750 (nickel-metal hydride accumulators) was $0.64 bn of US imports in 2025 (3.1% of the S4 battery-specific total of $20.36 bn).
S6's battery-specific codes are the plug-in hybrids (870360, 870370). The codes for vehicles with 'only an electric motor' (870124, 870240, 870380, 870460) are mixed headings, because that wording also takes in fuel-cell and trolley vehicles, so they enter the all-codes rows only.
S2 trade excludes purified/spherical graphite: it has no HS6 line of its own and is declared under 250410 or 380190 (S1 and S3 codes).
Lithium-ion accumulators (850760, S4; cells, modules and packs in one code): US imports $1.67 bn in 2013 and $19.73 bn in 2025; China's share 37.4% and 59.3%.
In 2025, battery-specific codes were 52.7% of the summed value of all stage codes; the rest is broad or mixed headings. Partner rows add up to the published world row (largest absolute gap in 2025: 0 USD).

## K3. Export RCA by stage (Atlas HS92)

Balassa RCA of each stage's meaningful HS92 codes, 2024, for five of the 25 core countries (all 25 and 1995-2024 are in the CSV and the chart):

| Stage | USA | CHN | JPN | KOR | DEU | HS92 codes |
|---|---|---|---|---|---|---|
| S1 Mining and extraction | 0.18 | 0.17 | 0.03 | 0.06 | 0.05 | 5 |
| S2 Refining and conversion | 0.14 | 0.96 | 0.31 | 0.66 | 0.11 | 9 |
| S3 Components and materials | 1.27 | 1.85 | 3.26 | 1.85 | 0.83 | 9 |
| S7 Recycling and recovery | 1.39 | 0.07 | 1.14 | 1.16 | 1.07 | 1 |
| S8 Production equipment | 1.16 | 1.07 | 1.83 | 2.03 | 2.44 | 3 |

Highest RCA among the core countries in 2024: S1 AUS 3.8; S2 IDN 30.0; S3 JPN 3.3; S7 GBR 7.9; S8 DEU 2.4. US RCA, first and last year: S1 0.26 (1995) and 0.18 (2024); S2 0.26 (1995) and 0.14 (2024); S3 0.70 (1995) and 1.27 (2024); S7 1.25 (1995) and 1.39 (2024); S8 1.01 (1995) and 1.16 (2024).
Stages resting on one or two HS92 codes (read as those products, not as the stage): S7 = 750300 (Nickel waste and scrap).
Stages without a meaningful HS92 code are not computed: S4 Cell manufacturing; S5 Modules, packs, BMS; S6 End uses (EV, storage).

## K4. US industry structure for battery-chain NAICS (CBP, ASM)

Latest CBP year 2023. Every NAICS code is broader than its stage, so these rows describe whole industries, never the battery part of them.

| Stage | NAICS | Label | Establishments 2023 | Employment 2023 | ASM shipments (USD thousands), latest |
|---|---|---|---|---|---|
| S1 | 21223 | Copper, nickel, lead and zinc mining (5-digit; continuous across NAICS 1997-2022) | 61 | 16,844 | none |
| S1 | 212230 | Copper, nickel, lead and zinc mining (NAICS 2017/2022; = 212231+212234) | 61 | 16,844 | none |
| S1 | 212234 | Copper ore and nickel ore mining (NAICS 1997-2012; CBP 1998-2016) | none in 2023 | none in 2023 | none |
| S1 | 21229 | Other metal ore mining (5-digit; continuous across NAICS 1997-2022) | 58 | 3,719 | none |
| S1 | 212290 | Other metal ore mining (NAICS 2022; = 212291+212299) | none in 2023 | none in 2023 | none |
| S1 | 212299 | All other metal ore mining (NAICS 1997-2017; residual metal ores) | 34 | 3,405 | none |
| S1 | 21239 | Other nonmetallic mineral mining and quarrying (5-digit; continuous across NAICS 1997-2022) | 236 | 10,238 | none |
| S1 | 212390 | Other nonmetallic mineral mining and quarrying (NAICS 2022; = 212391+212392+212393+212399) | none in 2023 | none in 2023 | none |
| S1 | 212393 | Other chemical and fertilizer mineral mining (NAICS 1997-2017; lithium minerals with barite, fluorspar, sulphur and others) | 48 | 2,798 | none |
| S1 | 212399 | All other nonmetallic mineral mining (NAICS 1997-2017; natural graphite with other minerals) | 157 | 2,876 | none |
| S1 | 213114 | Support activities for metal mining | 224 | 5,325 | none |
| S1 | 213115 | Support activities for nonmetallic minerals (except fuels) mining | 207 | 3,377 | none |
| S2 | 325180 | Other basic inorganic chemical manufacturing (NAICS 2012+; lithium, nickel, cobalt and manganese compounds among many) | 705 | 41,447 | 32,644,428 (2021) |
| S2 | 327992 | Ground or treated mineral and earth manufacturing | 275 | 10,279 | 4,026,941 (2021) |
| S2 | 331410 | Nonferrous metal (except aluminum) smelting and refining (NAICS 2012+) | 112 | 8,755 | 15,905,105 (2021) |
| S2 | 335991 | Carbon and graphite product manufacturing (graphite electrodes dominate; synthetic graphite) | 179 | 9,844 | 3,733,914 (2021) |
| S3 | 325180 | Other basic inorganic chemical manufacturing (NAICS 2012+; lithium, nickel, cobalt and manganese compounds among many) | 705 | 41,447 | 32,644,428 (2021) |
| S3 | 325199 | All other basic organic chemical manufacturing (cited for electrolyte solvents) | 894 | 77,304 | 81,840,318 (2021) |
| S3 | 325211 | Plastics material and resin manufacturing (cited for PVDF and other binders) | 1,285 | 88,827 | 99,971,314 (2021) |
| S3 | 325998 | All other miscellaneous chemical product and preparation manufacturing | 1,319 | 42,583 | 24,336,194 (2021) |
| S3 | 326113 | Unlaminated plastics film and sheet (except packaging) manufacturing (cited for separators) | 418 | 34,245 | 15,821,830 (2021) |
| S3 | 327992 | Ground or treated mineral and earth manufacturing | 275 | 10,279 | 4,026,941 (2021) |
| S3 | 331315 | Aluminum sheet, plate and foil manufacturing | 80 | 18,025 | 18,273,722 (2021) |
| S3 | 331318 | Other aluminum rolling, drawing and extruding (NAICS 2012+; listed beside 331315, not cited by the extension mapping) | 227 | 30,004 | 13,419,665 (2021) |
| S3 | 331420 | Copper rolling, drawing, extruding and alloying (NAICS 2012+; incl. foil) | 211 | 25,555 | 32,081,836 (2021) |
| S3 | 332119 | Metal crown, closure and other metal stamping (except automotive) (NAICS 2012+; cited for cell cans and casings) | 1,094 | 45,585 | 12,591,023 (2021) |
| S3 | 332439 | Other metal container manufacturing | 252 | 10,127 | 3,926,407 (2021) |
| S3 | 335911 | Storage battery manufacturing | 229 | 32,169 | 7,804,886 (2021) |
| S3 | 335991 | Carbon and graphite product manufacturing (graphite electrodes dominate; synthetic graphite) | 179 | 9,844 | 3,733,914 (2021) |
| S4 | 335910 | Battery manufacturing (NAICS 2022; = 335911+335912) | none in 2023 | none in 2023 | none |
| S4 | 335911 | Storage battery manufacturing | 229 | 32,169 | 7,804,886 (2021) |
| S4 | 335912 | Primary battery manufacturing (NAICS 1997-2017; boundary of 335911, merged into 335910 in 2022) | 96 | 7,554 | 2,326,013 (2021) |
| S7 | 325180 | Other basic inorganic chemical manufacturing (NAICS 2012+; lithium, nickel, cobalt and manganese compounds among many) | 705 | 41,447 | 32,644,428 (2021) |
| S7 | 331492 | Secondary smelting, refining and alloying of nonferrous metal (except copper and aluminum) | 187 | 9,490 | 7,233,721 (2021) |
| S7 | 423930 | Recyclable material merchant wholesalers (scrap collection and trading) | 7,744 | 106,002 | none |
| S7 | 562920 | Materials recovery facilities | 1,399 | 25,328 | none |
| S8 | 333249 | Other industrial machinery manufacturing (incl. robots) | 1,516 | 45,516 | 15,541,255 (2021) |
| S8 | 333994 | Industrial process furnace and oven manufacturing (cited for electrode dryers and kilns) | 319 | 11,055 | 2,560,638 (2021) |
| S8 | 334515 | Instrument manufacturing for measuring and testing electricity and electrical signals (cited for formation and test equipment) | 672 | 29,914 | 10,176,381 (2021) |
| S8 | 335999 | All other miscellaneous electrical equipment and component manufacturing | 828 | 40,468 | 14,915,855 (2021) |

Storage battery manufacturing (335911) employment over time: 1998 22,745; 2007 17,653; 2017 22,805; 2023 32,169. Employment cells withheld for disclosure (no value): 21229 2006 (withheld_disclosure); 212299 2002 (withheld_disclosure).

## K5. US facility pipeline by stage (curated)

135 facility records (124 distinct site groups) as of December 2026. Records by stage and status group:

| Stage | operating or ramping | under construction | announced, planned or pre-FID | paused | cancelled | Total |
|---|---|---|---|---|---|---|
| S2 Refining and conversion | 4 | 3 | 14 | 1 | 1 | 23 |
| S3 Components and materials | 28 | 11 | 26 | 6 | 2 | 73 |
| S4 Cell manufacturing | 19 | 8 | 1 | 6 | 4 | 38 |
| S7 Recycling and recovery | 1 | 0 | 0 | 0 | 0 | 1 |

Records by owner HQ (a joint venture counts once under each HQ; NAATBatt rows give HQ country only):

- S2 Refining and conversion: USA 16, AUS 5, CAN 4, NOR 2
- S3 Components and materials: USA 37, KOR 11, CHN 7, (not stated) 3
- S4 Cell manufacturing: KOR 16, USA 16, CHN 5, JPN 4
- S7 Recycling and recovery: USA 1

Published cell nameplate (S4, GWh/yr), summed within one unit and one licence class only, as in `K5c` (GCIM-linked figures, whose redistribution terms are unsettled, are never added to unlinked ones, so no single total is given): operating or ramping: GCIM-linked (terms unsettled) 482 GWh/yr (17 of 17 records with a figure), no GCIM link 3.05 GWh/yr (2 of 2 records with a figure); under construction: GCIM-linked (terms unsettled) 239 GWh/yr (7 of 7 records with a figure), no GCIM link 3 GWh/yr (1 of 1 records with a figure); announced, planned or pre-FID: no GCIM link 5.5 GWh/yr (1 of 1 records with a figure); paused: GCIM-linked (terms unsettled) 90 GWh/yr (3 of 3 records with a figure), no GCIM link 39 GWh/yr (3 of 3 records with a figure); cancelled: no GCIM link 72 GWh/yr (4 of 4 records with a figure). 57 records carry a GCIM-linked capacity or id, and 128 need the NAATBatt notice when published.

NAATBatt rows: NAATBatt International and the National Laboratory of the Rockies (formerly NREL) for the U.S. Department of Energy, Lithium-Ion Battery Supply Chain Database, current as of 22 September 2026. Credit: NAATBatt International; National Laboratory of the Rockies (NLR); Alliance for Sustainable Energy; U.S. Department of Energy.

## K6. Patents by stage (USPTO)

The battery-stage CPC overlay was built on 2026-12-22 from the module's patent extract (`counts_battery_stage_*` normalized tables; the overlay writes no observations). Grants by grant year; a patent counts once in each stage whose scopes it touches.

| Stage | Grants 2001-05 | US frac. share 2001-05 | Grants 2011-15 | US frac. share 2011-15 | Grants 2021-25 | US frac. share 2021-25 |
|---|---|---|---|---|---|---|
| S2 Refining and conversion | 383 | 40.1% | 751 | 27.2% | 1,488 | 26.4% |
| S3 Components and materials | 2,752 | 38.4% | 6,153 | 24.9% | 14,059 | 26.5% |
| S4 Cell manufacturing | 1,805 | 32.3% | 5,450 | 23.5% | 13,566 | 25.7% |
| S5 Modules, packs, BMS | 2,138 | 45.7% | 7,244 | 32.2% | 18,159 | 31.2% |
| S6 End uses (EV, storage) | 357 | 37.4% | 1,967 | 30.5% | 5,370 | 40.9% |
| S7 Recycling and recovery | 27 | 25.6% | 87 | 34.1% | 422 | 32.9% |
| S8 Production equipment | 50 | 50.5% | 129 | 33.0% | 1,075 | 17.6% |

Any battery-stage scope: 7,891 grants in 2025 (US fractional share 26.2%; at least one US inventor on 27.6%), against 1,110 in 2001 (US share 46.0%).

## K7. Events by stage

| event_id | start_date | stages | suitability | name |
|---|---|---|---|---|
| EVT-IDN-NIO-2020 | 2020-01-01 | S1 | descriptive_benchmark | Indonesia nickel ore export ban (MEMR Regulation 11/2019, in force from January 2020) |
| EVT-ZWE-LIO-2022 | 2022-12-20 | S1 | descriptive_benchmark | Zimbabwe lithium export restrictions: raw ore ban (2022), suspension and quotas (2026), planned concentrate ba |
| EVT-CHN-GRA-2023 | 2023-12-01 | S1, S2, S3 | descriptive_benchmark | China export licensing of graphite items (MOFCOM-GAC Announcement 2023 No. 39, effective December 2023) |
| EVT-COD-COB-2025 | 2025-02-22 | S1, S2 | descriptive_benchmark | DR Congo cobalt export suspension (February 2025) and export quota system (from October 2025) |
| EVT-USA-PFE-2025 | 2025-07-04 | S2, S3, S4, S5, S6 | unclear | US prohibited-foreign-entity rules for the 45X battery and critical-mineral credits and 48E storage, and termi |
| EVT-CHN-BTE-2025 | 2025-07-15 | S1, S2, S3 | neither | China adds cathode-preparation and lithium extraction and refining technologies to its technology export contr |
| EVT-CHN-BAT-2025 | 2025-10-09 | S3, S4, S8 | neither | China export controls on high-energy lithium batteries, cathode precursors, graphite anode material, battery e |
| EVT-USA-CHN-AAM-2026 | 2026-02-11 | S3 | descriptive_benchmark | US antidumping and countervailing duty investigations of active anode material (graphite) from China end witho |
| EVT-USA-DPA-2026 | 2026-07-30 | S7 | neither | US Defense Production Act determination and DPAS allocation order on recoverable critical minerals: black mass |

Untagged events (no stage inferred): EVT-AUS-EXIT-2013, EVT-CHN-JV-1994, EVT-CHN-JVL-2018, EVT-CHN-NEV-2009, EVT-CHN-USA-TSL-2019, EVT-CHN-WTO-2001, EVT-EUU-CHN-CVD-2023, EVT-USA-CHN-301-2018, EVT-USA-CHN-301-2024, EVT-USA-GRID-232STL-2018, EVT-USA-GRID-232STL-2025, EVT-USA-GRID-232XFMR-2020, EVT-USA-GRID-CHN301-2018, EVT-USA-GRID-DOEDT-2024, EVT-USA-GRID-DPA-2022, EVT-USA-GRID-IIJA-2021, EVT-USA-IRA-2022, EVT-USA-JPN-FDI-1982, EVT-USA-JPN-IMP-1974, EVT-USA-JPN-VER-1981, EVT-USA-KOR-ENT-1986, EVT-USA-KOR-FDI-2005, EVT-USA-MEX-NAFTA-1994, EVT-USA-MEX-USMCA-2020. Several of these bear on batteries (for example the IRA and the 2024 Section 301 increases) but carry no `affected_stages` field.

## Method

- **Stages.** Activities: own `stage` field (BSC-01..18) or `stage_coverage` (ACT, BES) in `extension_battery_supply_chain.yml`. HS6: `stage_id` in `battery_chain_hs6.csv` (each code in one stage). NAICS: `module.yml` battery_chain `stages`, plus module industries cited by a BSC activity, plus 335911/335910 at S4 (`K4_naics_stage_map.csv` gives the rule per row). CPC: `stage_id` of the battery_stage scope set. Facilities: the curated primary `stage`. Minerals: IEA mining blocks and USGS mine production at S1, IEA refining and battery-grade blocks at S2. Events: `affected_stages`.
- **Shares** use only values whose status carries a number (reported, zero, estimated_by_source). Withheld, not-available and not-listed cells stay NA with their status. No value is imputed.
- **Trade** is Census general imports (GEN_VAL_YR) by HS6 and partner; China = CHN only. Stage values sum the stage's codes and are split by code specificity so mixed headings stay visible.
- **RCA** = (country's exports of the stage's HS92 codes / its total exports) / (world exports of those codes / world total exports), Atlas HS92. Only HS92 equivalents marked `hs92_meaningful = yes`; an HS92 code standing for two HS6 codes of one stage is counted once.
- **Patents**: sum of fractional inventor counts = patents in the stage; US share = US fractional count / patents (also given as the share with at least one US inventor).

## Caveats

- **Mixed HS headings.** 26 of 58 codes are marked broad and 24 mixed heading; only 8 are battery-specific. Stage trade values and RCA describe these codes, not battery trade. Lithium concentrate sits in 253090 (minerals n.e.s.); pCAM in 285390 (inorganic compounds n.e.s.); LiPF6 in 282690; cathode material in 284190/284290 residuals; foils in general copper and aluminium foil codes; equipment codes are generic (dryers, calenders, welding, test instruments). Cells, modules and packs share 850760, so S4 and S5 cannot be separated in trade, and S5 has no code.
- **HS revisions.** Census years use HS2012 (2013-16), HS2017 (2017-21) and HS2022 (2022+). Battery waste (8549.13-19) exists only from 2022 (854810 before, which also held primary-cell and lead waste); 285300 became 285390 in 2017; EV codes start in 2017 (870360-80, 870240) or 2022 (870124, 870460). Stage series change composition at these breaks; `n_codes_with_value` and `codes_with_value` show it.
- **HS92 mapping.** Atlas data are HS92. S4 (850760 -> 850780, all other accumulators), S6 (EV codes -> all-vehicle codes) and the battery-waste codes have no meaningful HS92 equivalent, so K3 omits them. 'Weak' equivalents (residual headings) are excluded too.
- **NAICS breadth.** Each NAICS code is broader than its stage (212393 lithium with barite, fluorspar and sulphur; 325180 all other basic inorganic chemicals; 562920 all materials recovery; 333249 all other industrial machinery). Codes appear under several stages; never sum across stages or NAICS versions (5-digit parents and their 6-digit children are both listed in S1). Codes without CBP observations (212290, 212390, 335910) are NAICS 2022 codes or ended with an earlier revision; the latest CBP year in the store (2023) is on NAICS 2017. ASM covers manufacturing only (no mining, wholesale or waste codes); its latest year in the store is 2021.
- **AI-drafted mappings.** The BSC activities, their requirements, the new capability CAP-PRO-010 and seven manifestations, the HS6 stage list, the CPC battery-stage scopes, the IEA block-to-stage map, the NAICS stage tags and the events' stage tags are DRAFT (AI-drafted, not reviewed by a domain expert). The counts in K0 describe the registry, not US capability.
- **Licences.** IEA Critical Minerals Dataset 2026: CC BY 4.0, cited as the workbook's Notice sheet asks (IEA (2024), Critical Minerals Data Explorer, IEA, Paris https://www.iea.org/data-and-statistics/data-tools/critical-minerals-data-explorer); shares computed by OSI. USGS Mineral Commodity Summaries 2026 data release: public domain. Census trade: public domain. Atlas HS92: CC0 1.0 (citation requested). PatentsView: CC BY 4.0. (Licences as recorded in each source fragment.) Facilities: NAATBatt rows must keep the NAATBatt/NLR/DOE notice (NAATBatt International and the National Laboratory of the Rockies (formerly NREL) for the U.S. Department of Energy, Lithium-Ion Battery Supply Chain Database, current as of 22 September 2026. Credit: NAATBatt International; National Laboratory of the Rockies (NLR); Alliance for Sustainable Energy; U.S. Department of Energy); GCIM-linked capacities and ids have unsettled redistribution terms and are flagged (`K5c` licence_class). No BNEF, Benchmark or IEA value-added data are used.
- **Coverage gaps that remain.** No stand-alone US mine or concentrator records, no Ni/Co/Mn refining or sulphate plants, no binder or cell-can plants, a single recycling record, and nothing for S1, S5, S6 or S8 in the facility table. No manganese refining table in the IEA workbook and no IEA year before 2025. No mineral data beyond Li, Ni, Co, Mn and natural graphite. Patents are US grants only (home bias) and S1 has no CPC scope. Events before the battery build are untagged. Sub-capabilities carry no classification codes, and the `stage` field is not compiled into `tables/pilot_activities.csv`.
- **Facilities are records, not plants.** Phases and expansions of one site are separate records (`site_group` groups them); statuses are as curated in December 2026 (NAATBatt rows September 2026); capacity units differ and are never converted.

## Sources and reproduction

- Inputs as listed at the top of `scripts/capability_space/diag_battery_chain.R`. Census trade vintage 2026-12-18;2026-12-21.
- This output: `Rscript scripts/capability_space/diag_battery_chain.R`. Helpers: `R/capability_space/cs_battery.R`. Tests: `tests/testthat/test-capability-space-battery.R`.
