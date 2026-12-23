# Recommended corrections to the IPS Japan records and the Japan subsidy ledger (not applied)

Generated 2026-12-22 from `outputs/institutional_atlas/jpn/tables/v02_ips_comparison.csv` and the research notes in
`data/institutional_atlas/jpn/review_queue/batch_notes/`. The Industrial Policy Strength (IPS) scoring method,
`data/reference/industrial_policy/jpn/records.yml` and the subsidy ledger are unchanged. These are leads for their
maintainers, found by AI agents and not verified by a researcher.

Verdicts: unsupported = no independent evidence found for the mapped cell; reclassified = supported on a different
basis or stage; too_broad = the mapping covers more than the evidence supports.

## Record-level points

- **JPN-STRATEGIC-PRODUCTION-TAX**: the current article is 42-12-6 of the Special Taxation Measures Act, not 42-12-7.
  Per-vehicle credits are 400,000 yen for vehicles with no internal combustion engine (excluding light vehicles) and
  200,000 yen for other qualifying vehicles. Carryforward is four years and the certification window ends 2027-03-31.
- **JPN-ECO-CAR-TAX**: the environmental performance levies were abolished from 2026-04-01 (Act No. 2 of 2026). The
  weight tax exemption for battery electric vehicles runs from 2026-05-01 to 2028-04-30.
- **JPN-ADCVD-EMD**: the duty was extended to 2029-02-25 by Cabinet Order No. 39 of 2024, at 46.5% and 34.3%.
- **JPN-GI-PEROVSKITE, JPN-GI-OFFSHORE-WIND, JPN-GI-HYDROGEN, JPN-GI-AUTO**: the values recorded are project budget
  ceilings, not awards.
- **JPN-GX-ETS**: the mapped cells are not supported by the Act text. The levy covers extraction and import of oil, gas and
  coal from FY2028, and power generators face the burden charge from FY2033.
- **JPN-JOGMEC-UPSTREAM**: the title includes JBIC and NEXI finance, which overlaps JPN-JBIC-NEXI-ENERGY-EXPORTS.
- **JPN-REPROCESSING-FUND**: the base Act is Act No. 48 of 2005. `duration_years: 10` has no basis in the Act read.
- **JPN-NUCLEAR-SUPPLY-CHAIN**: the platform was established on 2023-03-06; its website opened on 2023-09-29.
- **JPN-GX-POWER-SUPPLY-ACT**: "state support for restarts" and "maximum use of nuclear" are not provisions of the Act.
- **JPN-OFFSHORE-WIND-ACT** and **JPN-OFFSHORE-WIND-INDUSTRY-VISION**: the Act was retitled by Act No. 59 of 2025, with
  exclusive economic zone provisions from 2026-04-01. A second vision (August 2025) sets 65% domestic procurement by 2040.
- **JPN-LTDA**: the first auction opened in January 2024, not on 2023-04-01.
- **JPN-OCCTO-MASTER-PLAN**: the plan's own estimate is about 7 trillion yen. The statutory instrument is the wide-area
  grid development plan (Electricity Business Act art. 28-48).
- **JPN-ESPA-INFRA-SCREENING**: electricity was covered from the original 2022 Act; 2024-05-17 is when notification duties
  began.
- **JPN-BATTERY-COLLECTION**: the 2025 amendment's recycled-resource duty covers plastics only.

## Subsidy ledger records filed under the wrong program

The Atlas re-files these records for its own totals through `data/institutional_atlas/jpn/ledger_overrides.csv`, which
lists each record and the reason:

| Ledger policy id | Atlas program | Measure shown | Records |
|---|---|---|---|
| JPN-ECONSEC-BATTERY | JPN-BATTERY-PRODUCTION-BASE-FY2021 | unchanged | 22 |
| JPN-ECONSEC-MINERALS | JPN-JBIC-NEXI-ENERGY-EXPORTS | unchanged | 1 |
| JPN-ECONSEC-MINERALS | JPN-JOGMEC-MINERALS | unchanged | 8 |
| JPN-GI-AUTO | JPN-GI-AUTO | authorized | 2 |
| JPN-GI-HYDROGEN | JPN-GI-HYDROGEN | authorized | 3 |
| JPN-GI-OFFSHORE-WIND | JPN-GI-OFFSHORE-WIND | authorized | 1 |
| JPN-GI-PEROVSKITE | JPN-GI-PEROVSKITE | authorized | 1 |
| JPN-JBIC-NEXI-ENERGY-EXPORTS | JPN-JOGMEC-UPSTREAM | unchanged | 2 |
| JPN-JOGMEC-GEOTHERMAL | JPN-JBIC-NEXI-ENERGY-EXPORTS | unchanged | 3 |
| JPN-JOGMEC-MINERALS | JPN-JBIC-NEXI-ENERGY-EXPORTS | unchanged | 12 |
| JPN-JOGMEC-UPSTREAM | JPN-JBIC-NEXI-ENERGY-EXPORTS | unchanged | 18 |

Two further points are not in the override table. JPN-070 (Goongarrie Hub) is an exploration project, so its stage is
Extraction and not Refining. JPN-069 (black mass pilot) is about 1.2 billion yen on the JOGMEC page and 1.1 billion yen in
the ledger.

## Cell-level verdicts needing review (21 of 100 mapped cells)

| IPS record | Tech | Stage | Verdict | Atlas basis | Review note |
|---|---|---|---|---|---|
| JPN-ECONSEC-BATTERY | Electric Vehicles | Components | reclassified | indirect_enabling | Vehicle cells are battery awards; no EV component award found. |
| JPN-ESPA-INFRA-SCREENING | Electric Grid | Assembly | reclassified | potential_applicability | The rule binds designated operators' procurement of control systems (supply-demand and grid control servers, applications); any effect on grid equipment assembly is through operators' supplier choices, which is an inference. Atlas records direct regulatory coverage of Electric Grid/Deployment. |
| JPN-ESPA-INFRA-SCREENING | Electric Grid | Components | unsupported |  | Specified critical equipment and its constituent equipment (構成設備) are IT control systems (servers, software), not grid hardware components. |
| JPN-GI-HYDROGEN | Green Hydrogen | Assembly | unsupported |  | No documented support for electrolyser or system manufacturing capacity in sources read; projects are R&D and demonstration. |
| JPN-GX-ETS | Gas | Recovery | unsupported |  | No CCS or recovery crediting provision identified in the articles read; implementation guideline not read. |
| JPN-GX-ETS | Green Hydrogen | Deployment | unsupported |  | No hydrogen-specific provision found in the GX Promotion Act; the Hydrogen Act supplementary provisions only call for consistency with the levy and burden charge. |
| JPN-H2-CFD | Green Hydrogen | Assembly | unsupported |  | Grant pays a price gap on supply; no support for equipment manufacturing found. |
| JPN-JBIC-NEXI-ENERGY-EXPORTS | Gas | Assembly | too_broad | observed_use | Evidence found is export finance for gas turbines and generators (recorded at Gas/Components); no separate evidence for Assembly. NIPO ids 134850/134864 not read. |
| JPN-JOGMEC-MINERALS | Electric Grid | Extraction | unsupported |  | No JOGMEC copper award found; the ledger's copper rows under this id are JBIC loans (another institution and program). |
| JPN-LTDA | Geothermal | Deployment | reclassified | formal_eligibility | Eligible but no geothermal award found FY2023-FY2025. |
| JPN-NUCLEAR-SUPPLY-CHAIN | Nuclear | Assembly | reclassified | indirect_enabling | Only construction-skills workforce work found for Assembly; no plant construction support. Recorded as indirect_enabling. |
| JPN-NUCLEAR-SUPPLY-CHAIN | Nuclear | Refining | unsupported |  | IPS note refers to domestic fuel assemblies, which the Atlas places at Components. A FY2023 JNFL feasibility study on uses of uranium enrichment technology (JPY 30m) was found but its subject is unclear; not recorded as Refining coverage. Atlas adds Nuclear/Extraction (uranium exploration, observed use: JOGMEC and Navoiyuran FY2025 payments) and Nuclear/Deployment (workforce, indirect). |
| JPN-OCCTO-MASTER-PLAN | Electric Grid | Assembly | unsupported |  | Plans specify HVDC cables and converters, but demand for equipment makers is an economic effect, not program coverage; no award or support to manufacturers found. |
| JPN-OIL-STOCKPILE | Oil | Deployment | reclassified | indirect_enabling | Supply security for final users; recorded as indirect enabling. |
| JPN-PEROVSKITE-DEPLOYMENT | Solar | Assembly | reclassified | indirect_enabling | Deployment subsidy creates demand; no domestic-content or procurement rule found. Public-building procurement claim not checked. |
| JPN-RARE-METAL-STOCKPILE | Batteries | Refining | reclassified | potential_applicability | Statute covers metallic mineral products; metals held are undisclosed. |
| JPN-RARE-METAL-STOCKPILE | Electric Vehicles | Refining | reclassified | potential_applicability | Statute covers metallic mineral products; metals held are undisclosed. |
| JPN-RARE-METAL-STOCKPILE | Wind | Refining | reclassified | potential_applicability | Statute covers metallic mineral products; metals held are undisclosed. |
| JPN-STRATEGIC-BUFFER-LNG | Gas | Refining | unsupported |  | The program secures LNG cargoes; no support for liquefaction was found. |
| JPN-TSO-REVENUE-CAP | Electric Grid | Assembly | unsupported |  | Utilities' equipment orders are an economic effect; the regulation does not target equipment manufacturing. |
| JPN-TSO-REVENUE-CAP | Electric Grid | Components | unsupported |  | As for Assembly. |
