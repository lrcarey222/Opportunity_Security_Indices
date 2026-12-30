# Industrial Policy Strength: corrections to the Canadian records (2026-12-28; draft for NEIS review)

The Canadian Institutional Atlas flagged 67 points in the records, plus technology and stage tags
(`institutional_atlas/can/IPS_CORRECTIONS_RECOMMENDED.md`). Each was read again at its source by one AI agent, and a second
agent tried to prove the finding wrong. A third compared the edits with those results. No researcher has checked them. The
corrections below are **already applied** in `data/reference/industrial_policy/can/`; sources are in `fact_checks.csv`. Of 49
records, 46 changed, some only in name or note. The method is unchanged.

**Main result: Canada scores higher.** Mean strength rises from 16.0 to 19.5 and mean intensity from 31.0 to 41.2 (0 to 100).
The old records missed cells that the laws and award lists name. The manufacturing tax credit (C1) alone accounts for 1.5 of
the 3.5 points of strength. Canada was checked line by line, and most other countries were not, so part of its rise against
them may come from closer reading rather than stronger policy.

## Applied

★ moves a strength score by more than 3 points.

### Tax credits, carbon and climate rules

| # | Record | Change | Basis |
|---|---|---|---|
| C1 ★ | CAN-CTM-ITC | Twelve cells added: EV Assembly (high); Wind Extraction and Refining, Grid Refining, Nuclear Refining and Assembly, Geothermal Components and Assembly, Green Hydrogen Components and Assembly, Batteries and EV Recovery (medium). Nuclear Components and Grid Extraction low -> medium. Years left 7 -> 9 | Income Tax Act s127.49; Regulations s5202 |
| C2 | CAN-CLEAN-TECH-ITC | Dates written out; value unchanged | Act s127.45 |
| C3 ★ | CAN-CLEAN-ELECTRICITY-ITC | Solar, Geothermal and Gas Deployment added; gas only with carbon capture, low confidence | Act s127.491 |
| C4 | CAN-CLEAN-H2-ITC | Name covers all routes; ends by scheduled taper; years left 9 | Act s127.48; Bill C-31 |
| C5 | CAN-CCA-CLEAN-ENERGY | EV and Green Hydrogen Deployment added; Batteries Deployment low -> medium; class 43.2 is only for property acquired before 2025 | Regulations, Schedule II |
| C6 | CAN-CMETC | Green Hydrogen Extraction added (platinum-group metals); Nuclear Extraction low -> medium; ends 31 March 2027 | Act s127(9) |
| C7 | CAN-CARBON-PRICING | New price path to 2040, repeal of the consumer charge, Saskatchewan pause. Tags unchanged | Statutes; environment department |
| C8 | CAN-COAL-PHASEOUT | Main regulation cited; coverage "majority", because two provinces have their own terms; reversal risk medium | Orders for Saskatchewan and Nova Scotia. Risk level is a judgement |
| C9 | CAN-METHANE, CAN-ALBERTA-TIER, CAN-CLEANBC-INDUSTRY-FUND | Names corrected; Alberta grants reach Gas Recovery directly (was indirect) | Regulations; Alberta and BC pages |

### Banks, funds and company support

| # | Record | Change | Basis |
|---|---|---|---|
| C10 ★ | CAN-CIB | Rare-earth refining direct -> indirect: the loan prepares sites. Minerals, wind, solar, storage, hydrogen and gas loans added | Bank's project list to March 2026 |
| C11 | CAN-CANADA-GROWTH-FUND | Magnet recycling, EV chargers and storage added; rare-earth refining indirect | Fund's third-quarter 2026 report |
| C12 | CAN-SIF-EV-SUPPLY-CHAIN | Rare-earth refining removed: the award was for scandium. Mangrove moved to C13 | Fund's project list |
| C13 ★ | CAN-CRITICAL-MINERALS-PROGRAMS | Rare-earth separation, transmission to mines and recycling added; Batteries Refining low -> medium | Federal backgrounders. Several awards are conditional |
| C14 ★ | CAN-GRID-EQUIPMENT-SUPPORT | Electric Grid Components added: transformer pressboard plant, CAD 30m | Federal release, 16 October 2026 |
| C15 ★ | CAN-ONTARIO-CRITICAL-MINERALS-PROCESSING-FUND | Run by Invest Ontario; Grid Refining added at low confidence | Ontario release. The tag is a judgement |
| C16 | CAN-BATTERY-PRODUCTION-SUBSIDIES, CAN-QUEBEC-BATTERY-MINERALS, CAN-ALUMINIUM-SUPPORT, CAN-STEEL-PIPE-SUPPORT | Names and notes. E-One Moli's federal award was ended; Volkswagen's start moved to 2029 | Federal releases; press for Volkswagen and Stellantis, seen in search results only |

### Nuclear, major projects, oil and gas

| # | Record | Change | Basis |
|---|---|---|---|
| C17 | CAN-NUCLEAR-EXPORT-FINANCE | In force -> announced: the CAD 3bn for Romania is an offer. Date 19 September 2023 | Federal release. No signed loan found to the end of 2024 |
| C18 ★ | CAN-SMR-SUPPORT | Nuclear Recovery added: research on waste and used fuel | Programme releases |
| C19 | CAN-DARLINGTON-SMR | Canada Growth Fund and Ontario equity and the 2026 guarantee named | Prime Minister's release |
| C20 ★ | CAN-BUILDING-CANADA-ACT | Third listed project named; Grid Extraction and Nuclear Recovery added; Oil Assembly and Grid Deployment raised | Act, Schedule 1; project list |
| C21 ★ | CAN-INDIGENOUS-LOAN-GUARANTEES | Nuclear Deployment added; grid and gas raised to high | Finance department releases |
| C22 | CAN-PIPELINE-SUPPORT, CAN-LNG-SUPPORT, CAN-EDC-OIL-GAS | Names, owners and dates. The Trans Mountain bank guarantee ended in 2024; federal grants for two LNG plants named | Government and export-credit reports |
| C23 ★ | CAN-BC-MAJOR-PROJECTS | Rests on a law of 2025. Wind low -> high; grid low -> medium; Solar Deployment added | SBC 2025 c. 12 |
| C24 | CAN-ONTARIO-BILL5, CAN-PROVINCIAL-RPS, CAN-PROVINCIAL-H2 | Names and notes | Provincial law and releases |

### Vehicles, trade and other

| # | Record | Change | Basis |
|---|---|---|---|
| C25 ★ | CAN-CHINA-EV-SURTAX | Since March 2026 this is an import quota, not a price wedge. Batteries Assembly removed | SOR/2026-32. The stringency level is a judgement |
| C26 | CAN-AUTO-REMISSION, CAN-ZETF | EV Assembly medium -> low: neither is aimed at electric vehicles or bus makers | Orders; fund page |
| C27 | CAN-ZEV-MANDATES, CAN-IZEV, CAN-ZEVIP | Names, amounts and dates | Canada Gazette; federal and provincial releases |
| C28 | CAN-ADCVD-CABLES | Final since November 2026. Grid Assembly removed: the goods are building wire | Border agency |
| C29 | CAN-ADCVD-TRANSFORMERS, CAN-ADCVD-OCTG-PIPE, CAN-ADCVD-SILICON-METAL | Countries, dates and notes. Tags unchanged | Border agency |
| C30 | CAN-SUSTAINABLE-JOBS | Batteries Assembly removed; EV Deployment added as indirect | Fund overview |
| C31 | CAN-NRCAN-RDD, CAN-SREPS | Smart-grid tag low -> medium; note that the recorded value is awards, not the budget | Federal backgrounders |

## Effect on scores

Strength, 0 to 100. Dashboard files are rebuilt on methodology 0.9.0, the published version, so all 19 country sets stay on
one version. Before the edits, the same steps gave the published files again, apart from the time stamp. The table lists every
cell that moves by more than 3 points on either version.

| Cell | Published method (0.9.0) | Current method (0.10.0) | Main items |
|---|---|---|---|
| Batteries Assembly | 50.0 -> 46.6 | 47.3 -> 44.6 | C25 |
| Batteries Recovery | 0.0 -> 10.0 | 0.0 -> 10.0 | C1, C13 |
| Solar Deployment | 21.2 -> 36.2 | 21.2 -> 36.2 | C3, C10, C23 |
| Electric Grid Refining | 0.0 -> 12.2 | 9.5 -> 15.1 | C1, C15 |
| Electric Grid Components | 0.0 -> 16.3 | 0.0 -> 19.6 | C14 |
| Electric Vehicles Refining | 17.6 -> 21.7 | 14.1 -> 16.2 | C10 to C13 |
| Electric Vehicles Assembly | 35.1 -> 44.9 | 37.9 -> 49.5 | C1 |
| Electric Vehicles Deployment | 37.2 -> 40.0 | 32.0 -> 40.0 | C5 |
| Electric Vehicles Recovery | 0.0 -> 15.3 | 0.0 -> 12.3 | C1, C11, C13 |
| Wind Extraction | 10.0 -> 12.7 | 5.0 -> 10.7 | C1, C10, C13 |
| Wind Refining | 17.6 -> 21.7 | 14.1 -> 16.2 | C1, C10 to C13 |
| Wind Deployment | 36.0 -> 42.6 | 45.2 -> 50.2 | C10, C23 |
| Nuclear Refining | 0.0 -> 16.2 | 0.0 -> 18.0 | C1 |
| Nuclear Assembly | 27.0 -> 39.5 | 35.0 -> 41.6 | C1 |
| Nuclear Deployment | 36.3 -> 41.2 | 34.8 -> 38.8 | C21 |
| Nuclear Recovery | 0.0 -> 19.4 | 0.0 -> 16.4 | C18, C20 |
| Gas Extraction | 18.3 -> 19.3 | 10.5 -> 15.2 | C10 |
| Gas Deployment | 0.0 -> 7.2 | 0.0 -> 10.8 | C3 |
| Geothermal Components | 0.0 -> 10.2 | 0.0 -> 10.4 | C1 |
| Geothermal Assembly | 0.0 -> 21.7 | 0.0 -> 22.1 | C1 |
| Green Hydrogen Extraction | 0.0 -> 6.1 | 0.0 -> 4.1 | C6 |
| Green Hydrogen Components | 0.0 -> 18.3 | 0.0 -> 22.6 | C1 |
| Green Hydrogen Assembly | 7.8 -> 18.3 | 6.7 -> 22.6 | C1 |
| **Mean of all 66 cells** | **16.0 -> 19.5** | **16.3 -> 19.9** | |

The ★ marks and the items named are read from the edits, not measured one by one; only C1 was tested alone.

Two competitiveness classes change on the published method: Nuclear Refining from "needed but missing" to "partly met", and
Nuclear Assembly from "partly met" to "met". Both rest on the manufacturing tax credit: without C1 they go back. On the current
method only Nuclear Refining changes. Nuclear Refining is the weaker of the two: the regulations name nuclear fuels and heavy
water, but not conversion or enrichment.

Coal Deployment falls in intensity (45.0 -> 33.8), and its label goes from "Heavy support, weak fit" to "Light support", because
the federal rules do not cover two provinces.

## Checked and left as it is

- **Stage definitions, not errors.** Battery cells and pipelines count as Assembly, silicon metal as Solar Refining, and hydrogen
  from gas with carbon capture as clean hydrogen.
- **CAN-DARLINGTON-SMR** stays the only record for the federal bank's and the growth fund's Darlington money, so it is not
  counted twice. Nuclear Assembly stays direct.
- **CAN-QUEBEC-BATTERY-MINERALS.** Lithion recycling is not added: it has been in creditor protection since October 2025.
- **CAN-ONTARIO-CRITICAL-MINERALS-PROCESSING-FUND.** The first award is a non-binding term sheet, so it is not tagged.
- **CAN-CMETC.** Solar is not added.
- **Unchanged records:** CAN-CLEAN-FUELS-FUND, CAN-ICA-CRITICAL-MINERALS, CAN-ADCVD-WIND-TOWERS.

The Canadian Atlas is rebuilt on the new records. It now shows 176 technology and stage tags (was 136). Its own review covered
the old tags, so 47 are marked "not reviewed" there (was 2).

## Open for NEIS

- **LNG plants.** The stage definitions place them in Gas Assembly and Deployment, but the Canadian, US, Russian and Japanese
  records use Gas Refining. Moving only Canada would cut Refining 27.8 -> 0.0 and lift Assembly 38.4 -> 51.9 and Deployment
  7.2 -> 23.1 (0.9.0). It needs one rule for all countries, so it is held.
- **Counting years.** Tax credits here count the years left. Counting the whole life would give 11 or 12 years, and 5 for the
  mineral exploration credit, which now has no value.
- **Direct or indirect.** Support to a plant owner is direct for Darlington and indirect for Britain's Sizewell. Pipelines also
  raise the same question for Oil Extraction.
- **Same depth elsewhere.** Check whether other countries' manufacturing credits were read as widely as C1 before comparing
  them with Canada.
- **Smaller tags.** Building cables under Grid Components (also in the Australian and US sets); platinum-group metals as Green
  Hydrogen Extraction; off-road vehicles in the clean technology credit.
- **Not read.** IEA entry 5963 (NOVA Gas); export-credit lists for 2025 and 2026.
- **Dates to check again.** Saskatchewan's coal terms after 31 December 2026; Bill C-43 before 31 March 2027; the start dates of
  the Building Canada Strong Act; the final federal vehicle rule and Quebec's draft.
- **Country briefs, posture and Country page** are not rebuilt; they stay on the December files until review round 1 closes.
