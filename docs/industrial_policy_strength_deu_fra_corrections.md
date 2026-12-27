# Industrial Policy Strength: corrections to the German and French records (2026-12-27; draft for NEIS review)

The German and French Institutional Atlases flagged 37 technology and stage tags and three facts
(`institutional_atlas/{deu,fra}/IPS_CORRECTIONS_RECOMMENDED.md`). Each open point was read again at its source by one AI
agent, and a second agent tried to prove the finding wrong. No researcher has checked them. The corrections below are
**already applied** in `data/reference/industrial_policy/{deu,fra}/`; sources are in each `fact_checks.csv`. The method is
unchanged.

## Applied

| # | Record | Change | Basis |
|---|---|---|---|
| G1 ★ | DEU-SIEMENS-ENERGY-GUARANTEE | The Siemens Energy guarantee ended in June 2025. The record now rests on KfW's share in Enercon's guarantee facility (August 2026). Electric Grid Assembly removed; Wind Components direct -> indirect | Company notices; KfW. Wind Components is a judgement |
| G2 | DEU-EV-PURCHASE-2026 | Announced -> in force, from 19 May 2026 to the end of 2029 | Funding guideline of 19 May 2026 |
| G3 | DEU-COAL-REGIONS | Coal-region grants reach Batteries Assembly directly (was indirect); Refining and Recovery added | Entries behind the record; official and trade sources |
| G4 | DEU-UNIPER-RESCUE | Gas Extraction removed: Uniper buys gas, it does not produce it | Commission decision SA.103791 |
| G5 ★ | DEU-CCFD | Electric Grid Refining removed: no copper, aluminium or electrical-steel site won in 2024 or 2026. The 2026 round is added | Official lists of winners |
| G6 ★ | DEU-EXPORT-CREDIT-ENERGY | Gas Components -> Gas Assembly: the deals are for turbines and plant | Official list of covered projects |
| G7 | DEU-H2GLOBAL | Green Hydrogen Deployment indirect -> direct, as for JPN-H2-CFD | Hintco |
| G8 | DEU-RAW-MATERIALS-FUND | Start date 2 October 2024 | KfW release, seen in search results only |
| F1 | FRA-ORANO-STATE | Capital increase dated 24 October 2024, not 2025. Nuclear Recovery direct -> indirect: only enrichment is named | Orano. Recovery is a judgement |
| F2 | FRA-EPR2 | EDF authorised the investment on 10 December 2026, subject to Commission approval. Stays "announced" | EDF |
| F3 | FRA-RENEWABLE-TENDERS | Geothermal Deployment removed: the premium closed to geothermal power in August 2021 | Energy regulator (CRE) |
| F4 ★ | FRA-MINING-CODE-REFORM | Geothermal Extraction indirect -> direct | Decree 2025-852 |
| F5 | FRA-NICKEL-NEW-CALEDONIA | Prony Resources added; Batteries Refining indirect -> direct | Budget performance report 2025 |
| F6 | FRA-FDI-SCREENING | Name corrected: the rule covers research and development in listed technologies. Tags unchanged | Treasury report |

★ moves a strength score by more than 3 points.

## Effect on scores

Strength, 0 to 100. The published scores use methodology 0.9.0; the current code is 0.10.0. The dashboard files are rebuilt
on 0.9.0, so all 19 country sets stay on one version.

| Country | Cell | Published method (0.9.0) | Current method (0.10.0) | Item |
|---|---|---|---|---|
| Germany | Electric Grid Assembly | 28.9 -> 20.9 | no change | G1 |
| Germany | Electric Grid Refining | 30.0 -> 25.6 | 26.3 -> 22.6 | G5 |
| Germany | Gas Components | 22.7 -> 17.6 | 23.7 -> 17.6 | G6 |
| Germany | Gas Assembly | 0.0 -> 4.2 | 0.0 -> 5.1 | G6 |
| Germany | Gas Extraction | 2.4 -> 0.0 | 2.9 -> 0.0 | G4 |
| Germany | Wind Components | 37.2 -> 36.5 | no change | G1 |
| Germany | Green Hydrogen Deployment | 72.5 -> 73.0 | no change | G7 |
| France | Geothermal Extraction | 27.1 -> 33.3 | 22.5 -> 35.0 | F4 |
| France | Batteries Refining | 52.7 -> 52.8 | no change | F5 |
| **Germany** | **Mean of all cells** | **15.6 -> 15.3** | **15.8 -> 15.7** | |
| **France** | **Mean of all cells** | **18.4 -> 18.5** | **18.1 -> 18.3** | |

No cell changes its competitiveness class. Support intensity also moves in Germany's battery cells (Refining 53.1 -> 60.8,
Assembly 86.1 -> 88.4, Recovery 64.3 -> 70.7) and in France's Nuclear Recovery (22.9 -> 11.3) and Geothermal Deployment
(36.4 -> 25.2).

Three support labels change on the published method: Germany's Electric Grid Assembly from "Heavy support, covers the needs"
to "Heavy support, weak fit", Germany's Gas Extraction from "Light support" to "No recorded support", and France's Geothermal
Extraction from "Light support" to "Heavy support, covers the needs" (low confidence).

## Checked and left as it is

- **Different stage definitions, not errors.** The IPS records file battery cells and solar modules under Assembly and lithium
  from brine under Geothermal Refining, and judge Coal Deployment as a transition. This settles the flags on
  DEU-NORTHVOLT-BOND, DEU-VULCAN-LITHIUM, FRA-BATTERY-GIGAFACTORY-AID, FRA-C3IV and FRA-SOLAR-MFG, and one each on
  DEU-COAL-REGIONS and DEU-EMOBILITY-BATTERY-RD.
- **Supported by a source.** DEU-LNG-TERMINALS (Gas Assembly), DEU-EMOBILITY-BATTERY-RD (Recovery), DEU-REALLABORE (Batteries),
  DEU-RAW-MATERIALS-FUND (EV Refining), DEU-EXPORT-CREDIT-ENERGY (Grid Assembly), FRA-CEA-ENERGY-RESEARCH (Refining),
  FRA-H2-SUPPORT and FRA-SMR-SUPPORT (Components). The evidence is in the analyst notes; scoring fields are unchanged.
- **Ore definitions.** Batteries and EV Extraction both name nickel, so the French mining and nickel tags stay.
- **FRA-CAPACITY-MECHANISM.** It pays existing reactors, and this cell is judged on new build, so it stays indirect.

## Open for NEIS

- **EPR2 and equipment makers.** The aid goes to EDF's project company; Framatome and Arabelle Solutions are reached through
  EDF's orders. The British Sizewell record maps such cells as indirect, the Canadian Darlington record maps Assembly as
  direct. Setting both to indirect would cut Nuclear Assembly 15.1 -> 10.6 and Components 13.4 -> 9.0 (0.9.0), and Assembly
  would return to "needed but missing", which touches decision B4 of 8 December. Left as direct.
- **Value of the New Caledonia support.** The record holds one loan (EUR 40m). A parliamentary report puts Prony at EUR 560m in
  loans and tax relief; support to Le Nickel is about EUR 995m by our own sum. The value feeds the intensity score.
- **Non-lithium batteries.** Altech and Ore Energy make sodium-chloride and iron-air batteries; Batteries Assembly names
  lithium-ion cells. If they do not count, the coal-region tag rests on one small grant.
- **One record or two.** DEU-SIEMENS-ENERGY-GUARANTEE now describes Enercon. It could become an ended record and a new one.
- **ITA-LNG-FSRU** has Gas Deployment only, while the German terminals also have Assembly.
- **FRA-FDI-SCREENING.** Since December 2023 screening also covers critical raw materials, which could support Batteries
  Extraction and Refining as indirect.
- **Country briefs.** The German and French briefs are not rebuilt here (`scripts/92_export_country_briefs.R`).
