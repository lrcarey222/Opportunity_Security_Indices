# Industrial Policy Strength: India, Canada, United Kingdom and Australia decisions for NEIS (methodology 0.9.0, 2026-12-08; answered the same day)

Third batch beyond the US pilot, after Japan and Korea and after Germany, France and Italy. Same treatment: every
"verify" fact checked against sources, the subsidy-value ledgers crosswalked against the records, and every competitive-
position call reviewed. Proposed defaults are **already applied** in `data/reference/industrial_policy/{ind,can,gbr,aus}/`
(positions as `position_source = analyst`, item number in `context_note`); answering **alternative** reverts the item.

Precedents applied without a new item: ownership basis for positions (A1), all-wind basis for wind deployment (C2),
judging a mixed cell on the product the policy targets (C1), dropping programmes that have ended (D1 for Korea's RPS),
geothermal "leader" calls from generic machinery trade read as lagging (B3/B7 for Germany and France), and electrolyser
cells judged on electrolysers (C4).

Effects against the published 0.9.0 run, clean-technology mean strength: India 20.7 -> 20.6, Canada 16.8 -> 16.7, UK
13.3 -> 13.5, Australia 13.0 -> 13.3. Cells classed needed but missing: India 14 -> 14, Canada 12 -> 11, UK 10 -> 10,
Australia 2 -> 2.

## B. Competitive-position overrides (derived call in brackets)

| # | Cell | Proposed | Why | Effect |
|---|---|---|---|---|
| B1 | IND Solar \| Assembly | Contender (lagging) | Module capacity above 100 GW, second only to China | Stays met; strength 69.1 -> 57.9 (production incentives fit a contender less) |
| B2 ★ | IND Wind \| Components, Assembly | Contender (lagging) | One of the largest turbine and blade manufacturing bases outside China | Components partly met -> met (53.7 -> 40.6); Assembly stays needed-missing (7.0) |
| B3 | IND and AUS Green Hydrogen \| Components, Assembly | Lagging (contender) | Electrolysers first-commercial in India; Fortescue cancelled the Gladstone factory in 2025 | Not needed either way; strength rises (India 23-25 -> 32-34) |
| B4 | Geothermal \| Components, Assembly in IND, CAN, GBR, AUS | Lagging (leader or contender) | No geothermal turbine industry; as accepted for Germany and France | None (strength 0) |
| B5 ★ | CAN Nuclear \| Refining, Assembly | Contender (lagging) | Cameco conversion and fuel fabrication; CANDU exports and the Darlington SMR | Assembly needed-missing -> partly met (34.9 -> 27.0); Refining stays needed-missing (0) |
| B6 | GBR Batteries \| Assembly | Lagging (absent) | AESC Sunderland at scale, second plant ramping | Not needed -> security-led; strength 37.7 -> 44.0 |
| B7 | GBR Wind \| Components | Lagging (absent) | Siemens Gamesa Hull blades, SeAH Teesside monopiles | Stays needed-missing |
| B8 | AUS Wind \| Extraction | Contender (lagging) | Lynas, the largest rare-earth producer outside China | Not needed either way |

All other derived positions were reviewed and kept.

## D. Record changes

| # | Change | Proposed | Effect |
|---|---|---|---|
| D1 | Eight ledger programmes missing: India's Solar Power (Grid) programme (solar parks, CPSU domestic-content scheme), DAE nuclear R&D and coal exploration; Canada's SREPs and Clean Fuels Fund; the UK Net Zero Innovation Portfolio and Faraday Battery Challenge; Australia's Regional Hydrogen Hubs | Add all eight | Small (stronger instruments already cover the cells); India Nuclear Recovery 0 -> 2.5, UK Batteries Recovery 0 -> 2.1 |
| D2 ★ | Canada 2026 changes: the 100% Chinese EV surtax was replaced on 1 Mar 2026 by a 49,000-vehicle quota at the MFN tariff; repeal of the EV Availability Standard proposed (Aug 2026); iZEV replaced by the EV Affordability Program (Feb 2026, CAD 2.3bn); Clean Electricity ITC enacted Mar 2026; first Building Canada Act listings Oct 2026 | Records updated (EV measure status revised; EV rebate back in force) | Small |
| D3 ★ | Australia legal-basis corrections: Capacity Investment Scheme now statutory (2025 amendment to the Climate Change Act); Critical Minerals Strategic Reserve legislated (April 2026); Green Aluminium Production Credit not legislated; copper not eligible for the critical-minerals production credit; Hydrogen Headstart about AUD 3bn; refinery payment extended to 2030 | Corrected | Wind Deployment 70.9 -> 72.5, Batteries Refining 44.7 -> 46.2, Grid Refining 32.9 -> 30.6 |

## E. Fact checks

| Set | Claims | Confirmed | Partly | Corrected | Unverifiable |
|---|---|---|---|---|---|
| India | 8 | 7 | 0 | 1 | 0 |
| Canada | 10 | 5 | 2 | 3 | 0 |
| United Kingdom | 3 | 3 | 0 | 0 | 0 |
| Australia (incl. 2 context sentences) | 17 | 4 | 7 | 6 | 0 |

Verdicts and sources in `{ind,can,gbr,aus}/fact_checks.csv`. Several Indian (PIB) and Australian (industry.gov.au)
pages refused automated access; those rows rest on mirrors, search summaries or press, as their notes say.

## NEIS answers (2026-12-08), applied

All 11 items accepted (B1-B8, D1-D3). Scores are those reported above; the overridden cells' `context_note` now reads
"Position accepted by NEIS 2026-12-08 (item)", every context in the four sets reads "Reviewed 2026-12-08", and records
carry `record_status: source_checked`.
