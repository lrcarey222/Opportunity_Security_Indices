# Industrial Policy Strength: Japan and Korea decisions for NEIS (methodology 0.9.0, 2026-12-08; answered the same day)

Japan and Korea are the first sets taken beyond the US pilot: every "verify" fact checked against sources, the subsidy-value
ledger crosswalked against the records, and every maturity, competitive-position and demand-base call reviewed. The
proposed defaults below are **already applied** in `data/reference/industrial_policy/{jpn,kor}/` (positions as
`position_source = analyst`, with the item number in `context_note`), so the scores reflect them; answering
**alternative** reverts that item. Answer each with **accept**, **alternative** or a comment. Items marked ★ move scores most.

Effects are against the published 0.9.0 run (December 2026 NIPO). Clean-technology mean strength: Japan 17.5 -> 18.0,
Korea 17.1 -> 16.8. Korea's cells classed "needed but missing" (competitiveness gap): 11 -> 8.

## A. Principle

| # | Decision | Proposed default | Alternative | What changes |
|---|---|---|---|---|
| A1 ★ | Competitive position where national firms and domestic output diverge (Korean cell, cathode and tower makers produce mostly abroad) | Ownership-adjusted: use the national firms' world position when they hold a large world share from a home headquarters and mother plants; flag the cell | Territory only: domestic output and exports (the derived 0.6.0 rule) | KOR Batteries Assembly and Components lagging -> contender (required strength 70 -> 45; partly met -> met; strength 49.9 -> 41.5 and 43.4 -> 35.7, because capital grants fit a contender less); KOR Wind Components absent -> lagging (required 85 -> 70) |

## B. Competitive-position overrides (derived call in brackets)

| # | Cell | Proposed | Why | Effect |
|---|---|---|---|---|
| B1 | JPN Gas \| Components | Leader (contender) | MHI led world large gas-turbine orders in 2023-24; trade data miss turbines built for export projects | Not needed either way; strength 4.3 -> 3.5 |
| B2 | JPN Geothermal \| Components | Leader (contender) | Toshiba, MHI and Fuji Electric supplied most installed geothermal turbine capacity | Strength 3.8 -> 3.1 |
| B3 | KOR Batteries \| Assembly | Contender (lagging) | About a fifth of world EV-battery installations (A1) | See A1 |
| B4 | KOR Batteries \| Components | Contender (lagging) | Cathode and separator makers second only to China (A1) | See A1 |
| B5 | KOR Wind \| Components | Lagging (absent) | CS Wind is the largest tower maker, mostly abroad; blades and nacelle parts small (A1) | Still needed but missing |
| B6 | KOR Electric Grid \| Components, Assembly | Contender (lagging) | LS Cable; HD Hyundai Electric, Hyosung and LS Electric transformer export backlogs | Assembly needed-missing -> partly met; Components stays needed-missing (strength 11) |
| B7 | KOR Green Hydrogen \| Components, Assembly | Contender (leader) | Strong in fuel cells, but electrolysers are first-commercial (see C4) | Not needed either way |
| B8 | KOR Gas \| Assembly | Leader (contender) | Korean yards build most of the world's LNG carriers | Partly met -> not needed |
| B9 | KOR Oil \| Assembly | Contender (lagging) | World-leading offshore and plant builders, strong order momentum | Needed-missing -> partly met |
| B10 | KOR Nuclear \| Assembly | Contender (lagging) | Builds APR-1400 units at home and abroad (Barakah; Dukovany contract 2025) | Needed-missing -> partly met |
| B11 | KOR Geothermal \| Components, Assembly | Absent (lagging) | No geothermal industry | None (strength 0) |

All other derived positions were reviewed and kept. Japan Batteries Assembly stays **lagging** under A1 too: Japanese
makers hold about 4-5% of world EV-battery installations.

## C. What a mixed cell is judged on

| # | Cells | Proposed | Alternative |
|---|---|---|---|
| C1 | JPN Solar \| Components, Assembly | Judged on perovskite (FOAK): crystalline cell and module making has largely left Japan | Judged on crystalline (absent), which makes perovskite support look off-target |
| C2 | JPN and KOR Wind \| Deployment | Judged on offshore wind (FOAK) | Judged on all wind (onshore is small in both) |
| C3 | JPN Nuclear \| Deployment | Judged on restarts and life extension (mature) | Judged on new build (FOAK; at survey stage) |
| C4 | KOR Green Hydrogen \| Components, Assembly | Judged on electrolysers; fuel cells noted but not the basis | Judged on fuel cells (would support leader) |

## D. Record changes from the checks

| # | Change | Proposed | Effect |
|---|---|---|---|
| D1 ★ | KOR-RPS is abolished from 1 January 2027 (amendment promulgated 15 Sep 2026); auctions replace it | Keep in force for the 2026 score with reversal risk high; drop at the January 2027 rerun | Solar and Wind Deployment slightly lower (23.3 -> 23.2, 45.9 -> 45.5) |
| D2 ★ | KOR-KNOC: the USD 1.5bn (KDB; about USD 3bn with KEXIM) is crisis liquidity and crude-import payment support, not upstream | Re-map from Oil and Gas Extraction to Oil Deployment (supply security) | Oil Extraction 12.1 -> 0; Gas Extraction 23.0 -> 11.6 |
| D3 | KOR National Growth Fund: no mineral project approved by Dec 2026 | Mineral mappings indirect; add Batteries Components (L&F Plus LFP cathode loan) | Small |
| D4 | KOR Power Grid Special Act: most KEPCO mega-projects not yet designated | Implementation capacity thin | Grid Deployment 25.8 -> 24.2 |
| D5 ★ | JPN FY2021 supplementary battery production-base subsidy (JPY 100bn, 22 projects) was missing; found through the subsidy-value ledger | Add JPN-BATTERY-PRODUCTION-BASE-FY2021 (capital grant, one third of capex) | Batteries Assembly 9.1 -> 19.0, Components 13.2 -> 20.3, Refining 55.3 -> 57.7, EV Components 9.5 -> 14.6 |
| D6 | Policy names and facts out of date (Japan CEV cap JPY 1.3m from Jan 2026; BESS Jeju round Nov 2023; Japan 15 of 33 reactors restarted; Strategic Buffer LNG year-round) | Corrected in place | Text only |

## E. Fact checks

| Set | Claims | Confirmed | Partly | Corrected | Unverifiable |
|---|---|---|---|---|---|
| Japan | 44 (43 records + 1 context) | 27 | 12 | 4 | 1 (production tax worth about 10% of an EV's cost: kept as an analyst estimate) |
| Korea | 35 (31 records + 4 contexts) | 24 | 8 | 2 | 1 (National Growth Fund mineral projects: none found) |

Each claim's verdict, source and date is in `data/reference/industrial_policy/{jpn,kor}/fact_checks.csv`. Many
confirmations rest on reputable press because METI and MOTIE pages refused automated access; the source column says which.

## F. Not changed, for awareness

- The subsidy-ledger crosswalk found no other missing programme: Japan's 15 ledger programmes and Korea's 9 all map to records
  (Korea's legacy feed-in tariff is a closed scheme and stays out).
- Korea's EV consumption-tax relief ends 31 Dec 2026 unless the proposed extension to 2028 passes; reversal risk unchanged until it does.
- Japan's maturity calls for minerals, oil, gas and coal (overseas equity called mature) and Korea's demand-base calls were reviewed and kept.

## NEIS answers (2026-12-08), applied

| Item | Answer | Applied |
|---|---|---|
| A1, B1-B10 | Accept | Positions kept as analyst calls; `context_note` now reads "Position accepted by NEIS 2026-12-08 (item)" |
| B11 | Alternative | KOR Geothermal Components and Assembly back to the derived call (lagging) |
| C1, C3, C4 | Accept | Noted in `context_note` |
| C2 | Alternative | JPN and KOR Wind \| Deployment judged on all wind: maturity FOAK -> scale-up, rationale rewritten |
| D1 | Alternative | KOR-RPS dropped from scoring now (kept as a record with no mappings) |
| D2 | Alternative | KOR-KNOC keeps its Oil and Gas Extraction mappings; the corrected facts stay in the name and note |
| D3-D6 | Accept | As proposed |

Scores after the answers (against the published 0.9.0 run): clean-technology mean strength Japan 17.5 -> 18.0, Korea
17.1 -> 16.4. Dropping the RPS moves Korea Wind Deployment 45.9 -> 37.0, Solar Deployment 23.3 -> 22.0 and Green Hydrogen
Deployment 45.4 -> 36.3; Oil and Gas Extraction return to 12.1 and 23.0. Japan Wind Deployment is unchanged by the
all-wind basis. Korea's cells classed needed but missing: 11 -> 8. Records in both sets now carry
`record_status: source_checked`.
