# Industrial Policy Strength: Brazil, Mexico, Argentina, Indonesia, Saudi Arabia, South Africa, Turkiye and Russia decisions for NEIS (methodology 0.9.0, 2026-12-08; answered 2026-12-09)

Fourth batch beyond the US pilot; with it every G20 set except China has had the full treatment. Every "verify" fact
checked against sources, the subsidy-value ledgers crosswalked against the records (Russia has no ledger), and every
competitive-position call reviewed. Proposed defaults are **already applied** in
`data/reference/industrial_policy/{bra,mex,arg,idn,sau,zaf,tur,rus}/` (positions as `position_source = analyst`, item
number in `context_note`); answering **alternative** reverts the item.

Precedents applied without a new item: ownership basis for positions (A1), all-wind basis (C2), judging a mixed cell on
the product the policy targets (C1), dropping ended programmes (D1), electrolyser cells judged on electrolysers (C4),
and no leader or contender call where a stage has no industry (geothermal decisions for Germany, France and the
third batch).

Effects against the published 0.9.0 run, clean-technology mean strength: Brazil 13.5 -> 13.7, Mexico 5.8 -> 6.5,
Argentina 2.7 -> 2.5, Indonesia 4.7 -> 4.5, Saudi Arabia 4.6 -> 4.6, South Africa 6.1 -> 6.0, Turkiye 9.2 -> 9.4,
Russia 8.3 -> 7.9. Cells classed needed but missing change only in Indonesia (11 -> 9).

## B. Competitive-position overrides (derived call in brackets)

| # | Cells | Proposed | Why | Effect |
|---|---|---|---|---|
| B1 ★ | RUS Nuclear \| Refining, Components, Assembly; Extraction | Leader (contender); Extraction contender (lagging) | Rosatom: largest enrichment share, reactor and fuel exporter; Uranium One output abroad (ownership) | Met / partly met -> not needed; strength falls (e.g. Assembly 37.2 -> 32.3) |
| B2 ★ | IDN Batteries and EV \| Extraction, Refining | Leader (lagging or contender) | Largest nickel miner and refiner; the ore export ban zeroes the trade ratio | Refining needed-missing -> not needed (2 cells) |
| B3 | ARG Batteries and EV \| Extraction | Contender (lagging, absent) | Fourth-largest lithium producer | Not needed either way |
| B4 | ZAF Batteries and EV \| Extraction; Green Hydrogen \| Extraction | Contender (lagging); leader (contender) | Largest manganese and platinum-group-metal producer | Not needed either way |
| B5 | TUR Solar and Wind \| Components, Assembly | Lagging (absent) | Module, cell, blade and tower industries exporting to Europe and the US | Required strength 85 -> 70; still needed-missing where it was |
| B6 | BRA Wind \| Components, Assembly | Lagging (absent) | Aeris blades, WEG and Vestas nacelles for a large onshore market | Required 85 -> 70; still needed-missing |
| B7 | IDN and SAU Geothermal \| Components, Assembly | Lagging (contender) | Turbines imported; no turbine industry | None (strength 0) |
| B8 | Green Hydrogen cells with no industry: SAU Components, Assembly; BRA, IDN, RUS Extraction, Refining | Lagging (leader or contender) | Research or pilot only; NEOM uses imported electrolysers | None (strength 0) |
| B9 | RUS Wind \| Extraction | Lagging (leader) | Research stage only | None |

All other derived positions were reviewed and kept.

## D. Record changes

| # | Change | Proposed | Effect |
|---|---|---|---|
| D1 ★ | Ten ledger programmes missing: Brazil SUDENE/SUDAM regional income-tax cut and incentivised infrastructure debentures; Mexico immediate depreciation for renewable equipment and the Iberdrola plant purchase; Argentina unconventional-gas incentive (Res. 46/2017) and YCRT coal transfers; Indonesia PLN capital injections and government-borne geothermal tax; South Africa diesel refund; Turkiye exploration VAT exemption | Add all ten | Mexico Solar Deployment 42.4 -> 54.9, Wind 21.1 -> 31.1, Geothermal 28.3 -> 41.6; Indonesia Grid Deployment 0 -> 3.0, Geothermal 27.6 -> 30.7; Turkiye Oil Extraction 0 -> 6.4 |
| D2 | Brazil storage auction: legal basis MME Portaria Normativa 136/2026; auctions held 2 and 4 Dec 2026 (about 3 GW, 15-year contracts) | Status awarded, regulation, 15 years | Small |
| D3 | Brazil PADIS: extended to 2029 by Law 14.968/2024; the 2073 extension was vetoed | Name corrected | Small |
| D4 | Other corrections: Argentina RIGI copper projects approved; CAREM suspended early 2025; Mexico's 2019 certificate dilution voided (2024); South Africa's 125% allowance was section 12BA | Corrected in place | Small |

## E. Fact checks

15 distinct claims (8 confirmed, 5 partly, 2 corrected, 0 unverifiable), by set: Brazil 3 (2 of them composite records),
Mexico 1, Argentina 5, Indonesia 2, Saudi Arabia 1, South Africa 2, Turkiye 1; Russia had none. Verdicts and sources in
each set's `fact_checks.csv`.

## NEIS answers (2026-12-09), applied

All 13 items accepted (B1-B9, D1-D4). Scores are those reported above; the overridden cells' `context_note` now reads
"Position accepted by NEIS 2026-12-09 (item)", every context in the eight sets reads "Reviewed", and records carry
`record_status: source_checked`. With this batch every G20 set except China has been reviewed.
