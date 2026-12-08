# Industrial Policy Strength: Germany, France and Italy decisions for NEIS (methodology 0.9.0, 2026-12-08; answered the same day)

Second batch beyond the US pilot, after Japan and Korea (`industrial_policy_strength_decision_sheet_jpn_kor.md`). Same
treatment: every "verify" fact checked against sources (the shared EU-* records once, applied to all three sets), the
subsidy-value ledgers crosswalked against the records, and every maturity and competitive-position call reviewed. The
proposed defaults are **already applied** in `data/reference/industrial_policy/{deu,fra,ita}/` (positions as
`position_source = analyst`, item number in `context_note`); answering **alternative** reverts the item. Answer each with
**accept**, **alternative** or a comment. Items marked ★ move scores most.

Precedents from the Japan and Korea answers applied here without a new item: positions read on an ownership basis where
national firms produce mostly abroad (A1: Nexans, Schneider, Prysmian); wind deployment judged on all wind (C2: the
three sets already were); a mixed cell judged on the product the policy targets (C1: French and Italian solar
manufacturing judged on the new gigafactories; French nuclear deployment judged on new build, the EPR2 task).

Effects are against the published 0.9.0 run. Clean-technology mean strength: Germany 18.7 -> 19.1, France 23.1 -> 23.3,
Italy 15.2 -> 15.3. Cells classed needed but missing: Germany 10 -> 9, France 10 -> 7, Italy 13 -> 12.

## B. Competitive-position overrides (derived call in brackets)

| # | Cell | Proposed | Why | Effect |
|---|---|---|---|---|
| B1 | DEU Green Hydrogen \| Components, Assembly | Contender (leader) | Electrolyser makers lead outside China, but Chinese makers dominate volumes | Not needed either way; strength 18.1 -> 24.1 and 13.2 -> 20.0 (with D3) |
| B2 | DEU Wind \| Assembly | Contender (lagging) | Nordex, Enercon and Siemens Gamesa make Germany a top turbine producer outside China | Needed-missing -> partly met; strength 22.7 -> 17.5 |
| B3 | DEU Geothermal \| Components, Assembly | Lagging (leader) | No geothermal power-turbine industry; the leader call rests on generic machinery trade | None (strength 0) |
| B4 ★ | FRA Nuclear \| Components, Assembly | Contender (lagging) | Framatome and EDF build large reactors at home and abroad (Hinkley Point C, EPR2) | Assembly needed-missing -> partly met; Components stays needed-missing (13.4) |
| B5 ★ | FRA Batteries \| Assembly | Lagging (absent) | ACC (2023), AESC Douai and Verkor Dunkirk (2025) ramping | Needed-missing -> partly met; strength 42.7 -> 53.0 |
| B6 | FRA Electric Grid \| Components, Assembly | Contender (lagging) | Nexans (cables) and Schneider Electric (switchgear), ownership basis | Assembly needed-missing -> partly met |
| B7 | FRA Geothermal \| Components, Assembly | Lagging (leader) | As B3 | None |
| B8 | FRA Green Hydrogen \| Components, Assembly | Lagging (contender) | Small makers (Elogen, Genvia); McPhy liquidated 2025 | Not needed either way |
| B9 | ITA Electric Grid \| Components | Leader (lagging) | Prysmian is the world's largest cable maker (ownership basis) | Not needed either way; strength 15.6 -> 7.8 |
| B10 | ITA Gas \| Components | Contender (lagging) | Baker Hughes Nuovo Pignone and Ansaldo Energia turbines and compressors | Needed-missing -> partly met |
| B11 | ITA Geothermal \| Components, Assembly | Contender (lagging) | Turboden and Exergy ORC turbines; Ansaldo geothermal turbines | None (strength 0) |
| B12 | ITA Geothermal \| Deployment | Lagging (absent) | About 0.9 GW (Larderello, Amiata), among the ten largest fleets | Not producing-scored |
| B13 | ITA Oil \| Components | Lagging (absent) | Tenaris (Dalmine) and Saipem | Strength 24.0 -> 31.8 |

All other derived positions were reviewed and kept.

## D. Record changes

| # | Change | Proposed | Effect |
|---|---|---|---|
| D1 ★ | ITA Superbonus (110% tax credit, DL 34/2020 art. 119) had no record although it paid for rooftop PV and storage; the largest programme in any subsidy ledger | Add ITA-SUPERBONUS (Solar and Batteries Deployment; status revised, reversal risk high) | Solar Deployment 44.2 -> 56.5; Batteries Deployment 39.4 -> 40.9 |
| D2 | ITA recovery-plan grid investments (smart grids, resilience, Tyrrhenian Link; about EUR 5.4bn) missing | Add ITA-PNRR-GRIDS | Grid Deployment unchanged (already covered) |
| D3 ★ | DEU: six ledger programmes missing (TCTF net-zero aid scheme, KfW Northvolt bond, hydrogen flagship research, e-mobility and battery R&D, NIP hydrogen grants, energy living labs) | Add all six | Batteries Recovery 23.2 -> 33.6; Green Hydrogen Components and Assembly up (with B1) |
| D4 | DEU-NORTHVOLT-BOND: Northvolt went bankrupt in March 2025 and the bond is largely lost | Keep as a record with implementation capacity none | Adds nothing to coverage; shows the attempt |
| D5 | FRA: CEA energy-research subsidy (programme 190, about EUR 1.7bn 2018-24) missing | Add FRA-CEA-ENERGY-RESEARCH | Nuclear Recovery 0 -> 2.5, Refining 25.7 -> 26.8 |
| D6 | Status updates from the checks: German capacity mechanism approved and first awards (Nov 2026); French capacity mechanism from 1 Nov 2026 with contracts up to 15 years; C3IV cut to 15-55% from 2026; EPR2 loan up to 60%, decision due 15 Dec 2026; French hydrogen tender awarded (July 2026); WindSeeG CfD reform; 106 CRMA strategic projects | Corrected in place | Small |

## E. Fact checks

| Set | Claims | Confirmed | Partly | Corrected | Unverifiable |
|---|---|---|---|---|---|
| Germany (incl. 6 EU-layer) | 13 | 9 | 3 | 1 | 0 |
| France (incl. 6 EU-layer; the capacity-mechanism record as one claim) | 15 | 8 | 3 | 4 | 0 |
| Italy (incl. 6 EU-layer) | 8 | 5 | 2 | 1 | 0 |

24 distinct claims (6 of them shared EU-layer claims). Verdicts and sources in `{deu,fra,ita}/fact_checks.csv`. Press
sources are flagged in the note column (ETS prices, ProLogium, New Caledonia, the Italian automotive fund, Naarea, the
German capacity-mechanism tender).

## NEIS answers (2026-12-08), applied

All 19 items accepted (B1-B13, D1-D6). Scores are those reported above; the overridden cells' `context_note` now reads
"Position accepted by NEIS 2026-12-08 (item)", every context in the three sets reads "Reviewed 2026-12-08", and records
carry `record_status: source_checked`.
