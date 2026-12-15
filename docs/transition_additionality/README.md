# Transition additionality lens (prototype)

Status: prototype, 2026-12-11. Context only. It never changes an AIB posture, choice or score.

Code: `R/climate_additionality/ta_lens.R` (pure functions), `scripts/63_build_transition_additionality.R`, `config/transition_additionality.yml`.
Tests: `tests/testthat/test-transition-additionality.R`.
Outputs: `data/processed/transition_additionality/` (`lens.csv`, `aib_sectors.csv`, `paths.csv`, `cost_check.csv`). This folder is not committed.

## Why

The legacy Strategic Index gave climate a 10% weight through `ghg_index`, a technology's GHG intensity. In other words, it rewarded mitigation on its own. The current framework removed that weight on purpose (`R/strategic_position/legacy_si_sensitivity.R`).

Rhodium Group's Transition Acceleration Framework (TAF, July 2026) asks a sharper question: how much of the decarbonisation a technology could deliver is **beyond the trajectory the world is already on**, and how much of that extra abatement a dollar buys? Under TAF, a dollar into mature solar that would be built anyway counts for less than a dollar into a first-of-a-kind clean steel plant.

This lens applies the same idea using public data only. **No Rhodium number is used or reproduced.** The TAF report is licensed "for use by the recipient only", and its scores, weights and data are not public.

## What it measures

All values are World-level, from the IEA WEO 2025 free dataset. The baseline is the Current Policies Scenario (CPS) and the potential is the Net Zero Emissions by 2050 Scenario (NZE). Both paths start from the 2024 historical value and are interpolated linearly between the WEO years (2035, 2040, 2050).

| Measure | Definition | TAF analogue |
|---|---|---|
| **Additionality share** | The share of the change NZE needs from 2024 to 2050 that CPS does not deliver: `(NZE − CPS) / (NZE − 2024)` for deployment, `(CPS − NZE) / (2024 − NZE)` for emissions. Capped to [0, 1]. | TAF's "additionality share" (enhanced geothermal: zero baseline, so all of its potential is additional) |
| **Transition potential** | Abatement beyond the baseline, Mt CO2, in 2035, 2050 and cumulative 2025–50 | Transition Potential |
| **Transition efficiency** | Present value of that abatement ÷ present value of **all** capital spent on the NZE path (gross additions × IRENA 2023 installed cost), Mt CO2 per $bn, 5% real | Transition Efficiency, with the same "delta over absolute" design |

How abatement is counted depends on the technology:
- **power**: extra generation × the CPS CO2 intensity of electricity, which is what it is assumed to displace.
- **sector**: the CPS − NZE emissions gap of a whole sector (cars and vans, iron and steel, cement), across all of its levers.
- **removal**: extra tonnes captured or removed.
- **enabling**: storage gets an additionality share only.
- **phase-down**: unabated coal, unabated gas and oil, which NZE uses less of than CPS.

Classes, read on the 2050 share: **Mostly additional** (≥ 0.75), **Partly additional** (0.40–0.75), **Mostly on track** (< 0.40), **Phase-down**, **Enabling** and **Not assessed**. These labels avoid the AIB's choice words (Accelerate, Watch).

## Results (WEO 2025, IRENA 2023 costs)

The additionality share is read **cumulatively over 2026–2050** (`share_basis: cumulative`, user decision 2026-12-11), so a baseline that catches up only late still counts the years of extra abatement before it does. The shares in the table below were read at 2050 (`share_basis: point`). Cumulatively they differ by at most 0.07; for example EVs are 0.65 and nuclear 0.46. The classes don't change.

| Technology | AIB sector | Class | Share 2050 | Potential 2035 (Mt) | Potential 2050 (Mt) | Cumulative 2025–50 (Mt) | Efficiency (Mt/$bn) |
|---|---|---|---|---|---|---|---|
| Solar PV | solar | Partly additional | 0.55 | 2,138 | 3,557 | 63,009 | 2.14 |
| Wind | wind | Partly additional | 0.65 | 1,621 | 2,576 | 45,483 | 2.92 (1.21 at offshore cost) |
| Nuclear | nuclear | Partly additional | 0.41 | 281 | 319 | 7,021 | not assessed (no open cost) |
| Geothermal | geothermal | Partly additional | 0.56 | 50 | 78 | 1,367 | 1.70 |
| Hydropower | — | Mostly on track | 0.38 | 201 | 214 | 4,852 | 0.73 |
| Bioenergy power | — | Partly additional | 0.63 | 192 | 263 | 5,147 | 1.93 |
| Battery storage | batteries | Enabling | 0.53 | — | — | — | — |
| Electric cars and vans | electric-vehicles | Partly additional | 0.70 (emissions 0.97) | 1,418 | 3,001 | 44,335 | — |
| Low-emissions hydrogen | green-hydrogen | Mostly additional | 0.89 | — | — | — | — |
| Iron and steel | — | Mostly additional | 1.00 | 874 | 2,650 | 33,669 | — |
| Cement | — | Mostly additional | 1.00 | 836 | 2,385 | 31,861 | — |
| Carbon capture (all uses) | — | Mostly additional | 0.96 | 2,109 | 5,781 | 76,332 | — |
| Carbon removal | — | Mostly additional | 0.99 | 652 | 2,079 | 24,978 | — |
| Unabated coal, unabated gas, oil | coal, gas, oil | Phase-down | — | — | — | — | — |
| Electricity networks, semiconductors | electric-grid, semiconductors | Not assessed | — | — | — | — | — |

What it shows:
1. **The pattern TAF describes is visible in open data.** Heavy industry, carbon capture, removals and hydrogen are almost entirely additional: current policy delivers none, or almost none, of what NZE needs. Solar, wind and EVs are only partly additional, because CPS already delivers 30–45% of the growth NZE needs.
2. **Most of that frontier lies outside the AIB basket.** Steel, cement, carbon capture and removal have no AIB sector. Hydrogen is the only mostly-additional technology the AIB covers.
3. **Efficiency ranks wind above solar above geothermal above hydro.** TAF's US figures put enhanced geothermal (19) well above solar (8). Ours does not, for two reasons: WEO geothermal is mostly conventional and already in the baseline, and IRENA's 2023 geothermal cost is $4,589/kW. Enhanced geothermal is not a separate series in WEO.
4. **The IEA cross-check holds.** IRENA's installed cost and the cost implied by IEA investment (2024 investment ÷ 2023–24 net additions) agree for solar ($758 vs $810/kW). Wind sits between IRENA's onshore and offshore costs ($1,160 and $2,800 vs $1,482). The implied nuclear figure ($14,047/kW) mixes life extensions and plants under construction, so it is not used.

## Limits (read before quoting)

- **World only.** The WEO regional free file has no NZE scenario, so the lens cannot tell where a technology is additional. The BNEF layer (below) adds about 24 national economies, privately. TAF scores 16 regions. Country variation in the AIB has to come from the climate deployment case (BNEF NEO national, `deployment_need.R`), which is licensed and stays out of exports.
- **Not additive.** All the power rows claim the same displaced baseline generation, and the sector rows count every lever of a sector. Don't sum a column.
- **Displaced intensity is the CPS grid average** (446 g/kWh in 2024, 192 in 2050). That is conservative next to a marginal-fossil assumption.
- **Costs are flat in real terms.** No learning is applied, which understates efficiency most for the technologies whose costs are still falling.
- **Our baseline is the IEA's, not Rhodium's.** TAF's baseline is deliberately less pessimistic than most counterfactuals, and CPS may credit mature technologies with more additionality than TAF would. The two scales are not comparable: our solar efficiency is 2.1 Mt/$bn for the world, theirs is 8.0 for the US.
- **Efficiency is power-only.** The free data has no capital cost for cars, hydrogen, steel, cement or carbon capture.
- **No project layer.** TAF's Project Factor (five acceleration attributes, weighted by constraint × agency) needs judgement for each project. See `PORTFOLIO.md` for how it could enter the portfolio model.

## BloombergNEF layer (subscription, private outputs only)

Code: `R/climate_additionality/ta_bnef.R`. Config: the `bnef:` section of `config/transition_additionality.yml`. It runs only when the NEO files can be found, through `OPSI_BNEF_DIR` or data/raw.

**Privacy rule.** Raw BNEF values and every output of this layer go only to `OPSI_TA_PRIVATE_DIR` (default `data/processed/transition_additionality/private/`, which is gitignored). The script stops if git would track that folder. This document and the tests contain no BNEF values: tests use synthetic numbers. The same rule applies to BNEF in the deployment case tag.

It fills the three gaps in the open-data version:

| Gap in the IEA version | BNEF NEO 2026 source | What the layer computes |
|---|---|---|
| Power rows overlap, sector rows count every lever | Report charts 4.1 and 5.6: CO2 abatement by lever against a "No transition" path, in the Economic Transition Scenario (ETS, baseline) and the Net Zero Scenario (NZS, potential) | Extra abatement by lever (NZS − ETS). The levers are additive: they sum to the total gap, plus carbon removals, which BNEF reports as a separate row. |
| No capital cost outside power | Chart 2.45: investment by technology, 2026–2050, both scenarios | **Efficiency** = NPV of extra abatement ÷ NPV of *all* NZS investment in the lever. **Capital share** = 1 − ETS ÷ NZS cumulative investment, i.e. the part of the money the potential path needs that the baseline does not spend. |
| World only | Data Viewer database (sheet DB, exported once by `scripts/utils/convert_xlsb_sheet.ps1`): about 24 national economies, by scenario, with capacity, generation, emissions and investment by technology | For each economy × AIB sector: the share on installed capacity. For power sectors, also the potential (extra generation × the economy's ETS power-sector CO2 intensity), the efficiency (NZS power-plant investment) and the capital share. Coal and gas are flagged phase-down. |

Lever mapping:
- Clean power → solar, wind, nuclear, geothermal and storage. Its capital is renewables + nuclear + storage.
- Electrification → electric vehicles. Its capital is electrified transport + heat, which includes full vehicle purchase cost, so its efficiency is low by construction. This matches TAF's point about low-utilisation EVs.
- Hydrogen → green hydrogen.
- CCS, bioenergy, efficiency, demand reduction and removals have no AIB sector.
- Grid investment is left out of every lever: grids enable all of them.

BNEF's baseline (ETS) is an economics-led forecast and more optimistic about clean power than the IEA's Current Policies. As a result, clean power reads as less additional under BNEF than under the IEA. Report both, labelled, rather than choosing one.

Run with BNEF:
```
OPSI_RAW_DIR=<OneDrive>/data/raw OPSI_BNEF_DIR="<US Program>/.../ACRE/Data/Raw Data/BNEF" Rscript scripts/63_build_transition_additionality.R
```
The first run exports the Data Viewer's DB sheet through Excel, which takes about 45 minutes, and caches it in the private folder. To reuse an existing export, set `OPSI_TA_NEO_DB_CSV`.

## Licences

| Source | Licence | Credit to show |
|---|---|---|
| IEA WEO 2025 Annex A free dataset | CC BY-NC-SA 4.0 | Cite IEA (2025), World Energy Outlook 2025. Derived figures are shared under the same licence. |
| IRENA Renewable Power Generation Costs in 2023 | Reuse with attribution | Cite IRENA (2024) |
| IEA World Energy Investment 2026 | CC BY 4.0 | Cross-check only |
| BloombergNEF New Energy Outlook 2026 (report charts, Data Viewer) | Subscription | Use in the calculation only. Outputs stay in the private folder. Quote BNEF-derived figures internally only, and never in public outputs without BNEF permission. |
| Rhodium TAF | Recipient only | **Never** use or copy its numbers. NEIS's Rhodium agreement (2025) is the route to any data access. |

## Run

```
OPSI_RAW_DIR=<OneDrive>/data/raw Rscript scripts/63_build_transition_additionality.R
```
