# US battery supply-chain policy portfolio: linked chain (v2, 2026-12-12)

**PROVISIONAL.** This is the second version of the battery-chain test. It replaces the first version (four independent stages, same day). Three things change:

1. **The stages are linked.** Cells count as trusted only as far as trusted cathode and graphite feed them. Cathode counts only as far as trusted precursor and lithium feed it.
2. **Cathode is split into NMC and LFP**, with an NMC precursor (pCAM) stage.
3. **Baselines and policy options are built from data.** Baselines come from a plant-by-plant pipeline. Policy options follow current law (P.L. 119-21).

| | Path |
|---|---|
| Inputs and judgements (`[S]` sourced, `[D]` derived, `[J]` judgement) | `config/portfolio/pilot_us/battery_chain.yml` |
| Research notes behind the inputs, each with an adversarial verification section | `outputs/portfolio/pilot_us/battery_chain/research/` (`china_content`, `pcam_lfp`, `pipeline`, `naatbatt`, `lithium_ownership`, `current_law`) |
| Dataset builder | `scripts/61_build_portfolio_battery_chain.R` (`--disruption-years=1\|3`, `--pipeline=central\|slip`, `--links=on\|off`, `--demand=`) |
| Scenario template (script 61 writes `config/portfolio/scenarios_<dataset>.yml` from it) | `config/portfolio/pilot_us/battery_chain_scenarios.yml` |
| Outputs (`stage_coverage.csv` gives trusted supply by stage) | `outputs/portfolio/pilot_battery_chain*` |

## How the chain is built

### Demand: two segments × chemistry × BatPaC intensities

US cell demand splits into **EV** and **stationary storage**.

**Rebased 2026-12-18 (user decision).** EV demand is now the cells needed by **US-assembled** EVs, including exports. Imported EVs bring their own packs, so they are not US cell demand. Before the rebase, EV demand followed US EV sales.

The formula is GWh = [LDV sales × EV share × (1 − import share) + exports] × kWh, for BEVs and PHEVs, plus MHDV. Sources: EIA AEO2026 Table 38, BNEF EVO 2026, IEA GEVO 2026 STEPS and Comtrade. The derivation is in `research/ev_demand_basis.md`.

| Segment | 2030 | 2035 | LFP share (2030 / 2035) |
|---|---|---|---|
| EV, US-assembled incl. exports | 150 GWh (was 220) | 230 GWh (was 270) | 15% / 30% `[J]` |
| Storage | 130 GWh | 150 GWh | 95% / 92% `[S/J]` |
| **Total** | 280 GWh | 380 GWh | |

- **Cases** (EV GWh, 2030 / 2035):
  - low: 65 / 75
  - high: 270 / 460
  - net_zero: 370 / 810
  - `export`: 165 / 257. This is the central case plus the export opportunity: 300k / 500k US-built BEVs exported a year, against about 75k in 2025.
- **Imports.** The BEV import share fell from 36% (2024) to about 24% (Jan–Sep 2026), mostly because Hyundai moved production to Georgia.

| Stage | Intensity | 2030 demand | 2035 demand |
|---|---|---|---|
| NMC/NCA cells | — | 134 GWh | 173 GWh |
| LFP cells | — | 146 GWh | 207 GWh |
| NMC cathode (CAM) | 1,408 t/GWh | 189 kt | 244 kt |
| LFP cathode | 2,148 t/GWh | 314 kt | 445 kt |
| NMC precursor (pCAM) | 0.969 t per t NMC CAM | 72 kt (needs of US cathode plants only) | 93 kt |
| Lithium chemicals | 0.389 t LCE per t NMC CAM; 0.236 per t LFP CAM | 147 kt LCE | 200 kt |
| Anode graphite | 907 t/GWh (NMC); 1,028 t/GWh (LFP) | 272 kt | 370 kt |

### Chain links (`chain_links.csv`)

- **Links:**
  - NMC cells ← NMC CAM + graphite.
  - LFP cells ← LFP CAM + graphite.
  - NMC CAM ← pCAM + lithium.
  - LFP CAM ← lithium.
- **How a China cutoff is treated:**
  - **Domestic output** counts only up to what the trusted supply of each input can feed (a material balance).
  - **Partner output** keeps only the share of its inputs that does not come from China. It uses min-over-inputs: Leontief, with inputs fungible within a country.
  - **US backfill:** the US can ship trusted input to partners to restore their output.
- **China share of partner inputs** (`research/china_content.md`, from a Comtrade re-pull plus a checker's corrections) gives these survival rates:

| Partner product | 1-year cutoff | 3-year cutoff | Binding input |
|---|---|---|---|
| Partner NMC cathode | 0.55 | 0.80 | LiOH in Japan, pCAM in Korea |
| Partner cells | 0.25 | 0.50 | graphite: China supplies 87% of Korea's graphite and 74% of Japan's |
| Partner LFP cathode | 0.40 | 0.60 (0.65 until 2026-12-28) | Chinese iron phosphate, which the US cannot replace `[J]` |
| Partner pCAM (no effect while the partner baseline is zero) | 0.80 | 0.90 | Chinese-owned Indonesian nickel `[J]` |

- **Delivery in a crisis:** all allied supply is also multiplied by 0.90 `[J]`, in both cutoffs (since 2026-12-28; before that only co-funded plants were).
- **Two disruptions:**
  - `ADV_CUTOFF`: the cutoff reaches partners' Chinese inputs. This is the main case; China controlled precursors, graphite anode and cells in October 2025 (Decision 58, suspended to January 2027).
  - `ADV_US_ONLY`: China cuts off the US only, and partners keep their inputs.

### Baselines: expected trusted output from the US plant pipeline

Source: `research/pipeline.md`. Completion probabilities are 0.80 for plants under construction, 0.30 announced and 0.20 paused `[J]`. Chinese-owned plants count 0 and Chinese-licensed plants 0.5.

Updated 2026-12-13 after a cross-check against the NAATBatt/NLR facility database (September 2026). NAATBatt flagged conflicts and missing plants, and each change was then confirmed against primary sources: 45 edits, of which 18 are new plants. See `research/naatbatt.md` and `scripts/62_naatbatt_crosscheck.R`. Previous values are in brackets.

| Stage | Domestic 2030 → 2035 | Partner (2030 → 2035) | "Slip" case, domestic |
|---|---|---|---|
| Lithium | 80 → 123 kt LCE (76 → 101) | 16 kt (Chile/Argentina, trusted owners) | 28 → 60 |
| pCAM | 0 → 1 kt (7.6 → 8.1; Ascend Apex 1 sold in bankruptcy) | none on record (85 → 110 kt until 2026-12-23, which was precursor already inside partner NMC CAM) | 0 → 0 |
| NMC CAM | 74 → 96 kt (75 → 97) | 136 → 166 kt | 38 → 50 |
| LFP CAM | 8.8 → 10.5 kt (4.6 → 4.9) | 65 → 100 kt | 0 → 2.5 |
| Graphite | 30 → 45 kt (28 → 42) | 84 kt (74 kt of recorded 2024 imports, plus 10.5 kt with no derivation on file) | 5 → 15 |
| NMC cells | 90% of demand (pipeline output, 224 GWh in 2030, exceeds NMC demand) | 6% | 65% |
| LFP cells | 93 → 102 GWh (81 → 89; StarPlus Kokomo and Samsung SDI New Carlisle converted to LFP for storage) | 7.2 GWh | 62 → 74 |

The 2031–35 additions are committed capacity at zero additional cost. They are forced on, and online from 2031.

### Policy options under current law (`research/current_law.md`)

- **45X (P.L. 119-21):**
  - Cells ($35/kWh) and electrode active materials (10% of costs): full rate to 2029, 75/50/25% in 2030–32, nothing from 2033.
  - Lithium chemicals: 10% to 2030, nothing from 2034.
  - Applied from the year each plant first produces (`credit_phase`), so a cell plant decided in 2027 gets 2.5 full-year equivalents and a plant opening in 2033 gets none (lithium 2034). Until 2026-12-22 every plant got 3.5 (lithium 4.5), whenever it opened.
- **Materials CfDs and offtake are existing DoD authority:** Industrial Base Fund critical minerals ($5bn) and DPA Title III, with OSC loans ($1.5bn credit subsidy).
- **Cell CfDs and allied JVs need new authority.**
- **Stockpiles:** National Defense Stockpile Transaction Fund ($2bn to FY2029).
- **Existing-authorities budget (central):** $671m (FY27), $463m (FY28), $438m (FY29), then about $100m/yr. 45X is kept off this budget because it is an uncapped entitlement.
- **Options:**

| Stage | Options |
|---|---|
| Lithium | DLE plant CfD; allied offtake, 30 kt at +$1,000/t then 15 kt at +$3,000/t (`research/lithium_ownership.md`: the trusted surplus is 69 kt in 2030 and 44 kt in 2035 once Chinese-controlled Argentine projects and existing contracts are removed); stockpile |
| pCAM | 30 kt US plant CfD ($480m; strike $15.7k vs $13k/t). Korean/Japanese offtake is switched off (`enabled: false`): it bought from plants whose output is already inside partner cathode |
| NMC CAM | Ultium-scale CfD; Korean offtake; co-funded Korean plant |
| LFP CAM | ICL-scale plant CfD ($494m, EA-2229; strike $11.7k vs $8k/t); Korean offtake |
| Graphite | From the graphite pilot (learning, data-based allied access) |
| Cells | 10 GWh LFP plant CfD (strike $64.7 vs $50/kWh); Korean/Japanese NMC and LFP cell offtake |

## Changes of 2026-12-28: allied supply in a cutoff, and no cathode plant limit

**All results were rebuilt on 2026-12-29 on this correction, including the joint uncertainty runs.** Method, choices and before-and-after tables: [ALLIED_SUPPLY_CORRECTED.md](ALLIED_SUPPLY_CORRECTED.md).

What changed:

- **Chinese iron phosphate limits Korean LFP cathode.** Before, US lithium was allowed to make good the loss.
- **All allied supply is delivered at 90% in a crisis `[J]`.** Before, purchase contracts always delivered in full.
- **The limit of 12 supported US LFP cathode plants is gone.** No source gave 12.
- **Duty revenue on NMC cells is no longer overstated.** This changes no federal cost.

| Central case, 1-year cutoff | Before | Now |
|---|---|---|
| Coverage with no new money, 2035 | 25.2% | **10.8%** |
| 50% of cells by 2035 | $3.3bn | **$6.7bn** |
| 80% of cells by 2035 | $20.0bn | **$24.5bn** |
| Supported US LFP cathode plants at 80% | 9 | **14** |
| EV output lost in a cutoff, no new policy | $15.1bn | **$17.2bn** |

**What changed the result is US LFP cathode.** At 50% it is nine-tenths of the cost ($6.1bn of $6.7bn). At 80% it is $9.5bn of $24.5bn, a little less than US LFP cell plants ($10.1bn). Allied cathode is worth about a third of its volume in a 1-year cutoff (0.90 × 0.40 = 0.36), so the model builds US plants instead of buying from Korea.

**$24.5bn is a best case, not a forecast:**

- **14 plants (420 kt) is about five times the announced capacity that is not Chinese-owned** (80 kt). No such plant is known to be under construction.
- **The model does not check where the plants get iron phosphate.** Trusted supply is about 3 kt a year. The plan needs far more unless nearly all the plants use iron powder or iron oxide.
- **Any number of plants can start in one year.** This makes the 2030 targets look possible. Do not use them as plans.

## Corrections of 2026-12-22

The PAM battery memo exposed four faults, and checking the fixes found a fifth. *2026-12-29: the figures in this section are superseded. They show what the fixes of 2026-12-22 did at the time. Current figures are under [Current results](#current-results-rebuilt-2026-12-29).*

| Fault | Fix |
|---|---|
| Plants the market would build under a better 45X, cheaper US plants or higher Chinese prices were not added to supply (only duties did this) | `scripts/61` adds them under `--override` too, for plants opening in 2031. Extra 45X is reported as `credit_change_pv_usd_m`, beside federal cost and not inside it. A case that lowers the chance of unsupported investment no longer lets support claim those plants |
| Plants started together shared learning, and later plants counted as fully due to policy | Second-wave rows (`_F`, `_U`) that start only when earlier plants are finished, measured against no programme (`pm_follow_on_rows()`) |
| Sponsors were paid the contract price for the plant's life while taxpayers were charged for 15 years | Contract price for 15 years, then the market price with its risk (`pm_project_cashflows()`) |
| The expected-value weight counted protection from 2031, on the 2035 result alone | `vehicles.value_periods`: 2034–43 on the 2035 result, 2044–52 on the 2045 result |
| Every new plant got about 3.5 years of 45X, whenever it opened | Year-by-year phase-down from the opening year (`credit_phase`, `by_start`) |

Federal cost, PV, untariffed:

| Scenario | Before ($bn) | After ($bn) |
|---|---|---|
| Cells 50% by 2030 | 2.9 | 3.7 |
| Cells 50% by 2035 | 2.6 | 3.1 |
| Cells 80% by 2035 | 12.8 | 17.9 |
| Cells 80%, no stockpile | 17.0 | 22.8 |
| EV loss ≤ 30% | 0.2 | 0.2 |
| EV loss ≤ 20% | 1.7 | 1.7 |
| EV loss ≤ 10% | 10.0 | 12.1 |
| EV value weighed at 5% a year | 1.0 | 0.4 |

| Annual budget | Coverage before | Coverage after |
|---|---|---|
| $250m | 48% | 48% |
| $500m | 59% | 56% |
| $1,000m | 73% | 67% |
| $2,000m | 97% | 85% |

Joint uncertainty, 100 draws of 40 inputs, p05–p95 with the median in brackets ($bn PV). These replaced the 2026-12-20 run and are themselves superseded:

| | No tariffs, before | No tariffs, after | Current duties, before | Current duties, after |
|---|---|---|---|---|
| 80% cells: draws where the floor can be reached | 67 | 68 | 84 | 77 |
| 80% cells: federal cost, where reachable | 8.0–25.5 (15.7) | 10.3–35.4 (22.2) | 1.0–11.7 (5.9) | 2.2–17.0 (7.9) |
| 50% cells: federal cost | 1.6–14.0 (4.1) | 1.8–18.7 (4.9) | 0.1–4.4 (0.9) | 0.1–5.9 (1.0) |

The current draws, and what drives them, are under [Joint uncertainty](#joint-uncertainty).

- **What to buy first was unchanged by these fixes:** LFP cathode and graphite, then LFP cells.
- **A ten-year 45X at full rate** cuts the other support needed for 80% cells to $13.2bn (rerun 2026-12-29; $10.2bn before), but adds about $78bn in credits, mostly to plants already coming.
- **Everything was rebuilt on 2026-12-23** and again on 2026-12-29, including the joint uncertainty runs, the side cases, the per-regime folders, `trade_sensitivity*.csv` and the political profile.
- **Magnets pilot:** its builder (`scripts/60`) had the same learning, contract and 45X faults. It was fixed and rerun on the same day; see [MAGNETS_FRONTIER.md](MAGNETS_FRONTIER.md).
- **Remaining limits:** learning counts from the first supported plant, although US LFP cell plants are already being built. Material plants last 20 years, so the few started in 2027 are credited slightly past their retirement in the 2045 test.

## Current results (rebuilt 2026-12-29)

These carry all corrections: the faults of 2026-12-22, [partner precursor counted once](PRECURSOR_COUNTED_ONCE.md), [the stockpile's real cost](STOCKPILE_AND_CAR_VALUE.md) and [what allied supply is worth](ALLIED_SUPPLY_CORRECTED.md). Federal cost, PV ($bn), untariffed. In brackets: the result of 2026-12-23, before the last of these. Every solve is a proven optimum.

### Security floors

| Scenario | 1-year cutoff | 3-year cutoff | Pipeline slips, 1-year | More EV exports, 1-year |
|---|---|---|---|---|
| Cells 50% by 2030 (not a plan, see below) | 16.0 (3.8) | 11.3 (2.2) | 17.4 (5.8) | 16.4 (4.7) |
| Cells 80% by 2030 (not a plan) | 34.1 (infeasible) | 29.7 (infeasible) | 49.5 (infeasible) | 37.9 (infeasible) |
| Cells 50% by 2035 | 6.7 (3.3) | 6.5 (3.8) | 10.2 (6.6) | 7.2 (3.6) |
| **Cells 80% by 2035** | **24.5** (20.0) | **26.3** (21.8) | **31.5** (27.5) | **26.4** (22.8) |
| NMC cells only, 80% by 2035 | 2.2 (1.7) | 1.6 (0.8) | 3.5 (2.8) | 2.7 (2.2) |
| LFP cells only, 80% by 2035 | 20.8 (17.2) | 20.5 (16.9) | 25.6 (22.8) | 21.7 (18.8) |
| Every stage 80% by 2035 (except pCAM) | 25.1 (20.7) | 27.4 (23.7) | 33.2 (29.4) | 27.3 (24.1) |
| Cells 80%, China cuts off the US only | 18.8 (16.2) | 22.2 (19.3) | 24.7 (23.2) | 20.3 (18.7) |
| Cells 80%, no stockpiles | 29.2 (24.4) | 27.4 (22.6) | 36.7 (32.1) | 31.5 (27.3) |
| Cells 80%, US supply and stockpiles only | 27.6 (infeasible) | 31.7 (infeasible) | infeasible, LFP 4 points short (infeasible) | 30.7 (infeasible) |
| Cells 80%, existing authorities | infeasible | infeasible | infeasible | infeasible |
| Graphite only, 80% by 2035 | 2.2 (1.7) | 5.7 (5.2) | 3.3 (2.9) | 2.8 (2.5) |
| Keep 70% of EV output | 3.7 (2.8) | 3.8 (2.9) | 7.3 (4.8) | 4.3 (3.4) |
| Keep 80% of EV output | 8.7 (4.6) | 9.4 (5.8) | 12.6 (8.0) | 9.5 (5.2) |
| Keep 90% of EV output | 19.1 (15.1) | 20.6 (17.6) | 30.5 (26.4) | 22.3 (18.7) |
| EV value weighed at 5% a year | 3.1 (3.3) | 3.6 (4.3) | 1.8 (1.8) | 3.8 (3.8) |

- **The 2030 rows are feasible only because the model lets any number of plants start in one year.** 50% by 2030 would need 14 US LFP cathode plants to start in 2027. 80% would need 27.
- **A pipeline slip is still the most expensive risk here:** it adds $7.0bn to the cost of 80% cells. Higher EV exports add $2.0bn, and a 3-year instead of a 1-year cutoff $1.8bn.
- **A 50% floor now costs slightly less for a 3-year cutoff than for a 1-year one.** Korean cathode makers are assumed to replace more of their Chinese iron phosphate over three years, so existing allied supply counts for more.
- **Buying from allies no longer decides whether 80% can be reached.** US supply and stockpiles alone now get there, for $3.1bn more. Before, the limit of 12 cathode plants put it out of reach.
- **Existing authorities still cannot reach 80%.** LFP cells are 69 points of demand short with the appropriation caps and 19 points short with unlimited money, because there is no authority for cell CfDs.

**What the 80% portfolio buys (1-year cutoff, $24.5bn):**

| | Bought | Federal cost ($bn) |
|---|---|---|
| LFP cells | 6 US plants (10 GWh each); 12 GWh a year of Korean cells | 10.9 |
| LFP cathode | 14 US plants (30 kt each): 4 start in 2027, 10 in 2030; 10 kt a year from Korea | 9.6 |
| NMC cathode chain | 2 US precursor plants; 49 kt a year of allied cathode | 2.1 |
| Graphite | 150 kt stockpile, the most allowed; 20 kt a year from allies | 1.9 |

How the other cases differ:

- **3-year cutoff:** 12 cathode plants, one precursor plant and four natural-graphite plants.
- **Slip:** nine LFP cell plants, one natural-graphite plant, and allied NMC cells and lithium.
- **More exports:** four precursor plants and one natural-graphite plant.

### Budget curve: lowest cell coverage (NMC or LFP) in 2035

Each run maximises coverage under the annual cap, then finds the cheapest portfolio that keeps it. The federal cost (PV, $bn) follows the coverage. The 2026-12-23 coverage is in brackets.

| Annual cap | 1-year | 3-year | Slip | Exports |
|---|---|---|---|---|
| $0 | 11% (25%) | 16% (26%) | 9% (23%) | 10% (24%) |
| Existing authorities | 16%, 0.5 (39%) | 23%, 0.5 (40%) | 14%, 0.5 (37%) | 15%, 0.5 (37%) |
| $250m | 25%, 2.3 (48%) | 33%, 2.3 (45%) | 23%, 2.3 (39%) | 24%, 2.3 (46%) |
| $500m | 42%, 5.1 (54%) | 45%, 5.5 (53%) | 39%, 5.2 (48%) | 40%, 5.2 (52%) |
| $1bn | 60%, 9.9 (66%) | 60%, 9.9 (65%) | 50%, 10.3 (56%) | 57%, 9.8 (63%) |
| $2bn | 76%, 22.8 (82%) | 74%, 21.2 (79%) | 67%, 22.6 (72%) | 73%, 21.7 (78%) |
| $4bn | 98%, 40.7 (98%) | 98%, 42.8 (99%) | 84%, 39.4 (86%) | 94%, 40.8 (94%) |

- **Small budgets lose the most.** $250m a year still pays for two US cathode plants. But the Korean cathode bought beside them now counts for much less, so coverage reaches 25%, not 48%.
- **$2bn a year no longer reaches 80%.** It stops at 76%.
- **The ceiling of about 98%** comes from the 10 supported US LFP cell plants and the 20 GWh of Korean LFP cells. More money cannot raise it. Both limits are judgements.
- **What each budget buys** (central, 1-year):
  1. Existing authorities: 60 kt a year of Korean LFP cathode and nothing else.
  2. $250m a year: two US LFP cathode plants and the same Korean cathode.
  3. $500m a year: six US cathode plants, 25 kt a year of Korean cathode and a 30 kt graphite stockpile.
  4. $1bn a year: ten US cathode plants, a 93 kt stockpile, 43 kt a year of allied NMC cathode and 17 GWh a year of Korean LFP cells.
  5. $2bn a year: 13 US cathode plants, five US LFP cell plants and three US precursor plants.

### Security, climate and cost

Minimum federal cost ($bn PV) for each pair of floors, 1-year cutoff, with the 3-year cutoff in brackets.

| Transition potential floor | No cell floor | Cells ≥ 50% | Cells ≥ 80% |
|---|---|---|---|
| None | 0 | 6.7, delivers 10 Mt (6.5, 35 Mt) | 24.5, delivers 28 Mt (26.3, 121 Mt) |
| 10 Mt | 1.9 (0.3) | 6.7 (6.5) | 24.5 (26.3) |
| 20 Mt | 4.1 (0.7) | 8.8 (6.5) | 24.5 (26.3) |
| 30 Mt | 9.4 (1.2) | 11.3 (6.5) | 25.1 (26.3) |
| 35 Mt | 11.7 (1.4) | 14.5 (6.6) | 27.0 (26.3) |
| 50 Mt | 31.8 (2.4) | 31.8 (7.3) | 36.2 (26.3) |
| 100 Mt (3-year only) | – (6.5) | – (10.6) | – (26.3) |
| 150 Mt (3-year only) | – (13.1) | – (15.9) | – (28.5) |

- **Climate and security pull further apart than before.** The $9.4bn portfolio that reaches 30 Mt leaves the weaker cell type at 11% coverage, the same as doing nothing. Before the correction it was 36%.
- **Security still buys climate value:** the 80% portfolio delivers 28 Mt at no extra cost, up from 23 Mt. Part of the rise is a lower starting point, because more deployment is lost with no new policy.
- **Reaching 30 Mt and 80% cells together** costs $0.7bn more than 80% cells alone.
- **This rests on a judgement:** the share of NMC plants that would not be built without support.

### Net-zero demand (`--demand=net_zero`, about 1,040 GWh of cells in 2035)

| Annual budget: lowest cell coverage (federal cost, PV $bn) | 1-year | 3-year | 1-year, option sizes × 4 |
|---|---|---|---|
| $0 | 4% | 6% | 4% |
| $250m | 9% (2.3) | 12% (2.3) | 10% (1.8) |
| $500m | 15% (5.1) | 17% (5.5) | 15% (4.5) |
| $1bn | 22% (9.9) | 22% (9.9) | 22% (9.9) |
| $2bn | 28% (22.6) | 27% (21.2) | 31% (18.8) |
| $4bn | 35% (35.0) | 35% (36.6) | 46% (43.9) |

- **No 2035 cell floor can be met with today's option sizes,** in either cutoff length. In a 1-year cutoff, 50% by 2035 leaves LFP 15 points short, and 80% leaves NMC 26 points and LFP 45 points short.
- **50% by 2030 is now feasible on paper,** at $48.8bn. It rests on unlimited cathode plant starts, so do not use it.
- **With every option size multiplied by 4,** 50% cells by 2035 costs $49.2bn and 80% costs $90.3bn ($41.5bn and $84.1bn before). NMC-only 80% costs $13.3bn and LFP-only 80% $72.0bn. The multiplier does not apply to LFP cathode plants, which have no limit.
- **Bigger options hardly help below $2bn a year.** At $1bn a year coverage is 22% either way.
- **Weighing EV value at 5% a year** spends $6.3bn (1-year), and $67.4bn of the $95.9bn of EV value at risk is still lost. For a 3-year cutoff it spends $10.3bn.

### Duties (80% cells by 2035, 1-year cutoff, $bn PV)

| Regime | Federal cost | Buyer cost | National cost | National cost, 50% cells |
|---|---|---|---|---|
| No tariffs | 28.0 | – | **18.3** | **4.7** |
| MFN only | 26.1 | 7.1 | 19.0 | 5.7 |
| Cells only | 15.6 | 61.5 | 19.2 | 9.1 |
| Storage LFP only | 10.1 | 59.4 | 22.0 | 10.5 |
| Current without forced-labour 301 | 13.3 | 56.5 | 25.6 | 15.0 |
| Materials only | 19.3 | 20.5 | 26.4 | 14.4 |
| Current (Dec 2026) | 9.3 | 73.9 | 28.8 | 17.6 |
| + excess-capacity 301 | 6.6 | 89.0 | 35.9 | 24.5 |

- **No tariffs is still the cheapest choice for the country,** at 50% and at 80%. Current duties cost it $10.5bn more for 80% cells and $13.0bn more for 50%.
- **Duties shift the bill:** current duties cut the federal cost of 80% cells by $18.7bn, and buyers pay $73.9bn more.
- **With no new money,** duties raise the lowest cell coverage from 10% to 12% (current) or 14% (excess-capacity). Duties on their own now buy very little security.

### Joint uncertainty

*Rerun 2026-12-29 on the correction of 2026-12-28.* `scripts/64_portfolio_uncertainty.R` draws 42 inputs together, 100 times, and solves each draw without duties and with today's duties. Inputs in one group move together, so 21 values are drawn independently. All 600 solves finished: none failed to build and none stopped at the time limit.

p05–p95 with the median in brackets, $bn PV unless stated. The second line of each row is the run of 2026-12-23. The random draws are the same in both runs, so the two lines compare like with like.

| | No tariffs | Current duties |
|---|---|---|
| 80% cells: draws where the floor can be reached | **62 of 100** | **76 of 100** |
| … 2026-12-23 | 66 | 76 |
| 80% cells: federal cost, where reachable | **13.3–37.4 (26.7)** | **3.5–20.0 (10.5)** |
| … 2026-12-23 | 10.9–34.3 (23.9) | 2.4–18.3 (9.3) |
| 50% cells: federal cost (always reachable) | **4.6–22.5 (9.3)** | **0.8–8.5 (2.5)** |
| … 2026-12-23 | 1.9–19.8 (5.4) | 0.1–6.3 (1.2) |
| No new money: lowest cell coverage, 2035 | **6–14% (10%)** | **7–22% (13%)** |
| … 2026-12-23 | 16–29% (22%) | 20–36% (25%) |
| Buyer cost of the duties | – | 49–106 (75) |
| Deployment lost, 2035 | – | 15–41 GWh (25) |
| Emissions from lost deployment, 2035 | – | 3.0–9.3 Mt (5.2) |

**The cost range for 80% leaves out the hardest draws.** It covers only draws where 80% can be reached. Without duties, those have a median LFP demand of 221 GWh; the 38 left out have 271 GWh. If the 38 count as dearer than all the others, the middle draw costs about $31.9bn, not $26.7bn. The 50% row has no such bias.

**What decides whether 80% can be reached: demand for LFP cells against the limits on LFP cells.**

- **Demand separates the draws almost cleanly.** Without duties, every draw with more than 253 GWh of LFP demand in 2035 fails, and every draw below 232 GWh succeeds. The central case has 225 GWh. Storage demand matters most (rank correlation with failure 0.65), then EV demand (0.43).
- **The binding limits are the ten US LFP cell plants and the 20 GWh of Korean LFP cells.** This is inferred: the results store only a total shortfall, not which stage falls short. The most trusted LFP cells the settings allow are the pipeline, 76.5 GWh from ten plants, and 27.2 GWh of allied cells (7.2 existing, 20 new Korean) times the delivery rate. At central values that is 203 GWh, which reproduces the 98.2% ceiling above. Where 80% of LFP demand is above this line, 80% should fail. The rule picks out 36 of the 38 failures and no others. The other two have the highest NMC demand of all 100 draws.
- **Removing the limit on US LFP cathode plants therefore rescued no draw.** All 34 draws that failed before still fail. Four more now fail because allied cells are delivered at 75–100% and not always in full: with full delivery, all four pass the same test.
- **With today's duties the same 24 draws fail as before.** The rule explains 18. One of the other six has very high NMC demand. The cause of the other five is not established.
- **Duties make 80% reachable in 17 more draws and unreachable in three.** They help mostly by cutting deployment (15–41 GWh). In the three, US LFP cell plants are cheaper than in any other draw. A likely reason is that the market would then build some of the ten candidate plants anyway, so support adds less. Read this as a reason to look again at the LFP cell limits, not as a case for duties.

**What decides the cost.** Figures are weights from a regression on ranks (0 = no effect, about 1 = decides everything; it explains 88–94% of the variation in ranks). 2026-12-23 in brackets.

| Input | 80%, no tariffs | 50%, no tariffs | 80%, current duties | 50%, current duties |
|---|---|---|---|---|
| EV demand | 0.89 (0.85) | 0.62 (0.65) | 0.71 (0.74) | 0.57 (0.70) |
| Storage demand | 0.59 (0.60) | 0.53 (0.61) | 0.45 (0.52) | 0.28 (0.44) |
| **US LFP cathode plant cost** | **0.29 (0.17)** | **0.43 (0.24)** | **0.34 (0.25)** | **0.74 (0.49)** |
| US cell plant cost | 0.36 (0.39) | small | 0.33 (0.33) | small |
| EV LFP share | 0.29 (0.30) | 0.23 (0.24) | 0.18 (0.22) | 0.25 (0.29) |
| Chinese prices | −0.25 (−0.21) | small | −0.35 (−0.32) | small |

- **Demand is still the largest driver, with one exception.** For 50% under today's duties, the cost of US LFP cathode plants now matters more than either kind of demand.
- **Cathode plant cost matters more everywhere,** because the portfolios now build cathode and do not buy it from Korea.
- **The two new or changed judgements move cost little within their ranges.** The share of Chinese iron phosphate at Korean makers has a weight of 0.09 for 50% cells without duties and is lost in the noise for 80%. The delivery rate is about −0.1.

**Where the central case sits.** On the same no-tariff basis it costs $28.0bn for 80% and $7.9bn for 50%.

- **For 50% it is on the low side:** the median draw costs $9.3bn. The draws are centred on harder conditions than the central case. Most ranges stretch further up than down (EV demand 75–230–460 GWh, storage 100–150–220 GWh), and two can only or mostly get worse: US NMC cathode output (79–96 kt, central 96) and allied delivery (75–100%, central 90%). The median draw has 234 GWh of LFP demand, not 225.
- **For 80% it is slightly above the median of the reachable draws ($26.7bn),** but only because the hardest draws have dropped out. Against all 100 draws it too is on the low side: 33 are cheaper.
- **With today's duties** both are on the low side: $9.3bn against $10.5bn, and $1.8bn against $2.5bn.

**The federal saving from duties is always far below what buyers pay.** In the same draw, duties save $9.3–22.8bn (median $16.8bn) on 80% cells, over the 59 draws where both can be solved, and $3.6–15.8bn ($6.5bn) on 50%. Buyers pay at least 2.8 times the 80% saving in every one of the 59.

## Correction of 2026-12-23: partner precursor counted once

`baseline.central.pcam.par` credited 85–110 kt a year of Korean and Japanese pCAM to US cathode plants. The same precursor was already inside partner NMC cathode (`cam_nmc.par`), and `PCAM_ALLY_OFFTAKE` could buy 40 kt more of it. The baseline is now zero and the option is off. The old treatment is the named case `precursor_twice` (`scripts/61 --case=precursor_twice`).

*2026-12-29: the figures in this section are superseded by the [correction of 2026-12-28](ALLIED_SUPPLY_CORRECTED.md). They show what this change did at the time.*

- **Protecting EV output is no longer cheap.** Keeping 70% of it costs $2.6bn, not $0.2bn.
- **80% NMC cells now cost $1.7bn, not nothing.** 80% of both cell types costs $19.6bn, not $17.9bn.
- **50% cells and coverage with no new money are unchanged:** $3.1bn and 25%. LFP sets both.

**Stockpile costs changed again the same day:** a stockpile now costs about 71% of its price, not 10%, which adds $0.1-0.5bn to portfolios that hold one. See [STOCKPILE_AND_CAR_VALUE.md](STOCKPILE_AND_CAR_VALUE.md).

Every table before and after, and why each figure moved: [PRECURSOR_COUNTED_ONCE.md](PRECURSOR_COUNTED_ONCE.md). Current figures: [Current results](#current-results-rebuilt-2026-12-29).

## Reading the results

A cell floor is a floor on the whole chain behind the cells. Runs are untariffed (no `--trade`), with demand anchored on today's duties. The floor and budget tables are under [Current results](#current-results-rebuilt-2026-12-29). The tables of 2026-12-21 that stood here (80% cells at $12.8bn) are superseded and were removed on 2026-12-29; they remain in the file's git history.

### What the links change

| | Unlinked (`_nolinks`) | Linked |
|---|---|---|
| Cells 80% by 2035 | $10.9bn | $24.5bn |
| Coverage with no new money | 53% | 11% |

Without links, the model would count US cell plants as running whatever their inputs. It would build six LFP cell plants and no cathode plants.

### Where coverage stands with no new money (2035, 1-year cutoff)

Source: `stage_coverage.csv`, `trusted_supply`. This is the trusted supply each stage can deliver as solved, with the portfolio fixed. The 2026-12-23 values are in brackets where they changed.

| Stage | Trusted share of demand |
|---|---|
| Lithium | 69% |
| NMC cells | 48% (51%) |
| NMC CAM | 46% (52%) |
| Graphite | 33% (35%) |
| LFP cells | 11% (25%) |
| LFP CAM | 10% (25%) |
| pCAM (for US cathode plants) | 1% |

**LFP cathode alone now sets the lowest cell coverage.** After NMC cells take their share, the trusted graphite left over could feed about twice as many LFP cells as the trusted cathode can. NMC cells are held back by NMC cathode.

### Investment, jobs and emissions

See [OUTCOMES.md](OUTCOMES.md). For 80% cells by 2035 (1-year cutoff):

- **Investment:** $11.3bn of US plants, of which $3.4bn is private.
- **Jobs:**
  - about 4,400 additional direct jobs;
  - about 6,600 total local jobs;
  - 220–3,100 national net jobs (a judgement range).
- **Emissions:**
  - production location: about 4.0 Mt CO2e avoided over plant lifetimes;
  - deployment kept going if the cutoff happens: about 28 Mt (121 Mt for a 3-year cutoff).
- **EV output:** see "EV assembly at risk".
- **GDP, supplier jobs and trade:** about $1.6bn of GDP a year and 8,500 gross jobs, including US suppliers. Imports from China fall by $3.7bn a year, and the battery trade deficit narrows by $1.5bn. See [ECONOMIC_IMPACT.md](ECONOMIC_IMPACT.md).

### Who pays: trade regimes (`--trade=none|current|excess_capacity`)

*Updated 2026-12-29 on the correction of 2026-12-28. Demand is US-assembled EVs plus storage. Chinese LFP storage cells pay 40.9% under current duties, and the excess-capacity 301 adds 7.5 points on lines already paying the forced-labour 301. The national-cost comparison is in "Tariffs as a choice" below.*

Method: [PRICE_DEPLOYMENT_DESIGN.md](PRICE_DEPLOYMENT_DESIGN.md). Each regime does the following:
- **Duties.** It sets US duties on Chinese supply at each stage.
- **Prices.** The duties pass through to US prices at each stage (in proportion to Chinese supply's share in setting the price) and cascade through the input intensities to cells.
- **Demand.** EV and storage demand respond to the cell price.
- **US plants.** They earn the higher market price and pay more for tariffed inputs. Their social value stays at untariffed prices, because duties are transfers.
- **Allied offtake.** Premiums shrink by the price rise.
- **Market response.** The market builds more US capacity on its own: the rise in the counterfactual investment probability, capped at the 2035 import gap.

The configured demand (US-assembled EVs plus storage) is projected under today's duties, so `current` reproduces it and `none` is the untariffed counterfactual. Buyer cost and revenue are PV over the model's fiscal horizon (2027–2052, 3%).

| 2035, 1-year cutoff | Untariffed (`none`) | Current duties (Dec 2026) | + pending excess-capacity 301 |
|---|---|---|---|
| Cell price rise, NMC / LFP ($/kWh) | 0 / 0 | 5.4 / 16.7 | 7.3 / 19.7 |
| Deployment lost vs untariffed, 2035 | – | 23 GWh: EV 5.8, storage 17.6 | 28 GWh |
| Certain deployment emissions | – | 5.5 Mt per year of deployment | 6.8 Mt |
| Buyer cost (PV) | – | $74bn | $89bn |
| … returned as tariff revenue (gross, before new policy) | – | $43bn | $49bn |
| … deadweight loss | – | $2.5bn | $3.6bn |
| Coverage with no new money | 10% | 12% | 14% |
| Federal cost, 50% cells | $7.9bn | $1.8bn | $1.2bn |
| Federal cost, 80% cells | $28.0bn | $9.3bn | $6.6bn |
| Transition potential of the 80% portfolio, if the cutoff happens | 30 Mt | 28 Mt | 27 Mt |
| … expected per year at a 5%/yr cutoff probability | 1.5 Mt | 1.4 Mt | 1.3 Mt |

What it says:

- **Tariffs move the cost of security from taxpayers to buyers, at a steep exchange rate.** Today's duties cut the federal cost of 80% trusted cells by about $19bn. Buyers pay about $74bn more:
  - about $43bn comes back as gross tariff revenue (less once the imports the portfolio displaces are netted out; see "Tariffs as a choice");
  - most of the rest is a transfer to US and allied producers;
  - about $2.5bn is a real efficiency loss.
- **The climate cost is certain; the climate benefit of security is insurance.** Current duties lose about 23 GWh of deployment a year by 2035, about 5.5 Mt of lifetime emissions per year of deployment. The 80% portfolio's insurance value is about 28 Mt if a 1-year cutoff happens, or about 1.4 Mt a year at a 5% annual cutoff probability.
- **Duties make a fixed budget go further.** At $1bn a year the transition potential is 14 Mt untariffed and 31 Mt under current duties. A cutoff would still have to be about a one-in-three chance every year for that gain to offset the certain 5.5 Mt.
- **Tariffs buy little security on their own.** The market builds some US cathode and LFP cells without support, but coverage with no new money rises only from 10% to 12% (current) and 14% (excess-capacity).
- **Under current duties the 80% portfolio leans on the market.** It supports ten US LFP cathode plants and counts on eight second-wave sites that the market might build with 45X only. Each of those stands for a small extra chance of a plant, not a whole plant.
- **Storage carries most of the lost GWh; EVs most of the lost emissions.** Of the 23 GWh lost in 2035, 17.6 GWh is storage. EVs account for 3.7 of the 5.5 Mt, because an EV GWh avoids more. Storage is mostly Chinese LFP, while US EV cells are mostly NMC from Korean- and Japanese-owned US plants.

**Sensitivity** (`scripts/63_portfolio_trade_sensitivity.R`; `trade_sensitivity_summary.csv`).
- **Rerun 2026-12-29** on the correction of 2026-12-28.
- **Method.** Each judgement parameter moves to its low and high value one at a time, under current duties against untariffed, for 2035 with a 1-year cutoff.
- **Solves.** All are optimal, and none hit the time limit.

| Case | Federal cost, 80% cells: untariffed → current ($bn) | Buyer cost PV ($bn) | Of which revenue ($bn) | Deployment lost 2035 (GWh) | Emissions (Mt per year) |
|---|---|---|---|---|---|
| Central | 28.0 → 9.3 | 74 | 43 | 23 | 5.5 |
| EV demand elasticity −0.9 / −2.8 | 27.8 / 29.0 → 9.3 | 74 | 43 | 20 / 26 | 3.4 / 7.1 |
| EV pass-through 0.5 / 1.0 | 27.8 / 28.0 → 9.3 | 74 | 43 | 21 / 24 | 3.8 / 5.9 |
| Storage elasticity low / high | 27.0 / 32.9 → 9.3 | 74 | 43 | 15 / 46 | 4.6 / 7.7 |
| Border pass-through 0.8 / 1.0 | 27.6 / 28.9 → 11.1 / 8.8 | 63 / 79 | 44 / 43 | 20 / 25 | 4.7 / 5.9 |
| Chinese price-setting share low / high | 27.3 / 29.4 → 13.6 / 7.2 | 49 / 96 | 44 / 43 | 15 / 30 | 3.5 / 7.6 |
| Market response none / double | 28.0 → 9.3 / 9.3 | 74 | 45 / 43 | 23 | 5.5 |
| Chinese cell price low / high | 27.5 / 29.2 → 10.8 / 8.0 | 62 / 86 | 37 / 49 | 19 / 28 | 4.7 / 6.4 |
| Forced-labour 301 struck down | 27.9 → 10.8 | 72 | 40 | 23 | 5.3 |

What holds across every case:

- **Today's duties cut the federal cost of 80% trusted cells by $13.7–23.6bn**: from $27–33bn untariffed to $7–14bn.
- **Buyers pay $49–96bn PV more**, 3.1–4.3 times the federal saving.
  - Tariff revenue returns $37–49bn of that, gross, before netting the imports the portfolio displaces.
  - The rest is a transfer to US and allied producers and an efficiency loss.
- **Lost deployment is 15–46 GWh in 2035**, worth 3.4–7.7 Mt of lifetime emissions a year.
  - Storage elasticity and Chinese supply's share in setting the price move it most.
  - The demand elasticities move only the lost deployment, not buyer cost, because demand is anchored on today's duties.
- **The market response barely matters for the cost of 80% cells.** Current duties save $18.7bn with or without it. It moves coverage with no new money under current duties a little: 11% without it, 12% central and 14% with it doubled.

Caveats:
- **Judgements, tested one at a time only.** Pass-through to vehicle and storage prices, the storage demand responses, Chinese supply's share in setting each price, and the investment-response calibration behind the market response are all judgements. They are tested one at a time above, not in combination. The `no_forced_labour_301` case keeps graphite options at the tariffed graphite price.
- **Forced-labour 301 coverage.** Coverage of graphite and LFP cathode is inferred from collected rates, and the action is under challenge.
- **The legacy base dataset is a hybrid.** Without `--trade`, it prices Chinese supply untariffed but keeps today's demand. Compare regimes with `--trade=none`.
- **Solver limits.** With HiGHS, no solve in the refreshed runs hit the time limit (`scenario_summary.csv`, `time_limited`).

### Tariffs as a choice: which trade regime is best? (phase 2, 2026-12-18)

*Rerun 2026-12-29 on the correction of 2026-12-28.*

`scripts/65_portfolio_trade_choice.R` builds each regime on a menu of eight and solves the security floors under each. It then compares the regimes on national cost: the real cost to the US.
- **National cost counts:**
  - the portfolio's resource cost above untariffed prices, including plants the market builds only because of the duty;
  - the excess burden of net public funds (0.2 × federal cost less tariff revenue);
  - the efficiency loss on forgone deployment;
  - the rent paid to allied suppliers, including on allied offtake.
- **National cost excludes** tariff revenue and domestic producer rents, which are transfers within the US.
- **Revenue is net of the imports the portfolio displaces.** Method: [PRICE_DEPLOYMENT_DESIGN.md](PRICE_DEPLOYMENT_DESIGN.md), phase 2.

Inputs behind the rerun:
- EV demand rebased to US-assembled EVs (150 / 230 GWh), anchored on current duties.
- **Corrected duties** ([PRICE_DEPLOYMENT_DESIGN.md](PRICE_DEPLOYMENT_DESIGN.md), section 1):
  - Chinese LFP storage cells pay 40.9% under `current`, not 28.4%.
  - The excess-capacity 301 adds 7.5 points, not 20, on lines already paying the forced-labour 301, and none on 232-covered EV cells.
- EV LFP share 0.15 in 2030, storage 130 / 150 GWh, a domestic NMC cell option, Canadian partner values, and the HiGHS solver.

**80% trusted cells by 2035** (1-year cutoff, $bn PV 2027–52):

| Regime | Federal cost | Tariff revenue (net) | Buyer cost | Rent to allies | National cost | … without the 0.2 revenue credit | Lost-deployment emissions, 2035 |
|---|---|---|---|---|---|---|---|
| No tariffs | 28.0 | – | – | – | **18.3** | **12.7** | – |
| MFN only | 26.1 | 1.6 | 7.1 | 1.6 | 19.0 | 14.1 | 0.5 Mt |
| Cells only | 15.6 | 7.0 | 61.5 | 3.8 | 19.2 | 17.5 | 4.3 Mt |
| Storage LFP only | 10.1 | 13.3 | 59.4 | 7.3 | 22.0 | 22.6 | 4.0 Mt |
| Current without forced-labour 301 | 13.3 | 12.6 | 56.5 | 12.3 | 25.6 | 25.5 | 4.3 Mt |
| Materials only | 19.3 | 11.9 | 20.5 | 12.6 | 26.4 | 24.9 | 1.7 Mt |
| Current (Dec 2026) | 9.3 | 17.4 | 73.9 | 14.8 | 28.8 | 30.5 | 5.5 Mt |
| + excess-capacity 301 | 6.6 | 19.8 | 89.0 | 20.7 | 35.9 | 38.6 | 6.8 Mt |

- **50% cells, national cost:** $4.7bn untariffed, against $9.1bn for cells only, $10.5bn for storage LFP only, $17.6bn for current and $24.5bn for excess capacity.
- **Federal cost under `none` is higher than in the main runs** ($28.0bn against $24.5bn for 80%). Demand is anchored on current duties, so removing them raises deployment.

What it says:

- **No tariffs is still the cheapest way to buy battery security for the country.** It wins at 50% and 80%, with or without the revenue credit, and under every buyer-cost and emissions limit tested (`trade_choice_picks.csv`).
- **Current duties cut federal cost by $18.7bn for 80% cells.** But buyers pay $74bn, and national cost is $10.5bn above no tariffs.
- **Narrow tariffs still cost less than broad ones.**
  - For 80% cells, cells only costs $0.9bn more than no tariffs and storage LFP only $3.7bn more.
  - For 50% cells, they cost $4.5bn and $5.8bn more.
- **The ranking of two regimes depends on the target.** Materials-only duties cost more than today's duties without the forced-labour 301 at 80%, and less at 50%. Without the revenue credit they cost less at both.
- **The excess-capacity 301 is still the worst option.** National cost is $17.6bn above no tariffs.
- **With no new money,** current duties raise lowest cell coverage from 10% to 12%, and the excess-capacity 301 to 14%. Buyers pay $74–89bn for that.

Limits:
- **The revenue adjustment is approximate.** Imports displaced are measured as trusted supply in the cutoff state, against the same regime's no-new-money run, and phase in linearly to 2035.
- **Some rents are not counted.** Duty-driven rents on allied joint-venture output (`CAMN_ALLY_JV`) are not netted precisely.
- **The ranking holds with the judgement parameters at their central values.** The parameters were tested one at a time in phase 1, but the regime menu has not been run across them.

#### Joint uncertainty (`scripts/64`)

Rerun 2026-12-29: see [Joint uncertainty](#joint-uncertainty) under Current results. The run of 2026-12-20 that stood here is superseded and remains in the file's git history. The regime menu and national cost were not run across the draws, so the ranking above remains a central-values result.

### EV assembly at risk: a valued outcome (2026-12-20)

Method: [EV_ASSEMBLY_DESIGN.md](EV_ASSEMBLY_DESIGN.md), "What was built".

These runs use EV demand rebased to US-assembled EVs including exports: 150 / 230 GWh, down from 220 / 270. They are untariffed and use the HiGHS solver.

A cutoff that leaves US cells short stops the EV share of that shortfall. Each lost vehicle costs the country the real-loss share of $19.1k of value added. The figures below are for a cutoff in 2035.

**EV output lost in a 2035 cutoff** (updated 2026-12-29; central, 1-year; 3-year in brackets):

| Portfolio | Federal cost ($bn PV) | EVs lost (thousand) | EV value lost ($bn) | Value protected vs no new policy ($bn) |
|---|---|---|---|---|
| No new policy (B0) | 0 | 1,057 (3,629) | 17.2 (34.7) | – |
| **Expected-value optimum** (`EVVALUE_EXPECTED`) | **3.1 (3.6)** | 531 (1,938) | 8.6 (18.5) | 8.6 (16.2) |
| Value lost ≤ 30% of value at risk | 3.7 (3.8) | 498 (1,917) | 8.1 (18.3) | 9.1 (16.4) |
| Value lost ≤ 20% | 8.7 (9.4) | 332 (1,278) | 5.4 (12.2) | 11.8 (22.5) |
| Value lost ≤ 10% | 19.1 (20.6) | 166 (639) | 2.7 (6.1) | 14.5 (28.6) |
| Cells 80% | 24.5 (26.3) | 332 (1,278) | 5.4 (12.2) | 11.8 (22.5) |

Value at risk is $27.0bn for a 1-year cutoff and $61.0bn for a 3-year cutoff. That is the loss if no trusted cells reached EV lines.

With the export opportunity (`--demand=export`), the no-policy loss is $20.2bn and the expected-value optimum spends $3.8bn.

What it says:

- **More EV output is at risk than the earlier runs showed.** With no new policy a 1-year cutoff costs $17.2bn of value, not $15.1bn, because less allied cathode and fewer allied cells arrive.
- **Protecting EV output is much cheaper than protecting all cells.** The expected-value optimum spends $3.1bn and protects $8.6bn. The 80% cell floor costs $24.5bn and protects $11.8bn. A 20% loss cap protects the same $11.8bn for $8.7bn, because it leaves storage cells exposed.
  - Most EV value is in NMC cells. US cathode plants lack trusted precursor, so the optimum supports five US precursor plants and buys a 46 kt graphite stockpile.
  - It buys nothing for LFP. The weaker cell type stays at 11% coverage.
- **A stockpile alone is no longer worth buying.** With no US plants or allied purchases allowed, the model buys nothing (`leave_one_out.csv` in the memo data). Cathode runs out before graphite does.
- **Returns fall steeply.**
  - Going from a 30% to a 20% loss cap costs $5.0bn more to protect $2.7bn more.
  - Going from 20% to 10% costs $10.4bn more to protect another $2.7bn.
  - The extra money buys LFP cathode and cell CfDs, and the vehicles they protect are mostly LFP EVs.
- **The weight is a judgement.** `EVVALUE_EXPECTED` uses a 5% annual cutoff probability on cutoffs from 2034 to 2052, discounted at 3% (weight 0.60 per $ of value kept). The value per vehicle uses judgement-based lost and social shares, so treat its cost as an order of magnitude.
- **Not counted:**
  - storage value;
  - EV deployment emissions, which the climate term covers;
  - non-cell exposure such as magnets and chips.

  Reported EV losses allocate shared inputs to EV cells first. They can differ from `stage_coverage.csv`, which weights every flow equally.

### Net-zero demand (`--demand=net_zero`)

US cell demand in 2035 on a path to net zero by 2050 is about 1,040 GWh. That is EV 810, on the US-assembled basis, plus storage 230, against 380 GWh in the central case. Source: `research/net_zero_demand.md`, rebased in `research/ev_demand_basis.md`. No US-specific source exists; the figure scales global IEA NZE. Everything else (pipeline, partners, options) stays at the central case, and domestic NMC cells are capped at the pipeline's output (`pipeline_dom`). Results are under [Current results](#current-results-rebuilt-2026-12-29).

- **Every 2035 cell floor is infeasible with today's option set.** LFP is the tighter gap.
- **Why coverage stops at 35%:** the option sizes were set for central demand. The LFP programme allows at most 10 cell plants, and the NMC cell programme 6. US LFP cathode plants no longer have a limit, so they are not what stops it.
- **In GWh,** 35% is about 365 GWh of trusted cells, more than the central 80% target protects (about 300 GWh).

### Security, climate and cost together (`frontier_cost_transition.csv`)

The optimiser can now target climate directly. The climate measure is transition potential: emissions avoided because EV and storage deployment continues during a cutoff, in Mt CO2e net of the no-new-policy baseline. It is conditional on the cutoff and not probability-weighted. The table is under [Current results](#current-results-rebuilt-2026-12-29). Method: [PORTFOLIO_MODEL_SPEC.md](PORTFOLIO_MODEL_SPEC.md), "Climate term".

The trade-offs (updated 2026-12-29):

- **Climate and security buy different things.**
  - The cheapest climate portfolio protects NMC deployment first. It buys allied NMC cathode, US precursor plants and a graphite stockpile. Allied NMC cells join from 20 Mt, and US NMC cell plants from 30 Mt. NMC cells avoid more emissions per GWh than storage LFP cells.
  - It reaches 15 Mt for $2.8bn and 20 Mt for $4.1bn. At 20 Mt the lowest cell coverage is only 11%, because LFP storage is left exposed.
- **Security already buys most of the climate value.**
  - An 80% cell floor delivers 28 Mt (1-year) or 121 Mt (3-year) at no extra cost.
  - Raising that to 35 Mt (1-year) adds $2.5bn. Raising it to 150 Mt (3-year) adds $2.2bn.
- **A 3-year cutoff makes climate insurance cheap.** About 35 Mt costs $1.4bn and 100 Mt costs $6.5bn. This is because more deployment is lost, not deferred, in a long cutoff (forgone share 0.6 against 0.35–0.4).
- **The 1-year ceiling is above 50 Mt and below 75 Mt.** Getting from 35 Mt to 50 Mt without a cell floor costs $20bn more.

## What it says

1. **The NMC chain has enough cell plants but not enough trusted cathode.**
   - Trusted NMC cells reach about half of 2035 demand (48% of 173 GWh) in a cutoff with no new money. 80% costs $2.2bn: two US pCAM plants, 49 kt a year of Korean or Japanese cathode and a small graphite stockpile.
   - Korean and Japanese cathode survives at 55–80% before the 90% delivery rate, and supplies nearly all the trusted NMC cathode.
   - US cathode plants need about 93 kt of pCAM and have about 1 kt of trusted supply. Ascend's Kentucky plant was sold in bankruptcy, and no record shows partner pCAM on offer to them.
2. **LFP is the gap, and cathode is the weakest link in it.**
   - LFP demand rises to 207 GWh by 2035, two-thirds stationary storage.
   - Domestic LFP cathode is almost nil: 9–11 kt, against 445 kt of demand. Korean supply adds little in a cutoff, because its makers depend on Chinese iron phosphate. Together they cover 10%.
   - LFP drives the cost of 80% trusted cells: 80% of LFP alone costs $20.8bn, against $24.5bn for both cell types.
   - Conversions of EV lines to LFP for storage (StarPlus Kokomo, Samsung SDI New Carlisle, LGES Lansing) raised the LFP cell pipeline by about 12 GWh. Those lines need cathode the US does not have.
   - A lower floor (cells 50%: $6.7bn), a deferral plan for storage deployment in a cutoff, or valuing EV output directly (`EVVALUE_EXPECTED`: $3.1bn) would cost far less. That trade-off is a policy choice, not a model output.
3. **The plan is now to build cathode in the US, not to buy it from allies.** The 80% portfolio supports 14 US LFP cathode plants and buys 10 kt a year from Korea. New allied purchases and stockpiles alone reach only 16% coverage. Whether 14 plants can be built, and supplied with iron, is the main open question behind the $24.5bn.
4. **Graphite is no longer the first limit, but it still matters.** It covers 33% with no new money. The 80% floor uses the whole 150 kt stockpile and 20 kt a year of allied graphite. Without stockpiles 80% costs $4.7bn more and needs four natural-graphite plants. A 3-year cutoff needs the same four plants.
5. **Embedded China content matters.** Ignoring it understates the cost of 80% cells by more than half ($10.9bn vs $24.5bn) and overstates no-money coverage (53% vs 11%).
6. **Existing authorities are far from enough.**
   - There is no authority for cell CfDs.
   - The appropriated money ($0.67bn in FY27, falling to about $0.1bn after FY29) buys 16% coverage for about $0.5bn PV. It all goes on Korean LFP cathode. Before the correction the same money appeared to buy 39%.
7. **Disruption length and scope:**
   - a 3-year cutoff adds about $1.8bn;
   - a US-only cutoff saves about $5.7bn, because allies then keep their Chinese iron phosphate, and seven US cathode plants are enough.
8. **If the pipeline slips, 80% by 2035 costs $31.5bn** instead of $24.5bn, and 50% costs $10.2bn instead of $6.7bn.

## Caveats

- **LFP shares and storage demand.** The EV LFP share (15%/30%; at the rebased 150 GWh the 2030 share could be nearer 25%) and the storage GWh are judgements; S&P implies a lower North American LFP share. Storage duration (3.8 h) is high against the 2025 average of 2.7 h. The LFP result is sensitive to all three. In the memo's stress runs, 80% costs $5.3bn if EV and storage demand are both low, and is out of reach by 20 points if both are high (`pam_battery_memo/data/stress.csv`). A lower EV LFP share on its own is the next sensitivity to add.
- **Survival factors** for partner inputs are judgements calibrated on 2025 trade, which is partly destocking. With 2024 trade they would be lower.
  - Electrolyte (LiPF6), separators, copper foil and nickel/cobalt sulphates are not traced, and neither is the iron phosphate that US cathode plants would use. [INPUT_SCREEN.md](INPUT_SCREEN.md) tests them on a side copy of the model (rerun 29 December): with all of them required, the 80% portfolio covers about 42% at central values (3% to 80%). Salt and separator limit it most.
  - Chinese ownership of Indonesian nickel intermediates is folded into the pCAM factor only.
- **Partner baselines** (LFP CAM 65 kt, NMC CAM 136 kt to the US, no pCAM for US cathode plants) are judgements; no dataset tracks them. Zero pCAM is the strict reading: Korea makes more non-China pCAM than its US-bound cathode needs (about 103 kt against 47 kt), but no record shows any of it open to US cathode plants.
- **US plants that depend on Chinese inputs** do not qualify for 45X after the material-assistance thresholds rise (60% in 2026, 85% from 2030). The model assumes CfD plants comply. Compliant inputs may cost more than assumed.
- **Programme caps** (10 LFP cell plants, 20 GWh of Korean LFP cells) set the coverage ceiling and, by inference, stop 80% in most of the uncertainty draws that fail. They are throughput judgements. US LFP cathode plants have no cap, and nothing in the model slows a building programme.
- **Lithium.** Hydroxide-ready supply is tighter than total lithium: about 20 kt of the allied surplus. The model has one lithium stage.
- **Stockpiles** assume the material stays usable. Holding costs are judgements.
- **Plant data** for pCAM and LFP cathode come partly from snippets (EA-2229 is primary). See the research notes.
- **Graphite and magnet pilots.** The 45X correction (current-law phase-down, tax counted for 45X years only) lowered their costs by 2–4%. Their outputs were rerun on 2026-12-12; the tables in `GRAPHITE_FRONTIER.md` and `MAGNETS_FRONTIER.md` give the earlier values, with a dated note.
