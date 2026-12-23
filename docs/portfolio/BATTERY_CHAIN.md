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
| Partner LFP cathode | 0.40 | 0.65 | Chinese lithium and FePO4 `[J]` |
| Partner pCAM (no effect while the partner baseline is zero) | 0.80 | 0.90 | Chinese-owned Indonesian nickel `[J]` |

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
| NMC CAM | 74 → 96 kt (75 → 97) | 140 → 170 kt | 38 → 50 |
| LFP CAM | 8.8 → 10.5 kt (4.6 → 4.9) | 65 → 100 kt | 0 → 2.5 |
| Graphite | 30 → 45 kt (28 → 42) | 74 kt | 5 → 15 |
| NMC cells | 90% of demand (pipeline output, 224 GWh in 2030, exceeds NMC demand) | 5% | 65% |
| LFP cells | 93 → 102 GWh (81 → 89; StarPlus Kokomo and Samsung SDI New Carlisle converted to LFP for storage) | 5 GWh | 62 → 74 |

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

## Corrections of 2026-12-22

The PAM battery memo exposed four faults, and checking the fixes found a fifth. **The tables from "Results" onward predate these fixes unless this section gives a newer figure.** Current central figures are in `outputs/portfolio/pilot_battery_chain/`, duty regimes in `trade_choice.csv` and joint uncertainty in `uncertainty_summary.csv`.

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

Joint uncertainty, 100 draws of 40 inputs, p05–p95 with the median in brackets ($bn PV). These replace the 2026-12-20 table under "Joint uncertainty":

| | No tariffs, before | No tariffs, after | Current duties, before | Current duties, after |
|---|---|---|---|---|
| 80% cells: draws where the floor can be reached | 67 | 68 | 84 | 77 |
| 80% cells: federal cost, where reachable | 8.0–25.5 (15.7) | 10.3–35.4 (22.2) | 1.0–11.7 (5.9) | 2.2–17.0 (7.9) |
| 50% cells: federal cost | 1.6–14.0 (4.1) | 1.8–18.7 (4.9) | 0.1–4.4 (0.9) | 0.1–5.9 (1.0) |

- **The central run is on the low side.** Untariffed, 80% cells cost $17.9bn at central values and $22.2bn in the median draw.
- **Duties still save the government far less than they cost buyers.** In the same draw they save $7.0–20.6bn (median $14.5bn) on 80% cells; buyers pay $49–106bn (median $75bn).
- **Demand is the largest driver** of cost and of whether 80% can be reached: storage demand most of all for the latter.
- **What to buy first is unchanged:** LFP cathode and graphite, then LFP cells.
- **A ten-year 45X at full rate** cuts the other support needed for 80% cells to $8.3bn, but adds about $78bn in credits, mostly to plants already coming.
- **Rebuilt 2026-12-23:** the `_dy3`, `_slip` and `_demand-export` datasets and outputs (table below).
- **Not rebuilt:** the `_nolinks`, `_demand-net_zero*` (including `_progx4`) datasets and outputs, the per-regime folders `outputs/portfolio/pilot_battery_chain_trade-*`, `trade_sensitivity*.csv`, and the political profile.
- **Magnets pilot:** its builder (`scripts/60`) had the same learning, contract and 45X faults. It was fixed and rerun on the same day; see [MAGNETS_FRONTIER.md](MAGNETS_FRONTIER.md).
- **Remaining limits:** learning counts from the first supported plant, although US LFP cell plants are already being built. Material plants last 20 years, so the few started in 2027 are credited slightly past their retirement in the 2045 test.

### Other cases on the corrected model (2026-12-23)

Federal cost, PV ($bn), untariffed. Before the fixes in brackets.

| Scenario | 1-year cutoff | 3-year cutoff | Pipeline slips, 1-year | More EV exports, 1-year |
|---|---|---|---|---|
| Cells 50% by 2030 | 3.7 (2.9) | 2.2 (2.2) | 5.7 (4.3) | 4.6 (3.4) |
| Cells 80% by 2030 | infeasible | infeasible | infeasible | infeasible |
| Cells 50% by 2035 | 3.1 (2.6) | 3.5 (2.9) | 6.4 (5.5) | 3.3 (2.7) |
| **Cells 80% by 2035** | **17.9** (12.8) | **20.5** (15.2) | **25.6** (17.8) | **20.2** (14.3) |
| Every stage 80% by 2035 (except pCAM) | 18.4 (13.3) | 21.9 (16.2) | 26.6 (18.6) | 21.3 (14.9) |
| Cells 80%, China cuts off the US only | 15.6 (11.5) | 18.7 (14.1) | 22.7 (15.7) | 17.8 (12.6) |
| Cells 80%, no stockpiles | 22.8 (17.0) | 21.8 (16.4) | 30.6 (22.2) | 25.1 (18.6) |
| EV value weighed at 5% a year | 0.4 (1.0) | 1.6 (3.3) | 0.2 (3.1) | 0.6 (1.4) |

| Annual budget: lowest cell coverage | 1-year | 3-year | Slip | Exports |
|---|---|---|---|---|
| $0 | 25% | 26% | 23% | 24% |
| $250m | 48% | 46% | 39% | 46% |
| $500m | 56% | 53% | 48% | 53% |
| $1bn | 67% | 65% | 57% | 65% |
| $2bn | 85% | 81% | 74% | 81% |
| $4bn | 98% | 99% | 86% | 94% |

- **A pipeline slip is the most expensive risk here:** it adds $7.7bn to the cost of 80% cells. A 3-year instead of a 1-year cutoff adds $2.6bn, and higher EV exports $2.3bn.
- **The 3-year portfolio adds natural graphite:** three natural-graphite plants, one fewer LFP cathode plant and more allied graphite.
- **The slip portfolio needs nine LFP cell plants** instead of five, plus one natural-graphite plant and allied NMC cells.

Security, climate and cost together, on the corrected model. Minimum federal cost ($bn PV) for each pair of floors, 1-year cutoff, with the 3-year cutoff in brackets. This replaces the table under "Security, climate and cost together".

| Transition potential floor | No cell floor | Cells ≥ 50% | Cells ≥ 80% |
|---|---|---|---|
| None | 0 | 3.2, delivers 8 Mt (3.5, 40 Mt) | 17.9, delivers 19 Mt (20.5, 98 Mt) |
| 10 Mt | 0.4 (0.1) | 3.3 (3.9) | 17.9 (20.5) |
| 20 Mt | 4.3 (0.2) | 5.0 (4.2) | 18.4 (20.5) |
| 30 Mt | 10.1 (0.4) | 11.3 (4.5) | 23.3 (20.5) |
| 35 Mt | 13.6 (0.5) | 14.7 (4.7) | 26.5 (20.5) |
| 100 Mt (3-year only) | – (6.6) | – (7.9) | – (21.0) |
| 150 Mt (3-year only) | – (11.8) | – (13.6) | – (25.5) |

- **High climate targets got cheaper while security got dearer.** Without a cell floor, 30 Mt costs $10.1bn instead of $17.8bn. The corrected model credits support with 71% of a US NMC cell plant (24% before), so these portfolios now buy NMC cell, cathode and precursor plants instead of LFP plants. NMC cells avoid more emissions each.
- **Climate and security pull further apart.** That 30 Mt portfolio leaves the weaker cell type at only 38% coverage. Reaching 30 Mt and 80% cells together costs $23.3bn.
- **This rests on a judgement:** the share of NMC plants that would not be built without support.

## Correction of 2026-12-23: partner precursor counted once

`baseline.central.pcam.par` credited 85–110 kt a year of Korean and Japanese pCAM to US cathode plants. The same precursor was already inside partner NMC cathode (`cam_nmc.par`), and `PCAM_ALLY_OFFTAKE` could buy 40 kt more of it. The baseline is now zero and the option is off. The old treatment is the named case `precursor_twice` (`scripts/61 --case=precursor_twice`).

- **Protecting EV output is no longer cheap.** Keeping 70% of it costs $2.6bn, not $0.2bn.
- **80% NMC cells now cost $1.7bn, not nothing.** 80% of both cell types costs $19.6bn, not $17.9bn.
- **50% cells and coverage with no new money are unchanged:** $3.1bn and 25%. LFP sets both.

**Stockpile costs changed again the same day:** a stockpile now costs about 71% of its price, not 10%, which adds $0.1-0.5bn to portfolios that hold one. See [STOCKPILE_AND_CAR_VALUE.md](STOCKPILE_AND_CAR_VALUE.md).

Every table before and after, and why each figure moved: [PRECURSOR_COUNTED_ONCE.md](PRECURSOR_COUNTED_ONCE.md). **It overrides the 2026-12-22 tables above and the tables below.**

## Results: minimum additional federal cost (PV, $bn)

A cell floor is now a floor on the whole chain behind the cells.
- **Refreshed 2026-12-21** on the inputs of 2026-12-18/20:
  - EV demand rebased to US-assembled EVs (150 / 230 GWh);
  - storage 130 / 150 GWh;
  - a domestic NMC cell option;
  - Canadian partner values;
  - the HiGHS solver.
- **Earlier values** (2026-12-13, sales-based EV demand) are in brackets where they changed materially.
- **Runs:** untariffed (no `--trade`), with demand anchored on today's duties.

| Floor | 1-year cutoff | 3-year cutoff |
|---|---|---|
| Cells 50% by 2030 | 2.9 (4.1) | 2.2 (4.4) |
| Cells 80% by 2030 | infeasible (LFP 8% short) | infeasible (LFP 2% short) |
| Cells 50% by 2035 | **2.6** (2.8) | **2.9** (3.9) |
| Cells 80% by 2035 | **12.8** (14.8) | **15.2** (17.3) |
| NMC cells only, 80% by 2035 | 0.0 | 0.0 |
| LFP cells only, 80% by 2035 | 12.0 | 11.9 |
| Every stage 80% by 2035 (except pCAM) | 13.3 (15.6) | 16.2 (18.6) |
| Cells 80% by 2035, China cuts off the US only | 11.5 (13.2) | 14.1 (16.1) |
| Cells 80% by 2035, no stockpiles | 17.0 (19.4) | 16.4 (18.7) |
| Cells 80% by 2035, domestic only | infeasible (LFP 4% short) | infeasible (LFP 3% short) |
| Cells 80% by 2035, existing authorities | infeasible: no cell CfD authority. LFP 41% short with the appropriation caps, 17% short with unlimited money | infeasible (50% / 17% short) |
| Graphite only, 80% by 2035 | 1.2 (2.4) | 4.1 (5.4) |

The **80% cells by 2035** portfolio (1-year cutoff, $12.8bn) contains:

- **LFP:**
  - 5 LFP cell CfD plants ($5.7bn);
  - 9 LFP cathode CfD plants ($4.4bn);
  - LFP cell offtake ($1.3bn);
  - LFP cathode offtake ($0.4bn).
- **Graphite:**
  - a stockpile ($0.6bn);
  - allied offtake ($0.4bn).

With the lower EV demand, no natural-graphite plant is needed. The 3-year case adds four natural-graphite CfD plants ($2.8bn) and needs one fewer LFP cathode plant.

### Budget curve: lowest cell coverage (NMC or LFP) in 2035

Each run maximises coverage under the annual cap, then finds the cheapest portfolio that keeps it.

| Annual cap | 1-year: coverage (PV) | 3-year: coverage (PV) | Pipeline slips, 1-year: coverage (PV) |
|---|---|---|---|
| $0 | 25% | 26% | 23% |
| Existing authorities | 39% ($0.5bn) | 40% ($0.6bn) | 37% ($0.6bn) |
| $250m | 48% ($2.3bn) | 49% ($2.7bn) | 40% ($2.2bn) |
| $500m | 59% ($4.9bn) | 57% ($4.9bn) | 49% ($4.3bn) |
| $1bn | 73% ($10.6bn) | 68% ($10.9bn) | 60% ($9.7bn) |
| $2bn | 97% ($21.5bn) | 93% ($21.5bn) | 85% ($21.7bn) |
| $4bn | 98% ($20.2bn) | 99% ($23.2bn) | 86% ($20.6bn) |

- **The ceiling of about 98%** is set by the size of the LFP programmes: 10 cell plants and 12 cathode plants. More money cannot raise it. If the pipeline slips, coverage plateaus at 86%, where NMC and LFP cells both bind, with cathode programme room to spare.
- **$4bn/yr can cost less PV than $2bn/yr** for about the same coverage. A $2bn/yr cap forces flatter, costlier instruments into the years where it binds.
- **Spending order** (central, 1-year):
  1. LFP cathode offtake and a graphite stockpile (existing authorities).
  2. LFP cathode CfD plants, from $250m/yr.
  3. LFP cell offtake, from $500m/yr.
  4. LFP cell CfD plants, from $1bn/yr.
  5. Allied graphite, NMC cell and pCAM offtake, at $2bn/yr.

### What the links change

| | Unlinked (`_nolinks`) | Linked |
|---|---|---|
| Cells 80% by 2035 | $7.0bn | $12.8bn |
| Coverage with no new money | 53% | 25% |

Without links, the model would count partner cells and cathode as fully trusted, and US cell plants as running whatever their inputs.

### Where coverage stands with no new money (2035, 1-year cutoff)

Source: `stage_coverage.csv`, `trusted_supply`. This is the trusted supply each stage can deliver as solved, with the portfolio fixed.

| Stage | Trusted share of demand |
|---|---|
| Lithium | 69% |
| NMC CAM | 52% (89% until 2026-12-23) |
| NMC cells | 51% |
| Graphite | 35% |
| LFP cells | 25% |
| LFP CAM | 25% |
| pCAM (for US cathode plants) | 1% (95% until 2026-12-23) |

With the rebased EV demand, LFP cells and LFP cathode set the lowest cell coverage. NMC cells reached 51% before the precursor correction too, but then graphite was the limit and could be redirected to them. Now NMC cathode is a second limit, and redirecting graphite no longer helps.

### Investment, jobs and emissions

See [OUTCOMES.md](OUTCOMES.md). For 80% cells by 2035 (1-year cutoff):

- **Investment:** $7.5bn of US plants, of which $2.2bn is private.
- **Jobs:**
  - about 3,100 additional direct jobs;
  - about 4,700 total local jobs;
  - 160–2,200 national net jobs (a judgement range).
- **Emissions:**
  - production location: about 2 Mt CO2e avoided over plant lifetimes;
  - deployment kept going if the cutoff happens: about 19 Mt (98 Mt for a 3-year cutoff).
- **EV output:** see "EV assembly at risk".
- **GDP, supplier jobs and trade:** about $1.0bn of GDP a year and 6,000 gross jobs, including US suppliers. Imports from China fall by $3.6bn a year, and the battery trade deficit narrows by $0.9bn. See [ECONOMIC_IMPACT.md](ECONOMIC_IMPACT.md).

### Who pays: trade regimes (`--trade=none|current|excess_capacity`)

*Refreshed 2026-12-21 on the rebased EV demand and the corrected duties: Chinese LFP storage cells pay 40.9% under current duties, and the excess-capacity 301 adds 7.5 points on lines already paying the forced-labour 301. The 2026-12-16 values are in brackets. The national-cost comparison is in "Tariffs as a choice" below.*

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
| Cell price rise, NMC / LFP ($/kWh) | 0 / 0 | 5.4 / 16.7 (5.3 / 12.0) | 7.3 / 19.7 (8.7 / 20.1) |
| Deployment lost vs untariffed, 2035 | – | 23 GWh: EV 5.8, storage 17.6 (17) | 28 GWh: EV 7.3, storage 20.9 (29) |
| Certain deployment emissions | – | 5.5 Mt per year of deployment (126 Mt, 2027–52) | 6.8 Mt (156 Mt) |
| Buyer cost (PV) | – | $74bn ($62bn) | $89bn ($100bn) |
| … returned as tariff revenue (gross) | – | $43bn ($40bn) | $46bn ($56bn) |
| … deadweight loss | – | $2.5bn ($1.4bn) | $3.6bn ($3.9bn) |
| Coverage with no new money | 23% | 28% (27%) | 31% (32%) |
| Federal cost, 50% cells | $3.8bn | $0.7bn | $0.5bn |
| Federal cost, 80% cells | $15.2bn ($16.6bn) | $5.0bn ($7.6bn) | $3.6bn ($4.9bn) |
| Transition potential of the 80% portfolio, if the cutoff happens | 20 Mt | 19 Mt | 19 Mt |
| … expected per year at a 5%/yr cutoff probability | 1.0 Mt | 0.9 Mt | 0.9 Mt |

What it says:

- **Tariffs move the cost of security from taxpayers to buyers, at a steep exchange rate.** Today's duties cut the federal cost of 80% trusted cells by about $10bn. Buyers pay about $74bn more:
  - about $43bn comes back as gross tariff revenue (less once the imports the portfolio displaces are netted out; see "Tariffs as a choice");
  - most of the rest is a transfer to US and allied producers;
  - about $2.5bn is a real efficiency loss.
- **The climate cost is certain; the climate benefit of security is insurance.** Current duties lose about 23 GWh of deployment a year by 2035, about 5.5 Mt of lifetime emissions per year of deployment. The 80% portfolio's insurance value is about 19 Mt if a 1-year cutoff happens, or about 0.9 Mt a year at a 5% annual cutoff probability. Duties add little insurance in return. At the 80% floor the portfolio's transition potential is 20 Mt untariffed and 19 Mt under duties. At a fixed $1bn a year, duties add about 4 Mt. No plausible cutoff probability offsets the certain 5.5 Mt a year.
- **Tariffs do buy some security on their own.** The market builds more US cathode and LFP cells without support, so coverage with no new money rises from 23% to 28% (current) and 31% (excess-capacity).
- **Storage carries most of the lost GWh; EVs most of the lost emissions.** Of the 23 GWh lost in 2035, 17.6 GWh is storage. EVs account for 3.8 of the 5.5 Mt, because an EV GWh avoids more. Storage is mostly Chinese LFP, while US EV cells are mostly NMC from Korean- and Japanese-owned US plants.

**Sensitivity** (`scripts/63_portfolio_trade_sensitivity.R`; `trade_sensitivity_summary.csv`).
- **Rerun 2026-12-20** with the US-assembled EV demand and the corrected duties: LFP storage cells now pay 40.9% under current duties.
- **Method.** Each judgement parameter moves to its low and high value one at a time, under current duties against untariffed, for 2035 with a 1-year cutoff.
- **Solves.** All are optimal, and none hit the time limit.

| Case | Federal cost, 80% cells: untariffed → current ($bn) | Buyer cost PV ($bn) | Of which revenue ($bn) | Deployment lost 2035 (GWh) | Emissions (Mt per year) |
|---|---|---|---|---|---|
| Central | 15.2 → 5.0 | 74 | 43 | 23 | 5.5 |
| EV demand elasticity −0.9 / −2.8 | 14.9 / 15.3 → 5.0 | 74 | 43 | 20 / 26 | 3.4 / 7.1 |
| EV pass-through 0.5 / 1.0 | 15.0 / 15.2 → 5.0 | 74 | 43 | 21 / 24 | 3.8 / 5.9 |
| Storage elasticity low / high | 14.2 / 17.7 → 5.0 | 74 | 43 | 15 / 46 | 4.6 / 7.7 |
| Border pass-through 0.8 / 1.0 | 14.8 / 15.3 → 6.1 / 4.9 | 63 / 79 | 44 / 42 | 20 / 25 | 4.7 / 5.9 |
| Chinese price-setting share low / high | 14.3 / 15.9 → 6.7 / 4.4 | 49 / 96 | 44 / 41 | 15 / 30 | 3.5 / 7.6 |
| Market response none / double | 15.2 → 6.5 / 4.3 | 74 | 45 / 41 | 23 | 5.5 |
| Chinese cell price low / high | 14.7 / 15.9 → 6.0 / 3.3 | 62 / 86 | 38 / 45 | 19 / 28 | 4.7 / 6.4 |
| Forced-labour 301 struck down | 15.2 → 5.5 | 72 | 38 | 23 | 5.3 |

The 2026-12-18 run, on the sales-based demand with LFP cells at 28.4%, had a central case of 16.6 → 7.6, with $62bn of buyer cost and 17 GWh lost.

What holds across every case:

- **Today's duties cut the federal cost of 80% trusted cells by $7.6–12.6bn**: from $14–18bn untariffed to $3.3–6.7bn.
- **Buyers pay $49–96bn PV more**, 6–8 times the federal saving.
  - Tariff revenue returns $38–45bn of that, gross, before netting the imports the portfolio displaces.
  - The rest is a transfer to US and allied producers and an efficiency loss.
- **Lost deployment is 15–46 GWh in 2035**, worth 3.4–7.7 Mt of lifetime emissions a year.
  - Storage elasticity and Chinese supply's share in setting the price move it most.
  - The demand elasticities move only the lost deployment, not buyer cost, because demand is anchored on today's duties.
- **The market response matters for federal cost.** Without it, current duties save $8.7bn rather than $10.2bn, because duty-protected plants the market builds anyway count towards the floor.

Caveats:
- **Judgements, tested one at a time only.** Pass-through to vehicle and storage prices, the storage demand responses, Chinese supply's share in setting each price, and the investment-response calibration behind the market response are all judgements. They are tested one at a time above, not in combination. The `no_forced_labour_301` case keeps graphite options at the tariffed graphite price.
- **Forced-labour 301 coverage.** Coverage of graphite and LFP cathode is inferred from collected rates, and the action is under challenge.
- **The legacy base dataset is a hybrid.** Without `--trade`, it prices Chinese supply untariffed but keeps today's demand. Compare regimes with `--trade=none`.
- **Solver limits.** With HiGHS, no solve in the refreshed runs hit the time limit (`scenario_summary.csv`, `time_limited`).

### Tariffs as a choice: which trade regime is best? (phase 2, 2026-12-18)

`scripts/65_portfolio_trade_choice.R` builds each regime on a menu of eight and solves the security floors under each. It then compares the regimes on national cost: the real cost to the US.
- **National cost counts:**
  - the portfolio's resource cost above untariffed prices, including plants the market builds only because of the duty;
  - the excess burden of net public funds (0.2 × federal cost less tariff revenue);
  - the efficiency loss on forgone deployment;
  - the rent paid to allied suppliers, including on allied offtake.
- **National cost excludes** tariff revenue and domestic producer rents, which are transfers within the US.
- **Revenue is net of the imports the portfolio displaces.** Method: [PRICE_DEPLOYMENT_DESIGN.md](PRICE_DEPLOYMENT_DESIGN.md), phase 2.

**Rerun 2026-12-20** with these inputs:
- EV demand rebased to US-assembled EVs (150 / 230 GWh), anchored on current duties.
- **Corrected duties** ([PRICE_DEPLOYMENT_DESIGN.md](PRICE_DEPLOYMENT_DESIGN.md), section 1):
  - Chinese LFP storage cells pay 40.9% under `current`, not 28.4%.
  - The excess-capacity 301 adds 7.5 points, not 20, on lines already paying the forced-labour 301, and none on 232-covered EV cells.
- EV LFP share 0.15 in 2030, storage 130 / 150 GWh, a domestic NMC cell option, Canadian partner values, and the HiGHS solver.

Before the rerun (2026-12-18), the 80% national costs were 14.8 (none), 17.7 (cells only), 25.3 (current) and 39.6 (excess). The ranking is unchanged.

**80% trusted cells by 2035** (1-year cutoff, $bn PV 2027–52):

| Regime | Federal cost | Tariff revenue (net) | Buyer cost | Rent to allies | National cost | … without the 0.2 revenue credit | Lost-deployment emissions, 2035 |
|---|---|---|---|---|---|---|---|
| No tariffs | 15.2 | – | – | – | **13.6** | **10.6** | – |
| MFN only | 14.0 | 1.6 | 7.1 | 1.7 | 14.2 | 11.8 | 0.5 Mt |
| Cells only | 5.4 | 7.4 | 61.5 | 3.9 | 17.4 | 17.8 | 4.3 Mt |
| Storage LFP only | 5.0 | 14.4 | 59.4 | 7.4 | 18.8 | 20.7 | 4.0 Mt |
| Materials only | 11.4 | 11.9 | 20.5 | 13.9 | 23.4 | 23.5 | 1.7 Mt |
| Current without forced-labour 301 | 7.5 | 12.8 | 56.5 | 13.6 | 23.8 | 24.8 | 4.3 Mt |
| Current (Dec 2026) | 5.0 | 18.3 | 74.0 | 16.0 | 26.5 | 29.1 | 5.5 Mt |
| + excess-capacity 301 | 3.6 | 22.1 | 89.0 | 22.8 | 34.6 | 38.3 | 6.8 Mt |

- **50% cells, national cost:** $3.1bn untariffed, against $11.3bn for storage LFP only, $14.3bn for cells only, $18.7bn for current and $28.5bn for excess capacity.
- **Federal cost under `none` is higher than in the main runs** ($15.2bn against $12.8bn for 80%). Demand is anchored on current duties, so removing them raises deployment.

What it says:

- **No tariffs is still the cheapest way to buy battery security for the country.** It wins at 50% and 80%, with or without the revenue credit, and under every buyer-cost and emissions limit tested.
- **The duty fix makes current tariffs look worse, not better.** With LFP storage cells at 40.9%:
  - **For 80% cells:** current duties cut federal cost by $10bn, against $9bn before the fix. But buyers pay $74bn, and national cost is $12.9bn above no tariffs, against $10.5bn before.
- **Narrow tariffs still cost much less than broad ones.**
  - For 80% cells, cells only costs about $4bn more than no tariffs and storage LFP only about $5bn more.
  - For 50% cells, the narrow options cost $8–11bn more, because there is little security left to buy and the duties mainly raise prices.
  - Duties on materials remain the most costly per dollar of revenue.
- **The excess-capacity 301 is less costly than first modelled, but still the worst option.** National cost is $21bn above no tariffs, against $25bn before.
- **With no new money,** current duties raise lowest cell coverage from 23% to 28%, and the excess-capacity 301 to 31%. That security is paid for with $74–89bn of buyers' money.

Limits:
- **The revenue adjustment is approximate.** Imports displaced are measured as trusted supply in the cutoff state, against the same regime's no-new-money run, and phase in linearly to 2035.
- **Some rents are not counted.** Duty-driven rents on allied joint-venture output (`CAMN_ALLY_JV`) are not netted precisely.
- **The ranking holds with the judgement parameters at their central values.** The parameters were tested one at a time in phase 1, but the regime menu has not been run across them.

#### Joint uncertainty (`scripts/64`, 100 draws, rerun 2026-12-20)

`scripts/64_portfolio_uncertainty.R` draws 37 parameters together (triangular; parameters in a group move together) and solves no tariffs and current duties under each draw.
- **Inputs.** The rerun uses the US-assembled EV demand (draws 65–270 / 75–460 GWh), the corrected duties and the NMC cell plant's cost and price.
- **Solves.** 600 solves, with no failed builds and none at the time limit.

Ranges are p05–p95 with the median in brackets ($bn PV). The 2026-12-18 run on the sales-based demand is in square brackets.

| | No tariffs | Current duties |
|---|---|---|
| 80% cells: draws where the floor can be reached | 67 of 100 [63] | 84 of 100 [80] |
| 80% cells: federal cost, where reachable | 8.0–25.5 (15.7) | 1.0–11.7 (5.9) |
| 50% cells: federal cost (always reachable) | 1.6–14.0 (4.1) | 0.1–4.4 (0.9) |
| No new money: lowest cell coverage, 2035 | 16–29% (22%) | 21–38% (26%) |
| Buyer cost of the duties | – | 49–106 (75) [46–85 (64)] |
| Deployment lost, 2035 | – | 15–41 GWh (25) |
| Emissions from lost deployment, 2035 | – | 3.0–9.3 Mt (5.2) |

The federal saving from duties, in the same draw, is $6.3–15.1bn (median $10.1bn) for 80% cells and $1.2–9.6bn ($3.1bn) for 50%.

What it adds:
- **The federal saving from duties is always far below what buyers pay.** In every draw buyers pay $49bn or more, against a federal saving of $15bn or less.
- **80% cells by 2035 is out of reach in a third of draws without tariffs.** The cause is high LFP demand: high storage demand and a high EV LFP share push the LFP programmes to their plant limits. Current duties make the floor reachable in 17 more draws, but mostly by cutting deployment (15–41 GWh), so there is less demand to cover. Read it as a reason to look again at the LFP plant limits (`max_plants`), not as a case for tariffs.
- **The regime menu and national cost were not run across the draws.** The national-cost ranking above remains a central-values result.

### EV assembly at risk: a valued outcome (2026-12-20)

Method: [EV_ASSEMBLY_DESIGN.md](EV_ASSEMBLY_DESIGN.md), "What was built".

These runs use EV demand rebased to US-assembled EVs including exports: 150 / 230 GWh, down from 220 / 270. They are untariffed and use the HiGHS solver.

A cutoff that leaves US cells short stops the EV share of that shortfall. Each lost vehicle costs the country the real-loss share of $19.1k of value added. The figures below are for a cutoff in 2035.

**Rebased floor costs** ($bn PV; the pre-rebase value from the results table above in brackets):

| Floor | 1-year cutoff | 3-year cutoff |
|---|---|---|
| Cells 50% by 2035 | 2.6 (2.8) | 2.9 (3.9) |
| Cells 80% by 2035 | 12.8 (14.8) | 15.2 (17.3) |
| Every stage 80% by 2035 | 13.3 (15.6) | 16.2 (18.6) |
| Cells 80% by 2030 | infeasible | infeasible |

**EV output lost in a 2035 cutoff** (central, 1-year; 3-year in brackets):

| Portfolio | Federal cost ($bn PV) | EVs lost (thousand) | EV value lost ($bn) | Value protected vs no new policy ($bn) |
|---|---|---|---|---|
| No new policy (B0) | 0 | 699 (2,607) | 11.3 (24.9) | – |
| **Expected-value optimum** (`EVVALUE_EXPECTED`) | **1.0 (3.3)** | 366 (1,215) | 5.9 (11.6) | 5.4 (13.3) |
| Value lost ≤ 30% of value at risk | 0.2 (0.5) | 498 (1,917) | 8.1 (18.3) | 3.3 (6.6) |
| Value lost ≤ 20% | 1.7 (3.1) | 332 (1,278) | 5.4 (12.2) | 6.0 (12.7) |
| Value lost ≤ 10% | 10.0 (12.3) | 166 (639) | 2.7 (6.1) | 8.7 (18.8) |
| Cells 80% | 12.8 (15.2) | 252 (815) | 4.1 (7.8) | 7.3 (17.1) |

Value at risk is $27.0bn for a 1-year cutoff and $61.0bn for a 3-year cutoff. That is the loss if no trusted cells reached EV lines.

With the export opportunity (`--demand=export`), the no-policy loss is $14.4bn and the expected-value optimum spends $1.4bn.

What it says:

- **Protecting US EV production is cheap. Protecting storage cells is what costs money.** *Superseded by the [correction of 2026-12-23](PRECURSOR_COUNTED_ONCE.md): keeping 70% of EV output now costs $2.6bn, not $0.2bn, because US cathode plants need US precursor.*
  - Most EV value is in NMC cells. Their pipeline already covers about half of demand in a cutoff, and graphite is what binds.
  - The expected-value optimum spends about $1bn: a graphite stockpile, allied LFP cathode and pCAM offtake. That lifts NMC cell coverage to 96%, halves the EV output lost, and protects $5.4bn of value in a 1-year cutoff.
  - The cells-80% floor costs $12.8bn but protects only $1.8bn more. Most of that money buys LFP capacity, which is two-thirds storage.
- **Returns fall steeply.**
  - Going from a 20% to a 10% loss cap costs $8.3bn more to protect $2.7bn more.
  - The extra money buys LFP cathode and cell CfDs, and the vehicles they protect are mostly LFP EVs.
- **The weight is a judgement.** `EVVALUE_EXPECTED` uses a 5% annual cutoff probability on cutoffs from 2031, discounted at 3% (weight 0.73 per $ of value kept). The value per vehicle uses judgement-based lost and social shares, so treat the $1bn as an order of magnitude.
- **Not counted:**
  - storage value;
  - EV deployment emissions, which the climate term covers;
  - non-cell exposure such as magnets and chips.

  Reported EV losses allocate shared inputs to EV cells first. They can differ from `stage_coverage.csv`, which weights every flow equally.

### Net-zero demand (`--demand=net_zero`)

US cell demand in 2035 on a path to net zero by 2050 is about 1,040 GWh. That is EV 810, on the US-assembled basis, plus storage 230, against 380 GWh in the central case. Source: `research/net_zero_demand.md`, rebased in `research/ev_demand_basis.md`. No US-specific source exists; the figure scales global IEA NZE. Everything else (pipeline, partners, options) stays at the central case, and domestic NMC cells are capped at the pipeline's output (`pipeline_dom`). Refreshed 2026-12-21; the sales-based figures were 1,430 GWh and the results in brackets.

- **Every cell floor is still infeasible with today's option set.** 50% by 2035 leaves LFP 15% short, and NMC-only 80% leaves NMC 9% short.
- **Budget runs:**
  - no new money gives 9% coverage (7%);
  - $1bn a year gives 26% for $10.6bn PV (20%);
  - $2bn a year reaches 35% for $20.9bn PV; $4bn a year gets no higher ($19.4bn PV; 27% before).
- **Why coverage stops at 35%:** the option sizes were set for central demand. The NMC cell programme allows at most 6 plants and the LFP programmes 10 cell and 12 cathode plants.
- **In GWh,** 35% is about 360 GWh of trusted cells, more than the central 80% target protects (about 300 GWh).
- **With every option-size cap multiplied by 4** (`--programme-scale=4`):
  - 50% cells by 2035 costs $27.5bn (about $46bn before);
  - 80% cells costs $59.3bn, feasible now;
  - NMC-only 80% costs $11.8bn and LFP-only 80% $45bn.
- **EV value** (`EVVALUE_EXPECTED_2035`): the expected-value optimum spends $5.7bn. In a 1-year cutoff, $59bn of the $96bn of EV value at risk is still lost.

### Security, climate and cost together (`frontier_cost_transition.csv`)

The optimiser can now target climate directly. The climate measure is transition potential: emissions avoided because EV and storage deployment continues during a cutoff, in Mt CO2e net of the no-new-policy baseline. It is conditional on the cutoff and not probability-weighted. Each cell below is the minimum federal PV for a common cell floor and a transition-potential floor, for 2035. The 3-year cutoff is shown in brackets. Method: [PORTFOLIO_MODEL_SPEC.md](PORTFOLIO_MODEL_SPEC.md), "Climate term".

| Transition potential floor | No cell floor | Cells ≥ 50% | Cells ≥ 80% |
|---|---|---|---|
| None | $0 | $2.6bn, delivers 8 Mt ($3.2bn, 40 Mt) | $12.8bn, delivers 19 Mt ($15.2bn, 98 Mt) |
| 10 Mt | $0.4bn ($0.1bn) | $2.8bn ($3.5bn) | $12.8bn ($15.2bn) |
| 20 Mt | $4.1bn ($0.2bn) | $4.5bn ($3.8bn) | $13.2bn ($15.2bn) |
| 30 Mt | $17.8bn ($0.4bn) | $17.8bn ($4.1bn) | $17.8bn ($15.2bn) |
| 35 Mt (about the 1-year maximum) | $25.3bn ($0.5bn) | $25.3bn ($4.2bn) | $25.3bn ($15.2bn) |
| 100 Mt (3-year) | – ($6.1bn) | ($7.1bn) | ($15.6bn) |
| 150 Mt (3-year) | – ($20.7bn) | ($20.7bn) | ($20.7bn) |

Refreshed 2026-12-21. Transition potential is lower than before (19 Mt against 22 Mt for the 80% portfolio), because the rebased demand has a smaller EV share in each cell stage.

The trade-offs:

- **Climate and security buy different things.** *The allied pCAM offtake named below is switched off since the [correction of 2026-12-23](PRECURSOR_COUNTED_ONCE.md).*
  - The cheapest climate portfolio protects NMC deployment first, through a graphite stockpile and allied pCAM and LFP cathode offtake. NMC cathode offtake and an LFP cathode CfD join from 20 Mt. NMC cells avoid more emissions per GWh than storage LFP cells.
  - It reaches 15 Mt for $1.8bn and 20 Mt for $4.1bn. That brackets the 80% portfolio's 19 Mt, which costs $12.8bn. At 20 Mt the lowest cell coverage is only 44%, because LFP storage is left exposed.
- **Security already buys most of the climate value.**
  - An 80% cell floor delivers 19 Mt (1-year) or 98 Mt (3-year) at no extra cost.
  - Raising that to 30 Mt (1-year) adds $5.0bn. Raising it to 150 Mt (3-year) adds $5.5bn.
- **A 3-year cutoff makes climate insurance cheap.** About 35 Mt costs $0.5bn, and allied offtake takes it to 100 Mt for $6.1bn. This is because more deployment is lost, not deferred, in a long cutoff (forgone share 0.6 against 0.35–0.4).
- **The 1-year ceiling is about 35 Mt.** Beyond that, no portfolio in the option set keeps more deployment going.

## What it says

1. **The NMC chain has enough cell plants but not enough trusted cathode.** *Rewritten 2026-12-23; before then this said the chain was nearly secure, which rested on counting partner precursor twice ([correction of 2026-12-23](PRECURSOR_COUNTED_ONCE.md)).*
   - Trusted NMC cells reach about half of 2035 demand (173 GWh) in a cutoff with no new money. 80% costs $1.7bn: one US pCAM plant and 57 kt a year of Korean or Japanese cathode.
   - Korean and Japanese cathode survives at 55–80%, and supplies nearly all the trusted NMC cathode.
   - US cathode plants need about 93 kt of pCAM and have about 1 kt of trusted supply. Ascend's Kentucky plant was sold in bankruptcy, and no record shows partner pCAM on offer to them.
2. **LFP is the gap, and storage drives it.**
   - LFP demand rises to 207 GWh by 2035, two-thirds stationary storage.
   - Domestic LFP cathode is almost nil: 9–11 kt, against 445 kt of demand. With Korean partner supply, trusted LFP cathode covers 25%.
   - LFP accounts for about $12bn of the $12.8bn cost of 80% trusted cells.
   - Conversions of EV lines to LFP for storage (StarPlus Kokomo, Samsung SDI New Carlisle, LGES Lansing) raised the LFP cell pipeline by about 12 GWh.
   - A lower floor for storage cells (cells 50%: $2.6bn), a deferral plan for storage deployment in a cutoff, or valuing EV output directly (`EVVALUE_EXPECTED`: $3.1bn since 2026-12-23) would cost far less. That trade-off is a policy choice, not a model output.
3. **Graphite still binds the whole chain with no new money.** It covers 35%, and the 80% cell floor needs a graphite stockpile and allied graphite offtake. Natural-graphite plants are needed only for a 3-year cutoff.
4. **Embedded China content matters.** Ignoring it understates the cost of 80% cells by nearly half ($7.0bn vs $12.8bn) and overstates no-money coverage (53% vs 25%).
5. **Existing authorities are not enough.**
   - There is no authority for cell CfDs.
   - The appropriated money ($0.67bn in FY27, falling to about $0.1bn after FY29) buys 39% coverage for about $0.5bn PV: LFP cathode offtake and a graphite stockpile.
6. **Disruption length and scope move the cost moderately:**
   - a 3-year cutoff adds about $2.4bn;
   - a US-only cutoff saves about $1.3bn.
7. **If the pipeline slips, 80% by 2035 costs $17.8bn** ($20.1bn before the rebase), and 50% costs $5.5bn instead of $2.6bn.

## Caveats

- **LFP shares and storage demand.** The EV LFP share (15%/30%; at the rebased 150 GWh the 2030 share could be nearer 25%) and the storage GWh are judgements; S&P implies a lower North American LFP share. Storage duration (3.8 h) is high against the 2025 average of 2.7 h. The LFP result is sensitive to all three. A `--demand=low` run, or a lower EV LFP share, is the first sensitivity to add.
- **Survival factors** for partner inputs are judgements calibrated on 2025 trade, which is partly destocking. With 2024 trade they would be lower.
  - Electrolyte (LiPF6), separators, copper foil and nickel/cobalt sulphates are not traced.
  - Chinese ownership of Indonesian nickel intermediates is folded into the pCAM factor only.
- **Partner baselines** (LFP CAM 65 kt, NMC CAM 140 kt to the US, no pCAM for US cathode plants) are judgements; no dataset tracks them. Zero pCAM is the strict reading: Korea makes more non-China pCAM than its US-bound cathode needs (about 103 kt against 47 kt), but no record shows any of it open to US cathode plants.
- **US plants that depend on Chinese inputs** do not qualify for 45X after the material-assistance thresholds rise (60% in 2026, 85% from 2030). The model assumes CfD plants comply. Compliant inputs may cost more than assumed.
- **Programme caps** (10 LFP cell plants, 12 LFP cathode plants) set the coverage ceiling. They are throughput judgements.
- **Lithium.** Hydroxide-ready supply is tighter than total lithium: about 20 kt of the allied surplus. The model has one lithium stage.
- **Stockpiles** assume the material stays usable. Holding costs are judgements.
- **Plant data** for pCAM and LFP cathode come partly from snippets (EA-2229 is primary). See the research notes.
- **Graphite and magnet pilots.** The 45X correction (current-law phase-down, tax counted for 45X years only) lowered their costs by 2–4%. Their outputs were rerun on 2026-12-12; the tables in `GRAPHITE_FRONTIER.md` and `MAGNETS_FRONTIER.md` give the earlier values, with a dated note.
