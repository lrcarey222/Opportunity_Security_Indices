# Battery prices, deployment and emissions: design (draft, 2026-12-16)

Status: **phase 1 built (2026-12-16)**. The code is `R/portfolio/pm_trade.R` and `scripts/61 --trade=<regime>`; the results are in BATTERY_CHAIN.md, "Who pays". The build changed the design in these ways after review:
- **Demand is anchored on today's duties:** demand under regime r = configured × mult(r) / mult(current). A `none` regime is the untariffed comparator.
- **Emissions use segment factors:** EV NMC 0.60, EV LFP 0.75, storage 0.10 Mt/GWh.
- **Social values exclude duties:** social price and social variable cost stay untariffed.
- **A market response is added:** the rise in the counterfactual investment probability × capacity over the configured candidate plants, capped at the 2035 import gap, entered as committed capacity from 2031. Since 2026-12-28 the number of candidate plants is its own setting (`market_candidate_plants`, 12 for LFP cathode `[J]`), separate from the number the government may support.
- **Graphite options are re-priced** at the regime's US AAM price (graphite_plants.yml `tariff_*` price scenarios).
- **Revenue counts only direct imports** (cells, LFP CAM and AAM net of what is inside imported cells), over 2027–2052. Since 2026-12-28 it also leaves out the Chinese NMC cells that duty-driven US plants replace. Gross revenue under current duties is $43.3bn, not $44.8bn.
- **FEOC/MACR sourcing rules are not yet in.**
- Parameters: `outputs/portfolio/pilot_us/battery_chain/research/price_deployment_parameters.csv`.
- Checked reports: `price_deployment_verification.md`.
- Tags: **[S]** sourced, **[D]** derived, **[J]** judgement.

## The gap

Every battery instrument in the model is paid for by the federal government: CfDs, loans, allied offtake premiums, stockpiles and 45X. Security costs therefore land on the budget, and battery prices never change. Demand is fixed.

Most real US battery security policy is regulatory: tariffs, the foreign-entity sourcing rules attached to 45X and 48E, and domestic-content rules. Buyers pay for these through higher EV and storage prices every year, not only in a cutoff. Higher prices mean less deployment and more emissions. The model cannot yet see that trade-off.

## A finding that matters before any build

The model's plant economics price competing Chinese supply **without US duties**. For example:
- LFP cells: $50/kWh;
- LFP cathode: $8,000/t, "excludes US duties".

Under December 2026 duties, a Chinese LFP storage cell lands at about **$64/kWh**: $48 ex-works × (1 + 28.4% × 0.94 pass-through) + freight [D]. (With the corrected 40.9% duty it lands at about $70/kWh.) That is about the model's $64.7 CfD strike price. So:

*The costs in the next three bullets are from the design stage (2026-12-16) and are superseded. As rebuilt on 2026-12-29, 80% trusted cells cost $28.0bn with no tariffs and $9.3bn under current duties ([BATTERY_CHAIN.md](BATTERY_CHAIN.md)). The trade-off holds, but the second bullet went too far: under current duties the first four US LFP cell plants still need $4.4bn of federal support.*

- **The headline cost is the "no tariffs" case.** The $14.8bn federal cost of 80% trusted cells, about $13bn of it LFP, is what taxpayers would pay if buyers faced untariffed Chinese prices.
- **Under today's duties, buyers already pay most of the LFP premium.** The federal CfD cost for LFP cells would fall close to zero. The cost has not gone away: buyers now carry it, and deployment falls.
- **This is the trade-off to make visible:** pay from the budget and keep batteries cheap, or let buyers pay and deploy less.

## Proposed design (phase 1: trade regime as a scenario dimension)

### 1. Trade regimes

A new scenario dimension, `trade`, sets the US duty on Chinese supply at each stage. All rates are ad valorem, with sources in the parameter file.

| Stage | `none` (MFN only) | `current` (Dec 2026) | `excess_capacity` (pending 25 Nov 301) |
|---|---|---|---|
| Lithium carbonate/hydroxide | 3.7% | 28.7% | 48.7% |
| LFP CAM | 3.7% | 41.2% [D] | 48.7% |
| NMC CAM / pCAM | MFN | 301 25% + MFN | +20% |
| Anode graphite (AAM) | 3.7% | 41.2% [D]; no AD/CVD order | 48.7% |
| LFP storage cells (8507.60.0030) | 3.4% | **40.9%** | 48.4% |
| EV cells (8507.60.0010) | 3.4% | 30.6% collected (53.4% if 232 applies) | 30.6% (232-covered, excluded) |

**Corrected 2026-12-20** (`research/ev_packs.md`, Verification):

| What changed | Was | Now | Why |
|---|---|---|---|
| `current`, LFP storage cells | 28.4% | 40.9% (3.4 + 25 + 12.5) | The CBP forced-labour HTS list (23 Jul 2026) does not put 8507.60 in the general exemption (9903.05.86), so the 12.5% forced-labour 301 applies to storage and other Li-ion. |
| `excess_capacity`, lines already paying the forced-labour 301 | about +20 points | +7.5 points | The 25 Nov 2026 proposal is a combined rate of up to 20% that *includes* the 12.5% forced-labour 301. |
| `excess_capacity`, lines exempt from the forced-labour 301 | +20 | +20 [J] | Unchanged; the proposal's annexes have not been read. |
| `excess_capacity`, 232-covered EV cells | +20 | excluded [J] | Treated like the forced-labour 301, which excludes 232-covered goods. |

Two other inputs sit alongside the duties:
- **FEOC/MACR sourcing rules for 45X and 48E** (P.L. 119-21: 60→85% for components, 55→75% for storage) are a separate switch. They raise the cost of credit-eligible supply. The 48E ITC absorbs up to $125/kWh of the non-FEOC premium while it lasts.
- **The forced-labour Section 301 action** (12.5% stacked for China, from 2026-07-24) is under challenge at the Court of International Trade. Its exemption status for graphite and LFP CAM is inferred from collected rates. It is the main uncertainty in the `current` column.

### 2. Price effect at each stage (normal times, no cutoff)

`Δp_s = pass-through (0.94) × τ_s × p_China_s × m_s`
- **τ_s:** the duty on stage s.
- **p_China_s:** the untariffed Chinese price already in the config.
- **m_s:** the import-exposed share of the US market price. It is high for storage LFP cells and LFP CAM. It is low for EV cells, which are 96% NMC/NCA and made mostly in Korean- and Japanese-owned US plants.

Input price changes cascade to cells through the BatPaC intensities already in the config (t CAM, t AAM, t LCE per GWh), giving Δ$/kWh at the cell for NMC and for LFP.

### 3. Deployment response

- **EVs:** %ΔGWh = ε × pass-through to vehicle price × Δ$/kWh_pack × kWh / vehicle price.
  - Values: ε = −2.0 (range −0.9 to −2.8), pass-through 0.9 [J], 89 kWh, $57.1k.
  - This gives about −0.28% of EV GWh per $1/kWh (range −0.07 to −0.51).
  - Medium and heavy-duty vehicles get a separate ε of −0.5 [J].
- **Storage:** %ΔGWh = ε × cell share of turnkey price × %Δcell price.
  - Values: ε = −0.8 short run, −1.5 long run (2030–35), both [J]; cell share 0.30.
- **How lower deployment enters the model:**
  - Lower demand flows into the stage demands, so coverage denominators fall.
  - Committed pipeline capacity does not change.
  - CfD market prices rise by Δp, which lowers CfD fiscal cost.

### 4. New outputs per scenario

- **Affordability:** PV of extra cost paid by buyers, Σ Δp × volume, plus a Harberger triangle on the forgone units. This fills the `afford_pv` slot.
- **Deployment emissions, certain:** forgone GWh × avoided Mt per GWh, each year. This is not conditional on a cutoff.
- **Tariff revenue:** duty × import value. Reported, and optionally netted against fiscal PV.
- **A common climate basis:** transition potential stays conditional on the cutoff. The outputs also show it weighted by a user-chosen annual cutoff probability, so the certain deployment cost and the insurance value can be compared on one scale.

### 5. What this lets the model answer

For a given security floor, the model can compare:
- **budget-funded:** no tariffs, CfDs and offtake;
- **buyer-funded:** current tariffs and FEOC rules;
- **mixes of the two.**

Each comes with federal cost, buyer cost, deployment lost, certain emissions and cutoff insurance side by side.

## Phase 2: tariffs as a choice (design 2026-12-16, built 2026-12-18)

**Status: built** (`scripts/65_portfolio_trade_choice.R`; `pm_trade_national_cost`, `pm_trade_choice`). Decisions: the proposed menu, MCPF 0.2, no weighted pick (`carbon_price_usd_t: null`). Results are in BATTERY_CHAIN.md, "Tariffs as a choice".

**Changes from the design, after review:**
- **National cost includes the portfolio's real resource cost.** It is computed from `net_value_pv`, not only 0.2 × net federal cost: `national = −net_value − 0.2 × revenue + deadweight + foreign rent`, where `net_value = econ − resource − 0.2 × fiscal`. A no-credit variant drops the 0.2 on both fiscal cost and revenue.
- **Plants the market builds because of the duty carry their social loss.** That is the resource cost per unit at untariffed prices. Before this fix they were free, which made narrow tariffs look better than no tariffs.
- **Allied offtake keeps its real cost**, the larger of the premium and the price rise, even though the federal premium shrinks by the price rise.
- **Tariff revenue is net of the imports the portfolio displaces**, with materials inside displaced cells netted out.
- **Picks are made only for the floor scenarios.** Budget runs differ in coverage, so they are reported but not ranked.
- **Checkpoints:**
  - the input hash covers scripts/59 and 61, the scenario template and the graphite datasets;
  - failed jobs are never checkpointed.
- **Competitive capacity:** a missing per-tranche value no longer counts as competitive. Before this fix, committed and partner rows counted as 100% competitive.

### The question

For a given security floor, which mix of budget funding (CfDs, loans, offtake, stockpiles) and buyer funding (duties, sourcing rules) is best?
- Phase 1 fixes the trade regime and optimises the budget portfolio inside it.
- Phase 2 lets the model choose the regime too, and reports the trade-offs between federal cost, buyer cost and deployment emissions.

### Why not make duty levels continuous variables in the MILP

The effects that matter are not linear in the duty:
- **CfD cost.** Each CfD's strike price and additionality come from the investment-response model, a logistic function of project NPV. Every plant's market price moves with the duty on its own stage and, through input costs, on the stages upstream.
- **Buyer cost.** Price rise × GWh still bought is price × quantity. Both depend on the duties.
- **Tariff revenue.** Duty × import volume, and imports depend on the portfolio chosen.

Linearising all of this inside the MILP would be approximate where precision matters most: the CfD cost, which drives the federal-cost headline.

### Proposed formulation: a regime menu, solved by enumeration

1. **The menu.** Define a menu R of complete trade regimes (a duty vector by stage, plus sourcing-rule settings). Each regime is built exactly as in phase 1: prices, demand, CfD economics, offtake premiums, market response and graphite pricing.
2. **The choice.** The joint problem picks exactly one regime r and a portfolio x feasible under r. Its optimum is min over r of [the best portfolio given r], so enumerating the menu gives the exact joint optimum. That makes a joint MILP with regime binaries unnecessary.
3. **Proposed menu, about 8 regimes**, chosen to separate the levers:

| Regime | Duties | Question it answers |
|---|---|---|
| `none` | 0 | untariffed comparator |
| `mfn` | MFN only | normal trade |
| `current` | Dec 2026 stack | status quo |
| `current_no_fl` | current without the forced-labour 301 | the court challenge |
| `cells_only` | current on cells; MFN on materials | protect the assembly step only |
| `materials_only` | current on CAM, AAM, lithium; MFN on cells | protect the upstream only (raises US cell costs) |
| `storage_lfp` | current on LFP cells and LFP CAM only | target the exposed segment |
| `excess_capacity` | current + pending 301 | escalation |

4. **Sourcing rules.** FEOC/MACR rules for 45X and 48E become a regime attribute when they are added (phase 3). The menu then crosses duty structures with rule settings.

### What each (regime, floor) pair reports

| Measure | Definition | Status |
|---|---|---|
| Federal cost | fiscal PV of the portfolio | have |
| Net federal cost | fiscal PV − tariff revenue PV | new: subtraction |
| Buyer cost | price rise × units bought, PV | have |
| Deadweight loss | Harberger triangle on forgone units | have |
| Foreign rent | price rise paid on allied/partner supply (US buyers' money leaving the US) | new: Δp × partner volume by stage |
| National cost | MCPF × net federal cost + deadweight + foreign rent. Domestic producer rents and revenue are transfers. | new: combination |
| Deployment emissions | certain, per year and cumulative | have |
| Transition potential | insurance, per cutoff and per year at a stated probability | have |
| Competitive capacity | US plants that stand alone within 10% of the market price | built 2026-12-16 |

### Selection: no single "best" without a stated value

- **Pareto set.** For each floor, keep the regimes not beaten on all of national cost, net federal cost, buyer cost and deployment emissions.
- **Epsilon selection.** The cheapest national-cost regime subject to:
  - buyer cost ≤ a stated limit (affordability);
  - deployment emissions ≤ a stated limit (climate).
- **Weighted selection, labelled normative:** a user-stated $ per tonne CO2e and a weight on buyer cost.
- **Outputs:**
  - `trade_choice.csv`: one row per (regime, floor).
  - `trade_choice_frontier.csv`: the Pareto set.
  - A short table in BATTERY_CHAIN.md.

### Cost and build effort

- **Compute.** About 8 regimes × the security floors (50% and 80% cells, plus a budget curve). With HiGHS, roughly 20 minutes per regime dataset, about 3 hours in parallel. The trade sensitivity runner (`scripts/63`) already does builds plus targeted solves, so the menu reuses it.
- **Code:**
  - regime definitions in config: stage-level duties, so `cells_only` etc. need no new code;
  - foreign rent and national cost in pm_trade.R (pure);
  - a selection function (Pareto + epsilon), pure;
  - a runner script (scripts/65), a doc section and tests.
- **Estimate:** about a day, plus run time.

### Phase 3, if the menu proves too coarse

Independent duty levels by stage (3^7 combinations) would make enumeration impractical. Phase 3 would add:
- regime binaries per stage level;
- per-stage price changes, which are linear in the duties;
- demand responses, which are linear in price;
- precomputed CfD rows for each level of the plant's own-stage price and its input-cost change, gated by those binaries;
- buyer cost and revenue linearised at baseline volumes, with the error reported against an exact rebuild of the chosen regime.

Build this only if the menu shows that the best regime mixes stage levels in ways the menu misses.

### Decisions needed before building

1. **The menu.** Is the table above the right set? Should anything be added, such as an EV-cells-only or a lithium-only regime?
2. **The MCPF on net federal cost.** The model's scenarios use 0.2.
3. **Whether to report a weighted pick at all**, and if so the default $/t CO2e. The alternative is to report only the Pareto and epsilon views.

## Weak points to carry into results

- **No US estimate exists for how battery cost shocks pass through** to EV or storage prices. The 0.9 used is a judgement anchored on credit pass-through.
- **The EV elasticities come from years when purchase credits existed.** The 30D credit ended on 2025-09-30.
- **Storage elasticities have no econometric basis.** They are judgements anchored on AEO2022 and scenario evidence.
- **The forced-labour 301 annex has not been read** for 2504.10, 3801.10 or 2842.90.
- **Estimates of the US-made vs Chinese storage premium vary about 2.6×:** about $40/kWh turnkey (BNEF) vs about $100 (Modo/Benchmark).
