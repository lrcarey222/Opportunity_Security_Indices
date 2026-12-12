# US battery supply-chain policy portfolio (first test, 2026-12-12)

**PROVISIONAL.** This is the first multi-capability portfolio run. It covers lithium chemicals, cathode active material (CAM), anode graphite (AAM) and cells, and allocates one budget across them.

| | Path |
|---|---|
| Inputs and judgements (`[S]` sourced, `[D]` derived, `[J]` judgement) | `config/portfolio/pilot_us/battery_chain.yml` |
| Dataset builder | `scripts/61_build_portfolio_battery_chain.R`, using the shared helpers in `R/portfolio/pm_build.R` |
| Scenarios | `config/portfolio/scenarios_pilot_battery_chain.yml` |
| Outputs | `outputs/portfolio/pilot_battery_chain*` |

## How the chain is built

**One driver: US cell production.** This follows the IEA Global EV Outlook 2026 stated-policies path (pp.230–231): "less than 350 GWh in 2030 and just over 400 GWh in 2035", about 40% of committed nameplate capacity. The model uses 340 GWh (2030) and 410 GWh (2035) as central values. It replaces the higher 586 GWh path used in the stand-alone graphite run.

**Stage demand = driver × BatPaC 6.0 feedstock intensities.** These include BatPaC's yields and assume an 80% nickel-chemistry / 20% LFP mix.

| Stage | Intensity | 2030 demand | 2035 demand | Baseline trusted supply (2030) | Untrusted share of 2030 demand |
|---|---|---|---|---|---|
| Lithium chemicals | 539 t LCE/GWh | 183 kt LCE | 221 kt | 59.5 kt domestic (GCIM existing + 75% of 45 kt under construction) + 16 kt Chile/Argentina imports | 59% |
| Cathode (CAM) | 1,556 t/GWh | 529 kt | 638 kt | 30% domestic + 45% Korea/Japan [D/J from IEA]; committed domestic rises to 50% by 2035 (IEA) | 25% |
| Anode graphite (AAM) | 931 t/GWh | 317 kt | 382 kt | 14.7 kt domestic + 73.8 kt non-China imports | 72% |
| Cells | — | 340 GWh | 410 GWh | 80% domestic + 5% Korea/Japan [D/J from IEA] | 15% |

Cathode and cell baselines are shares of demand, so they grow with it (`baseline_scales_with_demand`). The lithium and graphite baselines are absolute.

**Options by stage** (CfD strikes are set at a 90% investment probability):

| Stage | Domestic CfD programme (with learning) | Allied options | Stockpile |
|---|---|---|---|
| Lithium | DLE/brine plant (South West Arkansas: 22.5 kt, $1.45bn, opex $5,924/t); strike $19.8k vs $15k/t market | Offtake from Chile/Argentina/Australia (60 kt, +$1,000/t [J]) | 5 kt LCE tranches at $15k/t |
| Cathode | Ultium-scale CAM plant (30 kt, ~$24k/t capex); strike $26.1k vs $25k/t | Korean offtake (60 kt, +$2,000/t [J]); Korean CAM plant co-funded (capex ×0.33, C2ES) | none (degrades) |
| Graphite | From the graphite pilot (synthetic and natural CfD, learning) | Data-based access (+45/+84 kt at $5,500/t); allied JVs | 10 kt tranches at $6k/t |
| Cells | 10 GWh LFP storage cell plant (~$100m/GWh capex); strike $62.6 vs $50/kWh | Korean/Japanese cells (30 GWh, +$10/kWh [J]) | none |

- **Stockpile cover** = tranche ÷ disruption length. The model is run for **1-year** and **3-year** China cutoffs.
- **Committed cathode capacity** (from IEA's path) enters at zero additional cost, like the DoD–MP magnet deal.

## Results: minimum additional federal cost of chain floors (PV, $bn)

A chain floor applies the same trusted share to all four stages: a cell floor without material floors is hollow.

| Chain floor | 1-year China cutoff | 3-year China cutoff | Binding stages |
|---|---|---|---|
| 50% by 2030 | 0.5 | 1.8 | graphite, lithium |
| 80% by 2030 | **2.1** | **11.5** | graphite (stockpile, natural CfD, allied JV), lithium |
| 50% by 2035 | 0.7 | 2.8 | graphite, lithium |
| 80% by 2035 | **3.7** | **8.7** | graphite ($2.9bn / $6.3bn), lithium ($0.9bn / $2.4bn) |
| 80% by 2035, no stockpiles | 10.9 | 10.9 | graphite, lithium |
| 80% by 2035, existing authorities only | 4.1 (stockpiles + offtake) | **infeasible** (30% short) | CfDs need new authority |
| 80% by 2035, domestic only | 5.5 | 13.1 | |

### Budget curve: what a given annual budget buys

The objective is to maximise the trusted share of the *least-covered* stage in 2035, subject to an annual federal budget cap.

| Annual budget cap | Lowest stage coverage (1-yr cutoff) | PV spent | Lowest stage coverage (3-yr cutoff) | PV spent |
|---|---|---|---|---|
| $0 | 23% (graphite) | 0 | 23% | 0 |
| $250m/yr | 71% | $2.6bn | 49% | $2.5bn |
| $500m/yr | 85% | $4.4bn | 65% | $4.8bn |
| $1bn/yr | 92% | $8.3bn | 81% | $8.9bn |
| $2bn/yr | 97% | $18.4bn | 93% | $17.6bn |
| $4bn/yr | ≥100% | $32.7bn | ≥100% | $36.7bn |

**Spending order:**
1. Graphite stockpile and allied lithium offtake come first.
2. Then lithium stockpile, graphite natural-AAM CfD plants and allied graphite offtake.
3. Then lithium DLE plants and allied cell offtake.
4. Cell plants and cathode come in only above about $1bn/yr, and dominate spending at $2–4bn/yr.

Returns diminish steeply. The first $250m/yr raises the weakest stage from 23% to 49–71%; going from 92% to 97% costs about $10bn PV more. Small residual selections in a few budget runs (for example, graphite grant programmes adding negligible capacity) are solver artefacts and do not change coverage.

## What it says

1. **Graphite is the chain's weak link.** It is the most China-dependent stage, at 72% untrusted in 2030. It takes most of the money at every floor, and it is the least-covered stage with no new money (23%).
2. **Lithium is the second gap, but an easier one.** Trusted lithium refining is abundant: Chile and Argentina alone are projected at about 575 kt LCE by 2030, against 183 kt of US demand. The gap closes mainly through offtake and stockpiles, with domestic DLE plants for longer disruptions.
3. **Cathode and cells need little additional federal money on the IEA path.** The committed domestic build-out plus Korean supply already gives a high trusted share. Their cost appears only at very high budgets, where the maximin objective pushes every stage above 90%. Cell plants are the most expensive capacity in the chain.
4. **Disruption length is the most consequential judgement.** For a 1-year cutoff, stockpiles of graphite and lithium chemicals carry most of the floor, and 80% by 2035 costs about $3.7bn. For a 3-year cutoff, the stock covers a third as much and the portfolio shifts to plants: $8.7bn, and $11.5bn by 2030.
5. **New authority matters for long disruptions.** With existing authorities only (no CfDs), a 1-year floor can be met with stockpiles and offtake ($4.1bn). A 3-year 80% floor cannot.

## Caveats

- **Baselines.** The cathode and cell baseline shares (30%/45% and 80%/5%) are judgements anchored to IEA text. If US cathode or cell plants keep being paused or cancelled (CAM: BASF, EcoPro, Umicore, ICL; cells: Spring Hill, AESC), those stages become binding.
- **Embedded inputs.** Korean CAM and Korean or Japanese cells are counted as trusted. Their own precursors, lithium and graphite partly come from China, and the model does not trace this. A stress case with partial survival of partner supply would test it.
- **Lithium ownership.** Lithium refining in Argentina includes Chinese-owned projects, so the trusted lithium supply is overstated.
- **Investment response and learning.** Both are illustrative, as in the single-capability pilots.
- **Plant data** comes from web-search snippets (`EV-BAT-PLANTS-2026`) and still needs checking against primary documents.
- **Stockpile costs** (holding loss, carrying rate) are judgements, and the material in stock is assumed to stay usable.
- **Budget scenarios cap annual spending** and maximise the lowest stage coverage (maximin). This is one transparent normative choice among several.
