# What allied supply is worth in a cutoff, and no limit on US cathode plants

28 December 2026. Applies on top of [STOCKPILE_AND_CAR_VALUE.md](STOCKPILE_AND_CAR_VALUE.md). Costs are federal, present value 2027–52. Tags: [S] sourced, [D] derived, [J] judgement.

**Status, 29 December 2026: the stored results are rebuilt.** That covers every `outputs/portfolio/pilot_battery_chain*` folder, the duty comparison and its sensitivity cases, the joint uncertainty draws, the political profile, the GDP, jobs and trade results, and the memo's data tables. They agree with the test runs below. Current figures are in [BATTERY_CHAIN.md](BATTERY_CHAIN.md).

The NEIS integration was rebuilt too, with its [battery page](../integration/us_battery_assessment/index.html) and the lay note on [how NEIS thinks](../how_neis_thinks_batteries/index.html). The input screen was rerun on 29 December: [INPUT_SCREEN.md](INPUT_SCREEN.md).

## Main result

**80% of both cell types by 2035 costs $24.5bn, up from $20.0bn.** It needs 14 supported US LFP cathode plants; the old answer needed nine.

Three things changed on 28 December:

1. **Allied supply is worth less** than the model said (two corrections, below).
2. **The limit of 12 supported US LFP cathode plants is gone** (user decision). No source gave 12. With it and the two corrections, 80% was out of reach: money stopped helping at 74.8%.
3. **Duty revenue was a little too high** (see "Duty revenue").

**80% can be the top target in every stored dataset except the two net-zero ones** without extra options. Those could not reach it before either.

**Can 14 plants be built? The model does not say.** No US LFP cathode plant is known to be under construction, apart from one Chinese-owned project that the model does not count. See "Is it realistic?".

## What was wrong

1. **Iron phosphate was counted as lithium.** Korean makers of LFP cathode buy iron phosphate and some lithium from China. One share (0.60) covered both and sat on the lithium link. The model lets the US send spare lithium to make good such a loss, so all allied LFP cathode counted as trusted. Lithium cannot replace iron phosphate.
2. **Purchase contracts always delivered in full.** The settings say allied output is delivered at 90% in a crisis [J]. That rule was filed under a name used only by co-funded plants, so purchases from allied producers never met it.

## What the model does now

| | 1-year cutoff | 3-year cutoff | Tag |
|---|---|---|---|
| Chinese iron precursor at Korean LFP cathode makers (`cam_lfp_iron`) | 0.60 (0.30–0.90) | 0.40 (0.15–0.70) | J |
| Chinese lithium there (`cam_lfp_li`) | 0.15 (0.03–0.50) | 0.08 (0.02–0.25) | D/J |
| Delivery rate (`crisis_survival_partner`) | 0.90 (0.75–1.00) | 0.90 | J |

Evidence for the shares: `outputs/portfolio/pilot_us/battery_chain/research/lfp_partner_iron.md`.

- **Iron is taken off allied LFP cathode directly.** Its survival is 0.90 × (1 − 0.60) = 0.36, for existing trade and new purchases alike.
- **Losses are not multiplied.** Output is limited by the scarcer input. The lithium link carries only the loss beyond iron, max(0, 1 − (1 − lithium)/(1 − iron)), which is zero at central values. US lithium can restore that part only.
- **If China cuts off the US only,** allies keep their Chinese inputs and only the delivery rate applies.
- **Allied precursor** gets 0.90 × 0.80 (nickel). This has no effect today, because no allied precursor is counted.
- **Without chain links** (`--links=off`) the iron loss is left out, as the other losses of Chinese inputs are.

## How much rests on the two judgements

The iron share and the delivery rate are both judged. Each was changed alone and the central dataset solved again (2035, one-year cutoff; test runs of 29 December, all solved to optimal, not stored).

| | No new money | 50% | 80% | US LFP cathode plants at 80% |
|---|---|---|---|---|
| **As set** (iron 0.60, delivery 0.90) | **10.8%** | **$6.7bn** | **$24.5bn** | **14** |
| Iron 0.30 | 16.8% | $5.5bn | $23.6bn | 12 |
| Iron 0.45 | 13.8% | $6.1bn | $24.0bn | 13 |
| Iron 0.90 | 4.7% | $7.9bn | $25.5bn | 16 |
| Delivery 0.75 | 9.4% | $7.4bn | $25.9bn | 14 |
| Delivery 1.00 | 11.7% | $6.1bn | $22.3bn | 13 |

- **The 80% cost moves by less than 10% either way.** The 50% cost moves by up to 18%.
- **Starting coverage moves most:** 5% to 17%. It is below the old 25% in every case.
- **0.60 may be cautious for 2035.** The research note asks for a test at 0.45, because Korean makers plan to switch to iron oxide. That saves $0.4bn at 80%.
- These runs change one number at a time. They do not test both together, or whether 14 plants can be built.

## Does the 90% also apply to existing allied trade?

Yes, by judgement (`allied_delivery_scope: all`).

- **Against:** the record describes the 90% as a rate for US-contracted output. `research/china_content.md` goes further: it suggests 0.9 when China cuts off the US only, and the Chinese-input losses *instead of* it when allies are cut off too. We apply both, because making a product and sending it to the US are separate steps. No source supports the number for either kind of supply.
- **For:** the risk is that an ally keeps goods for its own industry in a crisis. A signed contract does not make that more likely. With the rate on contracts only, a tonne the US has signed for would be less reliable than the same tonne from the same plant without a contract, and buying would look worse for no reason.
- **The other reading** is one setting: `--case=delivery_rate_contracts_only`. Pipeline growth in allied trade is then treated like the trade it adds to.
- **The effect was small** when tested with the limit of 12: it moved the highest reachable coverage from 76% to 75%. It has not been rerun without the limit.

## No limit on LFP cathode plants

- **Setting:** `programmes.CAML_DOM_CFD.max_plants: demand`. Any programme can use it.
- **What the solver gets:** a finite number that cannot matter. It is the plants that would meet all US demand for LFP cathode with no other supply, even in their first year, when a plant makes a third of full output: demand x 3 / 21.6 kt, rounded up. Central 62; the other datasets 62 to 69; net-zero 172; the 200 draws of `scripts/64_portfolio_uncertainty.R` 43 to 144. `--programme-scale` does not multiply it.
- **Where duties alone would build nearly every plant,** support adds almost nothing per plant and the number would run away. The share support adds is then taken as at least 1% [J]. No stored dataset or draw comes near this (the lowest is 61%).
- **Why the first year counts:** without it the number is 21, and that did bind for 2030, when new plants have only just opened.
- **Proof:** central results at 80%, 50% and the highest reachable are the same with 21, 42, 62 and 124 plants allowed for 2035, and with 62 and 124 for 2030. In the other nine datasets the 2035 results are the same at one, two and three times full-output demand.
- **Plants nobody pays for are kept apart.** The old 12 also set how many plants the *market* might build without support, after duties or once supported plants have cut costs. That is now `market_candidate_plants: 12` [J]. The two used to share the 12; now they add up, so today's duties give 10 supported plants plus 8 by the market at 80%. Without this split, today's duties would have brought up to 10 more free plants. At 24 instead of 12, 80% under today's duties costs $9.1bn instead of $9.3bn, and 50% $1.5bn instead of $1.8bn.

## Before and after

"Corrected, limit 12" has the two allied-supply corrections and the old limit. "Now" is the central dataset.

Lowest coverage of the two cell types, 2035:

| Annual budget | Old | Corrected, limit 12 | **Now** | Cathode plants now |
|---|---|---|---|---|
| $0 | 25.2% | 10.8% | **10.8%** | 0 |
| $250m | 47.7% | 25.3% | **25.3%** | 2 |
| $500m | 53.9% | 41.9% | **41.9%** | 6 |
| $1bn | 66.2% | 60.0% | **60.0%** | 10 |
| $2bn | 81.8% | 74.8% | **76.2%** | 13 |
| $4bn | 98.0% | 74.8% | **98.2%** | 17 |

Federal cost, $bn:

| Target | Old | Corrected, limit 12 | **Now** | Cathode plants now |
|---|---|---|---|---|
| Cells 50% by 2030 | 3.8 | out of reach | **16.0** | 14, all started in 2027 |
| Cells 80% by 2030 | out of reach | out of reach | **34.1** | 27, all started in 2027 |
| Cells 50% by 2035 | 3.3 | 6.7 | **6.7** | 8 |
| Cells 60% by 2035 | not run | 9.8 | **9.8** | 9 |
| Cells 70% by 2035 | 13.8 | 17.5 | **17.5** | 12 |
| Cells 80% by 2035 | 20.0 | out of reach | **24.5** | 14 |
| ... no stockpiles | 24.4 | out of reach | **29.2** | 14 |
| ... US supply and stockpiles only | out of reach | out of reach | **27.6** | 15 |
| ... China cuts off the US only | 16.2 | 18.8 | **18.8** | 7 |
| ... existing authority, existing or unlimited money | out of reach | out of reach | **out of reach** | |
| LFP cells 80% | 17.2 | out of reach | **20.8** | 14 |
| NMC cells 80% | 1.7 | 2.2 | **2.2** | 0 |
| Cells and all their materials except precursor 80% | 20.7 | out of reach | **25.1** | 14 |
| Keep 70% / 80% / 90% of EV output | 2.8 / 4.6 / 15.1 | 3.7 / 8.7 / 19.1 | **3.7 / 8.7 / 19.1** | 0 / 5 / 11 |
| EV value weighed at 5% a year | 3.3 | 3.1 | **3.1** | 0 |
| Highest reachable, 2035 | 98.0% | 74.8% | **98.2%, $40.7bn** | 17 |

Every figure is a proven optimum; no run stopped at a time limit.

**Do not use the 2030 targets as plans.** They are feasible only because the model lets any number of plants start in one year and all open three years later. Fourteen US LFP cathode plants would have to start in 2027. With unlimited money the model starts 40 that year.

- **70% costs $17.5bn, so the last ten points to 80% cost $7.0bn.**
- **The 50% plan changes from buying to building:** eight US LFP cathode plants instead of three.
- **Iron does most of the damage.** With the old limit of 12, the iron correction alone put 80% out of reach; the delivery rate alone added $2.5bn.

The other datasets, 2035, 1-year cutoff unless stated:

| Dataset | 50% | 80% | 80%, old | Supported cathode plants at 80% | Highest reachable | With the limit of 12 |
|---|---|---|---|---|---|---|
| Central | $6.7bn | **$24.5bn** | $20.0bn | 14 | 98.2% | 74.8% |
| 3-year cutoff | $6.5bn | **$26.3bn** | $21.8bn | 12 | 98.2% | 84.8% |
| Slower US plant pipeline | $10.2bn | **$31.5bn** | $27.5bn | 14 | 84.5% | 73.0% |
| Export demand | $7.2bn | **$26.4bn** | $22.8bn | 14 | 94.5% | 72.0% |
| Duties removed | $7.9bn | **$28.0bn** | $24.6bn | 15 | 90.3% | 68.8% |
| Today's duties | $1.8bn | **$9.3bn** | $8.0bn | 10, plus 8 by the market | 97.6% | 76.3% |
| Excess-capacity duties | $1.2bn | **$6.6bn** | $5.9bn | 10, plus 10 by the market | 98.2% | 78.5% |
| No chain links | $0 | **$10.9bn** | $9.8bn | 0 | 98.2% | 98.2% |
| Net-zero demand | out of reach | **out of reach** | out of reach | | 35.3% | 26.9% |
| Net-zero demand, 3-year cutoff | out of reach | **out of reach** | out of reach | | 35.3% | not run |
| Net-zero demand, four times the options | $49.2bn | **$90.3bn** | $84.1bn | 39, plus 40 by the market | 84.5% | 84.5% |
| Basic (MFN) duties | $7.2bn | **$26.1bn** | $23.1bn | 15 | 90.9% | not run |
| Duties without the forced-labour tariff | $3.2bn | **$13.3bn** | $12.0bn | 13, plus 8 by the market | 95.5% | not run |
| Duties on cells only | $6.0bn | **$15.6bn** | $12.5bn | 14 | 92.9% | not run |
| Duties on materials only | $2.5bn | **$19.3bn** | $18.2bn | 12, plus 8 by the market | 91.7% | not run |
| Duties on LFP storage only | $1.9bn | **$10.1bn** | $8.5bn | 10, plus 8 by the market | 96.7% | not run |

"By the market" counts second-wave sites with 45X only; each stands for the extra chance of a plant (about 9 kt under today's duties), not a whole plant.

## What limits coverage now

**The 10 supported US LFP cell plants and the 20 GWh of Korean LFP cells, in every dataset.** At the highest reachable coverage both are used up. Doubling either one raises the ceiling:

| Highest reachable, 2035 | As set | Cell-plant limit doubled to 20 | Korean cell purchases doubled to 40 GWh |
|---|---|---|---|
| Central | 98.2% | 135% | 107% |
| Slower pipeline | 84.5% | 121% | not run |
| Export demand | 94.5% | 129% | not run |
| Duties removed | 90.3% | 124% | not run |
| Net-zero demand | 35.3% | 49% | not run |
| Net-zero demand, four times the options | 84.5% | 138% | not run |

These limits are also judgements, and were **not** changed. Coverage above 100% means supply beyond demand.

- **At 80% the cell-plant limit does not bind at central values** (six of ten are used, nine with the slower pipeline). The 60 kt of Korean LFP cathode does not bind either; the plan buys 10 kt.
- **What is used up at 80%:** the graphite stockpile, 15 of 15 tranches, in most datasets; natural-graphite plants, 4 of 4, in the 3-year and no-stockpile cases; Korean LFP cells under most duty regimes.
- **Net-zero demand:** doubling the cell plants is not enough for 50%.

**In the uncertainty draws, the same two limits stop 80%.** All figures are without duties unless stated.

| 100 draws, 2035 | Old | **Now** |
|---|---|---|
| Draws where 80% can be reached: no duties / today's duties | 66 / 76 | **62 / 76** |
| 80%, federal cost where reachable, p05–p95 (median) | $10.9–34.3bn (23.9) | **$13.3–37.4bn (26.7)** |
| 50%, federal cost | $1.9–19.8bn (5.4) | **$4.6–22.5bn (9.3)** |

- **Removing the cathode plant limit rescued no draw.** All 34 old failures still fail. Four more fail because allied cells now arrive at the delivery rate and not in full.
- **LFP cell supply explains 36 of the 38 failures.** This is inferred by arithmetic from the settings; the results do not store which stage falls short.
- **The cost range leaves out the 38 hardest draws.** Counting them as dearer than the rest, the middle draw costs about $31.9bn. Details: [BATTERY_CHAIN.md](BATTERY_CHAIN.md#joint-uncertainty).

## Is it realistic?

**US LFP cathode plants, 80% plan against what has been announced**

| | Plants | Capacity | Status |
|---|---|---|---|
| Needed at 80%, central | 14 supported | 420 kt nameplate, 302 kt expected output | 4 start in 2027 and open in 2030; 10 start in 2030 and open in 2033 |
| Needed at 50%, central | 8 supported | 240 kt nameplate, 173 kt expected output | 2 start in 2027, 6 in 2030 |
| Announced, not Chinese-owned | 3 | 80 kt: unidentified owner in South Carolina 50, Mitra Chem 15, Wildcat/EnergyX 15 | none under construction (6K Energy, Tennessee, 10 kt, is, but it is a mixed plant counted as NMC) |
| Announced, Chinese-owned (counted as zero) | 1 | 60 kt | "under construction" in one file, match uncertain |
| Cancelled | 1 | ICL St. Louis, 30 kt, the plant the model copies | cancelled November 2025 after DOE withdrew $197m |
| In the baseline | | 10.5 kt expected in 2035 | [D] |

- **The plan needs about five times the announced capacity,** on top of it. Source: `research/pipeline_plants.csv`.
- **Nothing in the model slows a building programme.** The four starts a year allowed per agency count programmes, not plants.
- Fourteen plants cost about $6.9bn to build at the ICL estimate of $494m each.

**Iron phosphate.** The model does not check where US cathode plants get their iron. The answer depends on the process [S/J, `research/input_metal_salts.md`]:

| Iron phosphate needed a year, 2035 | 50% plan | 80% plan |
|---|---|---|
| US LFP cathode output, plan plus pipeline | 183 kt | 313 kt |
| If every plant uses it (0.976 t per t) | 179 kt | 305 kt |
| If 35% of output does, the note's central share for US plants | 63 kt | 107 kt |
| If supported plants copy the ICL design (iron powder), pipeline at 35% | 4 kt | 4 kt |
| **Trusted supply to the US** | **3.2 kt** (0 to 25) | **3.2 kt** (0 to 25) |

So the 80% plan works only if nearly all the new plants use iron powder or iron oxide, or if a US iron phosphate industry is built alongside. The iron powder and phosphoric acid would then need the same check.

## Duty revenue

Extra US NMC cell plants that duties bring forward replace Chinese cells, which then pay no duty. The model counted the duty anyway; every other stage was already right. Fixed. The remaining imports cannot go below zero, because the market's response is capped at the gap left after US and allied supply. Slightly more duty now comes from graphite, because the new US cell plants import it.

| Dataset | Revenue before, $m | **Revenue now, $m** |
|---|---|---|
| Today's duties | 44,797 | **43,340** |
| Excess-capacity duties | 50,797 | **49,373** |
| Without the forced-labour tariff | 33,227 | **31,735** |
| Cells only | 34,876 | **33,297** |
| LFP storage only | 39,432 | **39,415** |
| Materials only | 14,711 | **14,706** |
| Basic (MFN) duties | 4,342 | **4,325** |
| Duties removed | 0 | **0** |

Present value 2027-52, before any new policy. No portfolio or federal cost changes.

## What this does not cover

- **US LFP cathode plants need iron phosphate or iron powder too, and the model does not check where it comes from.** The corrected plans lean harder on these plants, so 80% for $24.5bn is a best case. See "Is it realistic?" and [INPUT_SCREEN.md](INPUT_SCREEN.md).
- **Allied LFP cells that use Korean cathode** are not cut again for that cathode's missing iron. The effect is under 2 GWh, or 1 point of coverage.
- **The stand-alone graphite and magnet pilots are unchanged.** In the graphite pilot, purchases still deliver in full. In the magnet pilot, `crisis_survival: 0.9` is in the settings but no script reads it.

## Bring the old treatment back

- `scripts/61 --case=before_2026_12_28` rebuilds the old datasets file for file. Checked for all 16 stored datasets and their package and trade-effect tables; in the scenario files only the dataset name differs.
- `cathode_iron_as_lithium`, `delivery_rate_co_funded_only`, `cathode_plant_limit_12` and `nmc_cell_duty_gross` undo one change each.
- `before_2026_12_23` still gives the dataset from before that date. It now undoes all six changes. Checked for four datasets.
- `precursor_twice` and `stockpile_undiscounted` undo only their own correction. To repeat results published before 28 December, add `before_2026_12_28`, for example `--case=stockpile_undiscounted,before_2026_12_28`.

Tests: `tests/testthat/test-portfolio-allied-survival.R`.
