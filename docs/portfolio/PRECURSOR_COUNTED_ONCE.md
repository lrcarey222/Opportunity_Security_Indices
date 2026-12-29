# Partner precursor counted once: what moved

*Superseded, 29 December 2026: this note records what one correction did on 23 December, and its figures are kept as they were. The [correction to allied supply](ALLIED_SUPPLY_CORRECTED.md) has since raised most costs. 80% of both cell types costs $24.5bn, half of both $6.7bn, 80% of NMC cells $2.2bn, and keeping 70% of vehicle output $3.7bn. Coverage with no new money is 11%, not 25%.*

*Three conclusions below no longer hold. Keeping 70% of vehicle output now takes five supported US precursor plants, not two. 80% of NMC cells takes two, not one. A graphite stockpile on its own is no longer worth buying. The conclusion that US cathode plants lack trusted precursor still stands.*

*Later the same day the stockpile's resale value was corrected too, which moves most costs here by a further $0.1–0.5bn. Current figures: [BATTERY_CHAIN.md](BATTERY_CHAIN.md).*

Correction of 23 December 2026 to PAM's US battery results. Before is commit `001804dd`, on `main` since pull request 452; after is the branch `fix/pam-precursor-once`. Costs are federal, present value 2027–52, with no US duties on Chinese goods unless stated.

## The fault and the fix

PAM gave US cathode plants 85 kt of Korean and Japanese precursor in 2030 and 110 kt in 2035 (`baseline.central.pcam.par`). That precursor was already inside the finished cathode PAM counts from the same countries (`baseline.central.cam_nmc.par`). An option, `PCAM_ALLY_OFFTAKE`, let PAM buy 40 kt more from the same plants.

- **Baseline:** partner precursor is now zero, and the option is off (`enabled: false`).
- **Old treatment:** kept as the named case `precursor_twice` in `config/portfolio/pilot_us/battery_chain.yml`. When this note was written, rebuilding it gave the earlier battery dataset exactly. Since the stockpile correction, use `--case=before_2026_12_23` for that; `precursor_twice` now undoes only the precursor change.
- **Judgement on record:** `EV-JUDG-PCAM-PARTNER` in the evidence register: central 0, range 0 to 110 kt a year. Korea makes more non-Chinese precursor than its US-bound cathode needs, but no record shows any on offer to US cathode plants.

## What moved most

| | Before | After |
|---|---|---|
| Keep 70% of US electric-vehicle output in a cutoff | $0.24bn | $2.57bn |
| 80% of NMC cells | nothing | $1.66bn |
| 80% of both cell types | $17.9bn | $19.6bn |
| Half of both cell types | $3.15bn | $3.15bn |
| Coverage with no new money | 25% | 25% |

## Why

- **US cathode plants now lack trusted precursor.** They could make about 40% of the NMC cathode the US needs in 2035, but only about 1 kt of the 93 kt of precursor they need is trusted. NMC cathode met in a cutoff falls from 89% to 52%, nearly all of it allied.
- **Graphite alone no longer protects vehicle output.** Before, NMC cells had cathode and lacked graphite, so a $0.24bn stockpile was enough. Now cathode runs out first. Keeping 70% of output takes two US precursor plants ($1.35bn), 58 kt a year of allied NMC cathode ($0.88bn), a stockpile ($0.26bn) and 10 kt of allied LFP cathode ($0.08bn).
- **A stockpile on its own protects $0.1bn of output.** PAM would spend only $39m on it.
- **The 80% portfolio adds one US precursor plant and 57 kt a year of allied NMC cathode.** Those two items cost $1.66bn, which is the whole increase, and the whole cost of 80% NMC cells.
- **Half of cells, and coverage with no new money, do not move.** LFP sets both, and LFP uses no precursor.
- **Vehicle output lost with no new policy rises from $11.3bn to $15.1bn.** The same cathode shortfall causes it. The amount each portfolio protects is measured against that higher loss.
- **Portfolios built for storage cells protect fewer vehicles.** Half of cells protects $2.0bn of vehicle output, not $2.8bn: its stockpile used to free graphite for NMC cells, which now stop for lack of cathode.
- **Large emissions targets get cheaper, not dearer.** Savings are counted against the no-policy case, which now loses more, so there is more to win back. The most expensive targets (20 Mt and above) cost less, and 50 Mt becomes possible.
- **Budgets of $500m to $2bn a year buy 1 to 3 points less coverage.** At those levels NMC cathode becomes a second limit, so part of the money goes there instead of to LFP.

## Every figure in the battery memo that moves

### In the text

| Figure in the text | Before | After |
|---|---|---|
| 80% coverage, federal cost | $17.9bn | $19.6bn |
| 60% coverage, federal cost | $5.8bn | $6.1bn |
| From 60% to 80% | $12.1bn | $13.4bn |
| 80% with new US plants only | $30.4bn | $32.3bn |
| 80% with US plants and a stockpile | $22.7bn | $24.6bn |
| 80% without a stockpile | $22.8bn | $24.4bn |
| Coverage from $500m a year | 56% | 54% |
| PAM's choice at 5% cutoff odds, federal cost | $0.4bn | $3.1bn |
| … vehicle output it protects | $4.3bn | $8.0bn |
| … break-even cutoff odds | 0.8–1.3% | 3.2–5.4% |
| 50% coverage, vehicle output protected | $2.8bn | $2.0bn |
| 50% coverage, break-even cutoff odds | 9–16% | 13–22% |
| 80% coverage, vehicle output protected | $7.3bn | $9.7bn |
| 80% coverage, break-even cutoff odds | 21–35% | 17–28% |
| Vehicle output lost with no new policy | $11.3bn | $15.1bn |
| 80% portfolio: US plant investment | $7.8bn | $8.3bn |
| … price contracts and allied purchases | $16.0bn | $17.6bn |
| … federal cost of US plants | $15.3bn | $16.1bn |
| … federal cost of allied supply and stockpile | $2.6bn | $3.5bn |
| 80% with duties removed (demand higher) | $22.2bn | $24.1bn |
| 80% with today's duties | $6.8bn | $7.5bn |
| Duties: extra national cost | $11bn | $10bn |
| 80% if US plants are cheaper | $10.4bn | $10.6bn |
| 80% if US plants are dearer | $25.5bn | $26.7bn |
| 80% with 45X for ten years | $8.3bn | $9.7bn |
| 80%, dearest stress case | $25.6bn | $27.1bn |
| Stress cases where $500m a year buys a US cell plant | 2 | 1 |
| 100 draws: 80% cost, 5th percentile | $10.3bn | $10.6bn |
| 100 draws: 80% cost, median | $22.2bn | $23.5bn |
| 100 draws: 80% cost, 95th percentile | $35.4bn | $33.9bn |
| 100 draws: draws that reach 80% | 68 | 66 |
| Model runs behind the memo | 163 | 164 |
| Policy options to choose from | 66 | 65 |
| Options marked illustrative | 12 | 11 |
| Evidence register entries | 70 | 71 |
| Keep 70% of vehicle output, federal cost | $0.2bn | $2.6bn |
| … vehicle output protected | $3.3bn | $7.0bn |
| … break-even cutoff odds | 0.6% | 3.0–5.1% |
| Tagged inputs that involve judgement | 37 | 38 |
| Break-even odds of going from the first portfolio to the second | 1–2% | removed |
| 80% of NMC cells, federal cost | nothing | $1.7bn |
| NMC cathode need met in a cutoff | 89% (Exhibit 1) | 52% |
| Graphite stockpile alone, federal cost | not in the memo | $39m |
| … vehicle output protected | not in the memo | $0.1bn |
| … break-even cutoff odds | not in the memo | 2.4% |

### Exhibit 1, where the chain is weakest

| Step | Column | Before | After |
|---|---|---|---|
| NMC precursor | Demand met in a cutoff, no new money | 95% | 1% |
| NMC cathode | Demand met in a cutoff, no new money | 89% | 52% |

The title changed too. It said LFP cathode and graphite were the tightest links; it now says precursor, LFP cathode and graphite are the weakest.

### Exhibit 4, cost of each extra point of coverage

| Coverage step | Before | After |
|---|---|---|
| 25% to 30% | $35m a point, $0.2bn in total | $35m a point, $0.2bn in total |
| 30% to 40% | $121m a point, $1.4bn in total | $121m a point, $1.4bn in total |
| 40% to 50% | $177m a point, $3.1bn in total | $177m a point, $3.1bn in total |
| 50% to 60% | $267m a point, $5.8bn in total | $299m a point, $6.1bn in total |
| 60% to 70% | $684m a point, $12.7bn in total | $733m a point, $13.5bn in total |
| 70% to 80% | $526m a point, $17.9bn in total | $610m a point, $19.6bn in total |
| 80% to 90% | $667m a point, $24.6bn in total | $726m a point, $26.8bn in total |

### Exhibit 5, what the 80% portfolio buys

| Step | Column | Before | After |
|---|---|---|---|
| Total | US plant investment | $7.8bn | $8.3bn |
| Total | of which private | $2.3bn | $2.5bn |
| Total | Federal loans | $5.5bn | $5.8bn |
| Total | Federal cost (present value) | $17.9bn | $19.6bn |
| NMC cathode | whole row | – | 1 US precursor plant (30 kt) and 57 kt a year of allied cathode; $0.4bn; $0.1bn; $0.3bn; $1.7bn |

### Exhibit 6, the most each route reaches

| Route | Most it reaches, before | After |
|---|---|---|
| US plants, allied purchases and stockpiles | 98% at $29.7bn | 98% at $32.2bn |
| US plants and stockpiles | 84% at $24.7bn | 84% at $27.1bn |
| US plants only | 84% at $33.4bn | 84% at $35.8bn |
| Allied purchases and stockpiles | 40% at $2.0bn | 40% at $2.0bn |

### Exhibit 7, strategy dashboard

| Strategy | Column | Before | After |
|---|---|---|---|
| Constrained budget, existing authority | EV output protected | $1.2bn | $0.4bn |
| Constrained budget, $500m a year | Federal cost | $4.8bn | $4.5bn |
| Constrained budget, $500m a year | US plant investment | $1.7bn | $1.3bn |
| Constrained budget, $500m a year | Weakest cell type covered | 56% | 54% |
| Constrained budget, $500m a year | EV output protected | $3.7bn | $3.0bn |
| Constrained budget, $500m a year | US plant jobs | 500 | 400 |
| Constrained budget, $500m a year | What limits it | Four US cathode plants; no US cell plants | Three US cathode plants; no US cell plants |
| Selective intervention | Federal cost | $0.4bn | $3.1bn |
| Selective intervention | US plant investment | none | $2.0bn |
| Selective intervention | EV output protected | $4.3bn | $8.0bn |
| Selective intervention | US plant jobs | none | 700 |
| Selective intervention | What limits it | Builds no US plants; leaves storage cells exposed | Five US precursor plants and a stockpile; leaves storage cells exposed |
| New US plants only | Federal cost | $30.4bn | $32.3bn |
| New US plants only | US plant investment | $15.3bn | $16.5bn |
| New US plants only | Weakest cell type covered | 80% | 81% |
| New US plants only | EV output protected | $7.4bn | $9.9bn |
| New US plants only | US plant jobs | 6,200 | 6,600 |
| New allied supply and stockpiles only | EV output protected | $1.4bn | $0.6bn |
| Combined strategy | Federal cost | $17.9bn | $19.6bn |
| Combined strategy | US plant investment | $7.8bn | $8.3bn |
| Combined strategy | EV output protected | $7.3bn | $9.7bn |
| Combined strategy | US plant jobs | 3,100 | 3,300 |

### Exhibit 8, stress tests

| Stress case | 80% coverage, before | After | $500m a year, before | After |
|---|---|---|---|---|
| LFP plant limits doubled | $17.9bn | $19.6bn | 56% | 54% |
| US plants 25% cheaper to build, 10% cheaper to run | $10.4bn | $10.6bn | 63% | 63% |
| 45X at full rate for ten years | $8.3bn | $9.7bn | 63% | 59% |
| Low EV and storage demand | $2.2bn | $2.2bn | 96% | 96% |
| Chinese LFP prices 20% higher | $10.6bn | $12.3bn | 63% | 61% |
| Cost of equity 3 points lower, debt 2 lower | $16.0bn | $17.4bn | 59% | 58% |
| Investors less averse to price risk | $17.8bn | $19.5bn | 56% | 54% |
| Investors more averse to price risk | $18.0bn | $19.7bn | 55% | 54% |
| Investors respond sharply to returns | $15.6bn | $17.1bn | 59% | 58% |
| Cost of equity 3 points higher, debt 2 higher | $20.1bn | $21.9bn | 54% | 54% |
| Chinese LFP prices 20% lower | $25.2bn | $26.8bn | 53% | 53% |
| Cutoff lasts three years | $20.5bn | $21.3bn | 53% | 53% |
| 45X repealed for new plants | $19.5bn | $21.2bn | 54% | 54% |
| Investors respond weakly to returns | $22.6bn | $24.4bn | 53% | 53% |
| Allies rely more on Chinese inputs | $18.2bn | $20.6bn | 55% | 53% |
| US plant pipeline slips | $25.6bn | $27.1bn | 48% | 48% |
| US plants 25% dearer to build, 10% dearer to run | $25.5bn | $26.7bn | 53% | 53% |
| Allied supply half as large | cannot reach 80% (1% short) | cannot reach 80% (1% short) | 46% | 40% |
| High EV and storage demand | cannot reach 80% (20% short) | cannot reach 80% (20% short) | 33% | 32% |

Exhibits 2 and 3 (plant economics) do not move. Exhibit 9 changes only where it repeats a figure above.

### Conclusions that changed

| Before | After |
|---|---|
| A graphite stockpile probably pays for itself; US plants are not shown to | Protecting vehicle output is borderline at PAM's 5% cutoff odds; the rest is not shown |
| NMC cells need no new plants to reach 80% | They need no new cell plants, but do need a US precursor plant and more allied cathode |
| PAM's choice at 5% odds is a stockpile plus allied precursor, with no US plants | Five US precursor plants plus a stockpile |

What to buy first (LFP cathode, then a graphite stockpile), the jump in cost past 60% coverage, and the case for mixing US plants, allied supply and stockpiles all stand.

## PAM's other stored results

### Targets

| Target | Federal cost before | After | EV output protected before | After |
|---|---|---|---|---|
| 50% of cells by 2030 | $3.7bn | $3.7bn | $0.3bn | $0.6bn |
| 50% of cells by 2035 | $3.1bn | $3.1bn | $2.8bn | $2.0bn |
| 80% of cells by 2035 | $17.9bn | $19.6bn | $7.3bn | $9.7bn |
| 80% of cells, China cuts off the US only | $15.6bn | $15.8bn | $6.9bn | $6.6bn |
| 80% of cells, no stockpiles | $22.8bn | $24.4bn | $7.3bn | $9.7bn |
| 80% of NMC cells | nothing | $1.7bn | nothing | $3.3bn |
| 80% of LFP cells | $17.1bn | $17.1bn | $2.3bn | $1.5bn |
| 80% at every stage except precursor | $18.4bn | $20.2bn | $7.6bn | $10.0bn |
| 80% of graphite | $1.2bn | $1.2bn | $3.3bn | $0.1bn |
| Keep 70% of the EV output at risk | $0.2bn | $2.6bn | $3.3bn | $7.0bn |
| Keep 80% of it | $1.7bn | $4.2bn | $6.0bn | $9.7bn |
| Keep 90% of it | $12.1bn | $14.7bn | $8.6bn | $12.4bn |
| EV output weighed at 5% cutoff odds a year | $0.4bn | $3.1bn | $4.3bn | $8.0bn |

### Budgets

| Budget | Coverage before | After | Total cost before | After |
|---|---|---|---|---|
| No new money | 25% | 25% | nothing | nothing |
| Existing authorities | 39% | 39% | $0.5bn | $0.5bn |
| $250m a year | 48% | 48% | $2.4bn | $2.4bn |
| $500m a year | 56% | 54% | $4.8bn | $4.5bn |
| $1bn a year | 67% | 66% | $10.7bn | $9.6bn |
| $2bn a year | 85% | 82% | $21.9bn | $21.8bn |
| $4bn a year | 98% | 98% | $29.7bn | $32.2bn |

### Coverage by stage

| Stage, 2035, no new money | Before | After |
|---|---|---|
| NMC precursor, for US cathode plants | 95% | 1% |
| NMC cathode | 89% | 52% |
| NMC cells | 51% | 51% |
| Lithium chemicals | 69% | 69% |
| Graphite | 35% | 35% |
| LFP cathode | 25% | 25% |
| LFP cells | 25% | 25% |

### Cost of keeping emissions savings

| Emissions savings kept in a cutoff, at least | No cell target, before | After | 80% of cells, before | After |
|---|---|---|---|---|
| 5 Mt | $0.1bn | $0.7bn | $17.9bn | $19.6bn |
| 10 Mt | $0.4bn | $1.5bn | $17.9bn | $19.6bn |
| 15 Mt | $1.8bn | $2.6bn | $17.9bn | $19.6bn |
| 20 Mt | $4.3bn | $4.1bn | $18.4bn | $19.6bn |
| 25 Mt | $6.7bn | $5.7bn | $20.1bn | $20.1bn |
| 30 Mt | $10.1bn | $8.5bn | $23.3bn | $22.2bn |
| 35 Mt | $13.6bn | $10.8bn | $26.5bn | $24.5bn |
| 50 Mt | infeasible | $34.0bn | infeasible | $34.0bn |

### 100 draws of 40 inputs (`scripts/64`)

| Median (p05 to p95), 100 draws | Cost before | After | Draws that reach it, before | After |
|---|---|---|---|---|
| 80% of cells, no duties | $22.2bn ($10.3bn to $35.4bn) | $23.5bn ($10.6bn to $33.9bn) | 68 | 66 |
| 50% of cells, no duties | $4.9bn ($1.8bn to $18.7bn) | $5.2bn ($1.8bn to $19.4bn) | 100 | 100 |
| 80% of cells, today's duties | $7.9bn ($2.2bn to $17.0bn) | $8.9bn ($2.2bn to $17.9bn) | 77 | 76 |
| 50% of cells, today's duties | $1.0bn ($0.1bn to $5.9bn) | $1.0bn ($0.1bn to $5.9bn) | 100 | 100 |

The draws are the same ones as before. No draw got cheaper: 80% of cells rose by up to $2.9bn without duties. The top of the range falls only because the most expensive draw can no longer reach 80% and drops out.

### Duties (`scripts/65`)

| Duties | 80% cells: federal cost before | After | 80% cells: national cost before | After | 50% cells: federal cost before | After |
|---|---|---|---|---|---|---|
| No tariffs | $22.2bn | $24.1bn | $15.8bn | $16.8bn | $4.6bn | $4.6bn |
| MFN only | $20.8bn | $22.6bn | $16.8bn | $17.6bn | $3.9bn | $3.9bn |
| Current (December 2026) | $6.8bn | $7.5bn | $27.0bn | $26.9bn | $0.9bn | $0.9bn |
| Current without forced-labour 301 | $10.8bn | $11.5bn | $25.1bn | $25.0bn | $1.5bn | $1.5bn |
| Cells only | $10.5bn | $12.0bn | $16.6bn | $17.7bn | $2.9bn | $2.9bn |
| Materials only | $17.0bn | $17.7bn | $26.3bn | $26.1bn | $1.7bn | $1.7bn |
| Storage LFP only | $6.5bn | $8.0bn | $18.8bn | $19.9bn | $0.9bn | $0.9bn |
| With the excess-capacity 301 | $4.8bn | $5.4bn | $34.3bn | $33.5bn | $0.6bn | $0.6bn |

Federal cost rises under every set of duties. National cost falls slightly under broad duties, because PAM had also counted the extra profit duties give allied suppliers on that same precursor. No tariffs is still the cheapest choice nationally, for 80% and for half of cells.

## Agreement with the NEIS integration

<!-- PENDING: neis -->
*True on 23 December. The integration has not yet been rebuilt on the correction of 28 December.*

The integration's special case `precursor_once` is gone: its central case and PAM's stored results now give the same cost for every portfolio both solve, and a test checks it. The inverted case `precursor_twice` puts the old figures back in the runs where it matters.

## Side runs rebuilt later

These side runs still carried the double count when this note was written. They were rebuilt with the stockpile correction: the `_dy3`, `_slip`, `_nolinks`, `_demand-*` and `_progx4` datasets and outputs, `outputs/portfolio/pilot_battery_chain_trade-*`, `trade_sensitivity*.csv` (`scripts/63`) and the political profile. The memo uses one of them, the unlinked coverage of 53%, which depends only on LFP cells.

## Rebuild it

```
Rscript scripts/59_build_portfolio_graphite_dataset.R --learning=central --allied=central
Rscript scripts/61_build_portfolio_battery_chain.R
Rscript scripts/55_build_portfolio_model.R pilot_battery_chain
Rscript scripts/64_portfolio_uncertainty.R
Rscript scripts/65_portfolio_trade_choice.R
Rscript scripts/pam_memo/01_runs.R --part=strategies   # then path, loo, stress
Rscript scripts/pam_memo/02_economics.R
python scripts/pam_memo/04_build_memo.py
python scripts/pam_memo/05_pdf.py
```

The old results: add `--case=before_2026_12_23` to `scripts/61`, then run `scripts/55` on `pilot_battery_chain_before_2026_12_23`.
