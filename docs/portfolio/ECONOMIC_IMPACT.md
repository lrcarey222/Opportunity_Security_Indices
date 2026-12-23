# GDP, supplier jobs and trade balance (reporting layer, 2026-12-23)

This layer estimates how much US GDP and how many jobs come from the US plants each solved battery portfolio funds, and what the portfolio does to the US battery trade balance. **It is reporting only:** nothing here feeds the optimiser.

**Model version.** These results use the model as corrected on 2026-12-22 ([BATTERY_CHAIN.md](BATTERY_CHAIN.md), "Corrections of 2026-12-22"). The correction raised the federal cost of 80% cells from $12.8bn to $17.9bn but left the plants the same (5 cell, 9 cathode), so the economic effects barely moved. The 3-year-cutoff, pipeline-slip and export-demand cases were rebuilt on the corrected model on 2026-12-23. The scripts refuse any dataset built before the correction.

## Results: 80% cells by 2035, 1-year cutoff ($17.9bn federal PV)

| Per year, plants at maturity | Central | Range across US-content cases |
|---|---|---|
| Output value | $3.5bn | – |
| GDP, total | **$1.04bn** | $0.93–1.17bn |
| … at the funded plants | $0.28bn | – |
| … at their US suppliers | $0.76bn | $0.65–0.89bn |
| Jobs, total (gross) | **6,000** | 5,600–6,600 |
| … at the funded plants | 3,100 | – |
| … at their US suppliers | 2,900 | 2,400–3,400 |
| One-off construction: GDP | $4.0bn | $3.6–4.5bn |
| One-off construction: job-years | 21,500 | 19,300–24,100 |

- **Net jobs.** At Bartik's average share, about 940 of the 3,100 direct jobs are a net national gain (range 160–2,200). The rest are filled by people who would otherwise work elsewhere. See "Macro conditions" for the effect of location.
- **Other portfolios** (central, per year):

  | Portfolio | Federal cost (PV) | GDP | Gross jobs |
  |---|---|---|---|
  | 50% cells by 2035 | $3.1bn | $0.18bn | 860 |
  | $1bn a year | $10.7bn | $0.54bn | 3,100 |
  | Expected-value EV optimum | $0.4bn | 0 | 0 |

  The EV optimum buys a stockpile and allied offtake, so it funds no US plants.

### Other cases: 80% cells by 2035

| | Central | 3-year cutoff | Pipeline slips | More EV exports |
|---|---|---|---|---|
| Federal cost (PV) | $17.9bn | $20.5bn | $25.6bn | $20.2bn |
| GDP per year | $1.04bn | $1.16bn | $1.51bn | $1.14bn |
| Gross jobs | 6,000 | 6,700 | 9,000 | 6,700 |
| … of which at the plants | 3,100 | 3,500 | 4,900 | 3,500 |
| Net jobs, average economy, today's sites | 1,160 | 1,290 | 1,830 | 1,310 |
| Change in battery trade balance per year | +$0.9bn | +$1.0bn | +$1.2bn | +$0.9bn |
| Change in imports from China per year | −$3.6bn | −$3.9bn | −$5.9bn | −$3.9bn |
| Equipment imports, one-off | $3.5bn | $3.8bn | $5.3bn | $3.9bn |

- **The cases with the most jobs are the ones that cost most.** If the pipeline slips, federal support has to pay for plants the market was expected to build. More jobs in that case means more subsidised jobs, not a better outcome.
- **The slip case starts from a worse position:** without new policy, imports from China are $11.6bn a year in 2035, against $6.8bn in the central case.

### What GDP at the plants depends on

GDP at the plants is the most uncertain part, because these plants sell at about what their inputs cost:

| Case | At the plants | At suppliers | Total |
|---|---|---|---|
| First-plant costs, no learning | −$0.17bn | $0.96bn | $0.79bn |
| **Central: import-parity prices, learned costs** | $0.28bn | $0.76bn | $1.04bn |
| US prices under current duties | $1.14bn | $0.76bn | $1.89bn |

- **How to word the first-plant case.** At untariffed import prices and first-plant costs, the plants' output is worth slightly less than the inputs they buy. Policy support covers the gap, and support is not GDP. Do not write that the plants "reduce GDP".
- **The duty case is mostly higher prices,** paid by battery buyers, not more production. BEA would record it, because it measures output at actual US prices.

## Trade balance

US battery trade in 2035, $bn a year (central, 1-year cutoff):

| | No new policy | 80% cells by 2035 | 50% cells by 2035 |
|---|---|---|---|
| Battery trade balance | −12.3 | **−11.4** | −12.1 |
| Imports from China | 6.8 | **3.3** | 6.0 |
| Imports from allies | 5.5 | 6.4 | 5.9 |
| Precursor imports, origin unknown | 1.2 | 1.2 | 1.2 |

How the 80% portfolio gets from −$12.3bn to −$11.4bn:

| Step | $bn a year |
|---|---|
| Fewer LFP cell imports | +1.9 |
| Fewer LFP cathode imports (US output up 194 kt, US cell plants need 82 kt more) | +0.9 |
| More graphite imports for the new cell plants | −0.2 |
| Fewer lithium exports, because US cathode plants use it | −0.7 |
| Other imported inputs (foil, separator, electrolyte and so on) | −0.8 |
| Premium paid to allied suppliers | −0.3 |
| **Net change** | **+0.9** |

- **Imports from China fall by $3.6bn, but the deficit falls by only $0.9bn (7%).** New plants import much of what they use, and allied purchases replace Chinese imports rather than removing them.
- **State the fall in dollars, not as a share.** The US also buys $1.2bn of cathode precursor that no contract covers. If all of it is Chinese, imports from China fall by 44%; if none is, by 52%.
- **Building the plants costs imports first:** about $3.5bn of equipment, one-off, or almost four years of the annual gain.
- **The first wave of plants moves the 2030 balance by $0.2bn.**
- **The expected-value EV optimum slightly widens the deficit** (−$0.02bn): it buys allied supply at a premium.

**Method** (`R/economy/pm_trade_balance.R`). US demand for cells is fixed. At each stage, imports are what US plants downstream use less what US plants make; a surplus is exported at the world price. Allied purchases displace Chinese imports first. Prices exclude US duties, as customs values do. As a check, the trade gain before the allied premium equals the GDP the plants and suppliers add, apart from unallocated costs. Allied precursor in the model is already inside imported cathode, so it is not counted as a supply for US cathode plants.

**Read it as a sector balance.** The overall US trade balance depends on national saving and investment, so a smaller battery deficit does not mean a smaller national one. Two more limits: the no-new-policy level counts only trusted US output, so it slightly overstates imports, and stockpile purchases are left out.

## Macro conditions

The headline outputs assume an average economy. `scripts/82_portfolio_macro_scenarios.R` re-runs them under other conditions, using the assumptions in `config/portfolio/pilot_us/economy/macro.yml`. Results below are for 80% cells by 2035, 1-year cutoff.

### Labour market: net jobs from 3,100 direct jobs

| Where the plants go | Tight national economy | Average | Slack |
|---|---|---|---|
| Today's battery clusters | 390 | **1,160** | 1,530 |
| Highest-unemployment existing sites | 700 | 2,120 | 2,180 |

- **Location matters as much as the business cycle.** In an average economy, moving the same plants to the highest-unemployment sites nearly doubles net jobs. In a slack economy the gain is smaller, because the net share is capped at 70%.
- **1,160 replaces 940 when location is known.** The 940 in the results uses Bartik's average share of 30%. About a quarter of the jobs would go to high-unemployment areas (for example Kankakee, IL and Washington Court House, OH), which lifts the average share to 37%.
- **Method.** Each plant site gets a tier from its commuting zone's unemployment (USDA ERS, mean of 2018, 2019, 2022 and 2023), ranked against all US commuting zones by labour force. Net shares by tier follow Bartik: 10% tight (lowest fifth), 30% average, 50% distressed (top fifth) and 68% severe (top tenth). National conditions scale the share by 0.33, 1 or 1.5, within 5–70%.

### Interest rates and who lends

Private debt, private equity and the federal loan rate move together by 2 points. The 3% discount rate stays fixed.

| Rates | Lender | Federal cost (PV) | Private investment per federal $: supported plants | … counting plants the market then builds unaided |
|---|---|---|---|---|
| Low | Federal loan | $15.8bn | 0.18 | **0.30** |
| Low | Private only | $17.3bn | 0.53 | 0.66 |
| **Base** | **Federal loan** | **$17.9bn** | **0.15** | **0.15** |
| Base | Private only | $20.1bn | 0.45 | 0.45 |
| High | Federal loan | $20.3bn | 0.13 | 0.13 |
| High | Private only | $23.3bn | 0.38 | 0.38 |

- **Low rates roughly double private leverage** with a federal loan, from 0.15 to 0.30. Most of the gain is about $1.6bn of plants the market builds without support: 6.9 GWh a year of NMC cells and 5.9 kt of lithium chemicals. They would claim about $0.16bn of 45X credits, which is not in the federal cost column.
- **Low rates also cut the federal cost,** by $2.1bn against the base case. High rates add $2.3bn.
- **Private lending triples private leverage but costs the government more,** at every rate level: $1.5bn more at low rates, $2.2bn at base and $3.0bn at high. Without the cheap federal loan, each plant needs a higher contract price. A high leverage ratio is therefore not a sign of a cheaper programme.
- **Federal loans are worth most when rates are high.**
- **The supported plants do not change:** 5 cell and 9 cathode plants in every case.

### Limits

- **National scaling factors are judgement.** The direction is well supported; the size is not. Economists disagree on how much larger multipliers are in recessions.
- **Tiers are relative.** Unemployment was low in the years used, so "severe" means the worst tenth of the country (about 4.5% or higher at these sites), not a depressed labour market. Bartik measures distress by employment rates, not unemployment.
- **Gross jobs, GDP and trade do not respond** to macro conditions. Neither do battery demand, construction costs or the exchange rate, which all would in a real downturn.
- **Investment in market-built plants is implied** from their capacity and plant cost, not solved. The model does not capture the reverse: planned plants that high rates would stop.
- **Private debt shares are assumed** (60%, 50% and 40% of capex at low, base and high rates).
- **The federal credit-subsidy rate is held at 7.8%** at every rate level.
- **Graphite plants keep base-rate financing.** The 1-year 50% and 80% portfolios fund none.

## Method

1. **Output** (`pme_added_output`): tranches × expected plant output × additionality, for the US plants a portfolio brings about: supported plants, and any follow-on plants the market then builds without support. Each plant's values are read at its start year. The committed pipeline is left out.
2. **GDP at the plants:** market value of output less purchased inputs.
3. **Supplier GDP and jobs** (`pme_io_model`, `pme_commodity_multipliers`): each purchase runs through domestic requirements built from BEA's 2017 benchmark tables (402 industries), with imports netted out.
   - Jobs come from pay in each supplier industry and 2025 pay per worker.
   - Check: US value added plus imports accounts for each dollar to within 2% for 368 of 372 commodities, and within 5.2% for the rest.
4. **Bottom-up recipes** (`stage_recipes.csv`). BEA's battery industry was mostly lead-acid in 2017, so each stage has its own operating and capital cost breakdown. The recipes sum to the plant configs, and the script stops if they drift apart.
5. **No double counting between stages.** Cathode, precursor, lithium and graphite reduce a cell plant's value added but generate no supplier effect. If the portfolio funds those plants, they are counted at their own stage.
6. **US-made shares.** BEA's averages are wrong for battery-grade inputs, so ten inputs have their own shares, for example copper foil 25% and nickel sulphate 10% [J, anchored on NAATBatt's plant list].
7. **Learning.** Bought-in inputs other than battery materials fall in cost with the model's own learning rates (`learning` in `battery_chain.yml`): each year within a plant, and for a second wave after the first is finished. Plants started together do not learn from each other.
8. **Construction:** capital recipes × investment × additionality. Process equipment uses its own import share (90% for cell plants).

## Caveats

- **Gross, not net.** Supplier effects assume idle workers and capacity. At full employment, much of the activity would have happened elsewhere. The net-jobs range applies to direct jobs only, as in [OUTCOMES.md](OUTCOMES.md). There is no net GDP figure, because no source supports one.
- **Household spending is left out**, so totals are lower than studies that report "induced" jobs.
- **The recipes are mostly judgement.** Only lithium rests on a published cost table. Costs with unknown contents are "unallocated": they count as purchases with no supplier effect. Sources and the checker's corrections: `research/gdp_jobs_recipes.md`.
- **Import shares for equipment are judgement**, with no measured source.
- **Staffing.** Recipe payroll assumes full announced staffing, while direct jobs apply the 0.75 realisation factor.
- **2017 industry structure** is applied to 2025–26 dollars.
- **Construction jobs differ from OUTCOMES.md.** The figure here includes suppliers. `construction_job_years` in `outcomes.csv` counts direct jobs only, at 2.0 per $m. Do not add the two.
- **Not counted:** GDP lost by tariffs or gained by avoiding a cutoff (see "EV assembly at risk" in [BATTERY_CHAIN.md](BATTERY_CHAIN.md)), and the cost of raising the federal money.

## Running it

```
OPSI_BEA_IO_DIR=<capability_space outputs> Rscript scripts/68_build_io_multipliers.R   # only when BEA tables change
Rscript scripts/69_portfolio_gdp_jobs.R [--datasets=...]
Rscript scripts/82_portfolio_macro_scenarios.R [--only=labour|rates]                   # rates takes about 3 minutes
```

The BEA tables (public domain) come from the Industrial Capability Space module's fetchers. The multipliers are committed, so step 2 runs without them. The macro script needs two public-domain USDA ERS files in `data/raw/labour/` (git-ignored): the county unemployment CSV from the [county-level data sets](https://www.ers.usda.gov/data-products/county-level-data-sets/county-level-data-sets-download-data), saved as `ers_unemployment_2000_23.csv`, and `2020-commuting-zones.csv` from the ERS commuting-zones page. Outputs are in `outputs/portfolio/pilot_us/battery_chain/economy/`: `gdp_jobs.csv` (every scenario and case), `trade_balance.csv` and `trade_balance_stages.csv`, and `stage_impacts.csv` (first-plant costs, per $ of output).
