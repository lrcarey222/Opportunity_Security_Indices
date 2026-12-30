# Cost model

Estimates what a product costs to make in an economy compared with China, for places where nobody has published a cost.
It was tested against published costs on 27 December 2026 and **is not good enough to use yet**. No modelled cost is
shown in the Explorer or on the test page, and no score, strategic choice or partner ranking reads this model. The
result files list the model's figures only to show how far off they were.

The test page `/lab/cost-evidence` shows two things from it: what goes into the cost of 17 products in China, and the test
results.

## Files

| File | What it is |
|---|---|
| `config/cost_model.yml` | The test and its marks, the choices made before the first run, products, economies and sources. |
| `data/reference/cost_model/iea_cost_shares.csv` | China's cost shares for 13 products, measured from an IEA chart (script 01). |
| `data/reference/cost_model/company_cost_shares.csv` | China's cost shares for 5 products, from Chinese company accounts. |
| `data/reference/cost_model/locations.csv` | Wages, electricity, gas and cost of capital by economy, each beside a figure for China, on the same basis and year where one was found. |
| `data/reference/cost_model/parameters.csv` | Plant cost, material prices, battery yield and the other ratios to China. |
| `data/reference/cost_model/secondary_checks.csv` | Published figures compared with the model but not counted. |
| `data/reference/cost_model/test_*.csv`, `sensitivity.csv` | Results of the corrected run, written by scripts 02 and 03. |
| `data/reference/cost_model/run_1/` | Results of the first run, kept as they were. No script writes here. |
| `R/cost_model/` | The functions. No file access. |
| `scripts/cost_model/` | 01 measures the shares, 02 runs the test, 03 moves each input across its range, 04 writes the page's file. |

After changing an input: copy the current results to a folder of their own, run 02, 03 and 04 and
`tests/testthat/test-cost-model.R`, and add the change and its result to `runs` in the config.

## How it works

Cost in an economy over cost in China = the sum, over materials, energy, labour, upkeep, plant and other costs, of
*China's share of cost × the price or quantity there over China's*. Other costs are what a company's accounts leave
over, and are held the same everywhere. All of it except labour is divided by relative yield. China is 1 by
construction. Nothing is fitted to a published gap.

Two versions were tested:

- **Wages, energy and financing.** The idea behind the labour and capital cost data in the legacy index.
- **Fuller version.** Adds plant cost, material prices and battery yield.

A step is costed alone. Battery cells and the whole solar module assume every step is made in the same economy, except
cathode precursor, which costs the same everywhere.

## The test

Four marks were written down before any estimate was computed. A product group must meet all four, on comparisons whose
publisher supplied no input to the model. The IEA supplies the cost shares, so the model's errors are not measured against
the IEA's published gaps. Those gaps are still used in how far publishers disagree, in the published range and in the simple
rule.

Two runs were made. The first stands as the result of the test. A review then found errors in the inputs, in the calculation
and in how six of Stanford's published figures were matched: its cathode and cell costs include precursor made in the same
country, and the model's do not. Those six were restated with precursor at its cost in China. All errors were corrected
together, whatever their effect, and the test was run once more. It was decided before that run that a pass would not unlock
estimates. The first results were known when the corrections were made, so it is not a fresh test.

| Mark | | Batteries, wages version | Batteries, fuller | Solar, wages version | Solar, fuller |
|---|---|---|---|---|---|
| Median error no larger than publishers' own disagreement | First run | 7.7 of 18.7, met | 16.6 of 18.7, met | 16.7 of 23.5, met | 15.8 of 23.5, met |
| | Corrected | 7.6 of 23.7, met | 11.4 of 23.7, met | 18.3 of 23.5, met | 15.1 of 23.5, met |
| In the right band or published range at least 67% of the time | First run | 60%, missed | 20%, missed | 57%, missed | 86%, met |
| | Corrected | 70%, met | 30%, missed | 55%, missed | 86%, met |
| Leans less than 10 points high or low | First run | +7.2, met | +15.5, missed | -16.7, missed | +6.8, met |
| | Corrected | +6.9, met | +10.4, missed | -18.3, missed | +5.3, met |
| Smaller error than the economy's average gap on other products | First run | 7.7 v 56.8, met | 16.6 v 56.8, met | 16.7 v 9.5, missed | 15.8 v 9.5, missed |
| | Corrected | 7.6 v 59.9, met | 11.4 v 59.9, met | 18.3 v 9.0, missed | 15.1 v 9.0, missed |
| **All four** | First run | No | No | No | No |
| | Corrected | **Yes** | No | No | No |

Errors are in points of China's cost. The config lists each correction, and what was left alone and why.

**How much the one pass is worth.** Little, for five reasons.

- It came only from restating Stanford's three cathode figures. With every other correction and without that one, the
  version scores 60% and fails.
- It turns on one comparison out of ten, the German cathode. A Chinese wage or power price at the low end of its range
  undoes it, and so does a German power price at the high end.
- The US cell counts as right only because the model's figure falls below the IEA's. Without the IEA's figures the
  version scores 60%, and the first mark could not be measured.
- Nine of the ten figures come from one Stanford workbook. Its cells contain its cathode, which contains its precursor.
- Restating the figures also moved Stanford further from the IEA, which made the first mark easier (23.7 points, not
  18.7).

The fuller battery version is no firmer. It fails, but it would pass if staff per unit outside China were 0.6 of
China's, the low end of the range.

**How the marks turned out.** They were kept as set. The first is easy for batteries, where only three pairs of figures
can be compared, each Stanford against the IEA. The second is loose where publishers disagree widely (15 to 140% for
polysilicon in the United States). The third lets leans cancel out: the fuller solar version runs 19 points above IRENA
and 14 below NLR. The fourth is hard for solar, because the simple rule sees the same publishers' figures for
neighbouring steps and the model does not.

**Independence.** The 44 solar comparisons come from three linked publishers. NLR's figures come from a joint model with
Fraunhofer ISE, and IRENA's tool started from the Australian and US work that also feeds this model's inputs. Without
IRENA's five Australian figures the fuller solar version has a median error of 12.9 and still fails.

## What was learned

- **Wages alone do not explain the gap.** In solar, the version with only wages, energy and financing comes out 18
  points too low. Plant cost and material prices close most of that.
- **The fuller version tells advanced economies from India and Southeast Asia, but has not been shown to rank the
  advanced ones.** It separates the two in all ten sets of solar figures. The publishers disagree on the order of the
  advanced economies: IRENA puts Germany above the United States, while NLR and Fraunhofer ISE put the United States
  above Europe. The model follows IRENA, whose tool shares sources with it, and not the others. Over all 25 figures the
  correlation is 0.21. In India and Southeast Asia, guessing no gap at all does better (6.5 points off, against 9.1).
- **Labour is the main reason battery cells come out too high.** In the model, labour adds 33 points to the cost of a US
  cell. The IEA says 9 and Stanford about 4. At equal staffing, the labour share in the IEA's nickel cell implies about
  195 staff per GWh of yearly output in a US plant, which has not been checked against operating plants.
- **The solar publishers disagree on overhead, profit and material prices.** In the United States, NLR is 80 to 97
  points above IRENA on each step, with tariffs taken out. On average about 50 of those are overhead and profit and 27
  are materials, read from chart colours. This model leaves out overhead and profit.
- **Graphite is unexplained.** The one study puts the US gap at 128%. The model says 15 to 33%, the largest error of
  all. The study charges 15% a year for capital over 10 years, which explains only a small part.

## What would make it usable

1. **Staff hours per unit from operating plants**, in China and at least two other economies, counting the same staff.
2. **Material prices actually paid**, from customs data at 8 to 10 digits: silver paste, solar glass, frames, foil and
   separators.
3. **One basis for power prices**: the same class of customer in every economy, and Chinese polysilicon and graphite
   capacity by province.
4. **Published figures the model has not seen**, to test it on, at least five for a product group. Suppliers' quotes for
   wind towers and blades (GLWN, 2012-13) and Roland Berger's gaps have been found and are not in the evidence table
   yet. The IEA has gaps for wind and electrolysers too, but they would not count, because the IEA supplies the cost
   shares.

## What it does not cover

- **Use of capacity.** The model assumes the same use everywhere, and so does Stanford. Chinese plants run well below
  that, and new plants elsewhere do too while they ramp up.
- **Cheap power for polysilicon and graphite.** Chinese plants in low-cost provinces pay about two thirds of the
  national average. The model uses the average.
- **Plant size.** It is inside the IEA's plant costs and the Australian material prices and cannot be separated. IRENA,
  Fraunhofer ISE and Stanford give every country the same plant size, so against them the model should run high.
- **Nickel cells.** The battery breakdown is for the world average mix, while the published gaps are for nickel cells.
  Using the IEA's nickel cell in China instead lowers the model's gap for a US cell from 32 to 28% (wages version) and
  changes no verdict.
- **Tax on profits, overhead and profit.**
- **Subsidies, tariffs, freight of the finished product and exchange-rate moves.**

## Sources and licences

Rows for economies and companies name their source, the place in it, the year and whether the value is stated there (S),
derived (D) or a judgement (J). Parameter rows do too, but for the year. The IEA's shares all come from Figure 7.18, p. 326.
`config/cost_model.yml` gives links and licences. One rule decides what may be used: a figure an organisation publishes
openly as its own analysis may be used with credit, even where it lists paid data among its inputs. A number copied from a
paid provider may not. The IEA's plant costs are in the first group: the IEA publishes them under CC BY 4.0 and lists
Wood Mackenzie and BNEF among its inputs.
