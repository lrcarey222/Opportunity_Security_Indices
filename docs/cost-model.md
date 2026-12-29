# Cost model

Estimates what a product costs to make in an economy compared with China, for places where nobody has published a cost.
It was tested against published costs on 27 and 28 December 2026 and **is not good enough to use yet**. No modelled cost is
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
| `data/reference/cost_model/test_*.csv`, `sensitivity.csv` | Results of the third run, written by scripts 02 and 03. |
| `data/reference/cost_model/run_1/`, `run_2/` | Results of the first run and of the corrected one, kept as they were. No script writes here. |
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
rule. The wind gaps, which joined the evidence table after the second run, are used in no run.

Three runs were made. The first stands as the result of the test. A review then found errors in the inputs, in the calculation
and in how six of Stanford's published figures were matched: its cathode and cell costs include precursor made in the same
country, and the model's do not. Those six were restated with precursor at its cost in China. All errors were corrected
together, whatever their effect, and the test was run once more. It was decided before that run that a pass would not unlock
estimates. The first results were known when the corrections were made, so it is not a fresh test.

A third run on 28 December changed one thing. It added two published gaps: Roland Berger's for solar modules and for
nickel-based battery cells in the EU. The rules were written before it was computed. Roland Berger leaves plant cost out, so
both are compared with the model without plant cost. When the run was made the evidence page counted both. Later the same day,
with the results known, it was decided to show them there without counting them. The test still uses them, and no figure in
the run changed. It is not a fresh test either: both gaps were found before the
first run, and there is one for each group where five are needed.

| Mark | | Batteries, wages version | Batteries, fuller | Solar, wages version | Solar, fuller |
|---|---|---|---|---|---|
| Median error no larger than publishers' own disagreement | First run | 7.7 of 18.7, met | 16.6 of 18.7, met | 16.7 of 23.5, met | 15.8 of 23.5, met |
| | Corrected | 7.6 of 23.7, met | 11.4 of 23.7, met | 18.3 of 23.5, met | 15.1 of 23.5, met |
| | Third | 7.9 of 17.2, met | 11.0 of 17.2, met | 18.3 of 24.8, met | 16.4 of 24.8, met |
| In the right band or published range at least 67% of the time | First run | 60%, missed | 20%, missed | 57%, missed | 86%, met |
| | Corrected | 70%, met | 30%, missed | 55%, missed | 86%, met |
| | Third | 73%, met | 36%, missed | 58%, missed | 87%, met |
| Leans less than 10 points high or low | First run | +7.2, met | +15.5, missed | -16.7, missed | +6.8, met |
| | Corrected | +6.9, met | +10.4, missed | -18.3, missed | +5.3, met |
| | Third | +6.6, met | +9.9, met | -18.3, missed | +5.6, met |
| Smaller error than the economy's average gap on other products | First run | 7.7 v 56.8, met | 16.6 v 56.8, met | 16.7 v 9.5, missed | 15.8 v 9.5, missed |
| | Corrected | 7.6 v 59.9, met | 11.4 v 59.9, met | 18.3 v 9.0, missed | 15.1 v 9.0, missed |
| | Third | 7.9 v 57.3, met | 11.0 v 57.3, met | 18.3 v 11.1, missed | 16.4 v 11.1, missed |
| **All four** | First run | No | No | No | No |
| | Corrected | **Yes** | No | No | No |
| | Third | **Yes** | No | No | No |

Errors are in points of China's cost. The config lists each correction, and what was left alone and why.

**The two new gaps.** No verdict changed. The new gaps, all without plant cost, in percent above China:

| | Roland Berger | Wages version | Fuller version |
|---|---|---|---|
| Nickel-based battery cell, EU | 45 | 37 | 51 |
| Whole solar module, EU | 34 | 44 | 68 |

The wages version comes close on battery cells for the wrong reason. Counting cathode and anode as bought materials, as the
slide does, Roland Berger has 5 points of labour and 37 of materials. The model has 29 points of labour, and 6 of materials
in the wages version or 10 in the fuller one. On solar, Roland Berger counts the energy used to make silicon as a material.
Leaving silicon out of the model too, energy is 19 points on the slide and 13 in the model, and labour 5 and 24. With plant
cost left in the model the four figures would be 32, 55, 39 and 75, and no verdict changes.

The two gaps also enter the published ranges and the other marks' yardsticks, which now mix figures with and without plant
cost. The wider range turns one older comparison from wrong to right (Fraunhofer ISE on modules in Europe, wages version).

**How much the battery pass is worth.** The corrected run and the third run both pass batteries in the wages version. That is
worth little, for five reasons.

- It came only from restating Stanford's three cathode figures. With every other correction and without that one, the
  version scores 60% and fails (64% in the third run).
- It turns on one comparison, out of ten in the corrected run and eleven in the third. A Chinese wage or power price at the
  low end of its range undoes it, and so does a German power price at the high end. All three move the German cathode.
- The US cell counts as right only because the model's figure falls below the IEA's. Without the IEA's figures the
  version scores 60% and fails (64% in the third run).
- Nine of the figures come from one Stanford workbook. Its cells contain its cathode, which contains its precursor.
- Restating the figures also moved Stanford further from the IEA, which made the first mark easier (23.7 points, not
  18.7). The third run makes it harder again (17.2).

The fuller battery version is no firmer. It fails, but it would pass if staff per unit outside China were 0.6 of
China's, the low end of the range. In the third run it misses one mark instead of two, because its lean fell from 10.4
to 9.9.

**How the marks turned out.** They were kept as set. The first is easy for batteries, where only three pairs of figures
could be compared, each Stanford against the IEA. The third run has five. The second is loose where publishers disagree widely (15 to 140% for
polysilicon in the United States). The third lets leans cancel out: the fuller solar version runs 19 points above IRENA
and 14 below NLR. The fourth is hard for solar, because the simple rule sees the same publishers' figures for
neighbouring steps and the model does not.

**Independence.** Of the 45 solar comparisons in the third run, 44 come from three linked publishers. NLR's figures come from a joint model with
Fraunhofer ISE, and IRENA's tool started from the Australian and US work that also feeds this model's inputs. Without
IRENA's five Australian figures the fuller solar version has a median error of 12.9 and still fails. The other comparison is
Roland Berger's, which lists reports by the IEA, IRENA, NREL and Fraunhofer ISE among its sources. Its EU total and EU
energy cost are close to the IEA's 2022 chart without depreciation, and its materials and overhead are not, so a link is not
ruled out. No verdict changes if its two gaps are set as not independent.

## What was learned

- **Wages alone do not explain the gap.** In solar, the version with only wages, energy and financing comes out 18
  points too low. Plant cost and material prices close most of that.
- **The fuller version tells advanced economies from India and Southeast Asia, but has not been shown to rank the
  advanced ones.** It separates the two in all ten sets of solar figures. The publishers disagree on the order of the
  advanced economies: IRENA puts Germany above the United States, while NLR and Fraunhofer ISE put the United States
  above Europe. The model follows IRENA, whose tool shares sources with it, and not the others. Over all 26 figures of
  the third run the correlation is 0.22. In India and Southeast Asia, guessing no gap at all does better (6.5 points off, against 9.1).
- **Labour is the main reason battery cells come out too high.** In the model, labour adds 33 points to the cost of a US
  cell. The IEA says 9 and Stanford about 4. For an EU cell, on Roland Berger's cost lines and without plant cost, it says 5
  and the model 29. At equal staffing, the labour share in the IEA's nickel cell implies about 195 staff per GWh of yearly
  output in a US plant, which has not been checked against operating plants.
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
4. **Published figures the model has not seen**, to test it on, at least five for a product group. Wind was searched for
   on 28 December 2026 and has one (next section). The third run added one each for EU solar modules and EU
   battery cells, which were known before the first run. No separate search has been made for electrolysers. The IEA has gaps for wind and electrolysers, but they would not count, because it supplies the cost
   shares.

## Wind: one fair comparison found, so no test was run

The test needs five independent comparisons for a product group. The rules below were written on 28 December 2026, before
the new search reported. The Roland Berger, IEA and GLWN figures were already known by then. No wind cost has been
estimated.

A published wind figure counts if:

1. It is the cost of making the item in a named economy and in China, both from one source. Selling prices, bids, customs
   values and claims with no method do not count.
2. The item is a nacelle, a blade, a tower or the whole turbine. The model has no cost make-up for generators, gearboxes or
   foundations.
3. Parts are made in the same economy, or the source says which are bought from China.
4. The publisher supplies none of the model's wind inputs, which rules out the IEA.
5. It does not come from a paid data provider.
6. The source does not itself doubt the number, and the Chinese figure is for a normal Chinese product.
7. Figures scaled from one another count once.
8. The data are from 2018 or later, because the model's wages and prices are for 2024 and 2025.

| Figure | Counts? | Why |
|---|---|---|
| Roland Berger for Agora (2023), onshore turbine, EU against China: 685 and 602 EUR per kW | Yes | Its own cost build-up, though it lists IEA reports among its sources. It leaves out plant cost and holds materials and overhead equal, so nearly all of the gap is labour. It does not say where parts are made. The EU cost covers all five main parts, which is read here as made in the EU. The slide calls the Chinese figure best in class, which is read here as a leading plant making a normal product. A later slide (132) marks the EU cost indicative, which is read as a caution and not as doubt about the number (both rule 6). The evidence page shows this gap without counting it, because plant cost is left out. The test could use it as it uses the study's solar and battery gaps. |
| The same study, offshore turbine | No | Scaled from the onshore figure. |
| IEA (2024 and 2026), turbines, nacelles, towers and blades | No | The IEA supplies the cost shares. |
| GLWN for the US Department of Energy (2014), towers, blades and generators | No | Suppliers' quotes collected in a project that ran from January 2013 to June 2014. The authors call the German tower quotes inflated, and the one Chinese blade maker used US and European materials. |
| GWEC and MEC+ (2023), turbines mostly made in India, quoted by CEEW (2024) | No | Called a cost in one place and a price in another. The reports that quote it give no method, and the original could not be opened. |
| European Commission, COM(2025) 74, onshore turbine components, EU and US as one range | No | No method, component list or source given. The figures around it are the IEA's. |
| Indian industry associations, turbines or components | No | No method in what could be read. One original could not be opened. |
| Selling prices, bids and the EU and Canadian tower duty cases | No | The Chinese side is a price, not a cost. |

The wind gaps joined the evidence table on 28 December, after the second run. Every run leaves them out (`not_in_test` in
the config). With the EU's and Brazil's wind gaps averaged into the simple rule of the third run, that rule would be 3
points closer for batteries and 2 further off for solar, and no verdict changes. The model has still not been
compared with any wind figure.

How firm the count is:

- Dropping rule 8 alone adds one more, GLWN's tower made in the United States. It comes out 13% above China, added up here
  without profit, freight and tariff. The report itself says 15%, with profit.
- Waiving the need for a method as well adds the Indian turbine quoted by CEEW, which makes three.
- Without the IEA's own figures, five can be reached only by dropping rules 6 and 8 together. Four of the five would then come from GLWN's one survey, including the
  German tower quotes its authors doubt and blades set against a Chinese maker that is not typical.

A consultancy's figure for turbines made in India was also seen. It gives no method, assumes 60% local parts, and its terms
bar use without consent, so it is not cited here.

The search covered Europe, North America, Asia, Australia, Brazil, South Africa and academic papers, with one quick look at
Turkey. No academic paper was found that builds up wind manufacturing costs by country and includes China. About 50 pages
could not be opened. The ones most worth a second look are the European Commission's Joint Research Centre wind reports
(site down until 4 January 2027), the white paper on renewable energy manufacturing by the Confederation of Indian
Industry (2025-26), GWEC's India outlook (2023) and Mission Critical (2023), and Australia's anti-dumping case 621 on wind
towers.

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
