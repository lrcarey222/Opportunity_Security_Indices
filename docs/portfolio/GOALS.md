# Optimising for each outcome (2026-12-29)

The battery model can now be asked for the most of any one outcome, for a balance across them, or for the cheapest way to meet a set of targets. Before this, it minimised cost or maximised trusted supply in a cutoff; GDP, prices, climate and geography were reported afterwards.

This layer adds to the model already built. `R/portfolio` and every stored result are unchanged.

## The goals

| Goal | What is counted | When |
|---|---|---|
| `security` | Lowest trusted share of US cell demand, nickel or LFP, in a one-year China cutoff | cutoff in 2035 |
| `competitive` | Yearly output of new US plants that could stand alone **without any duty** after learning, less materials bought from other stages, $m | normal year, 2035 |
| `gdp` | US value added at funded plants, plants the market builds, and their US suppliers, $m a year | normal year, 2035 |
| `jobs` | Operating jobs at those plants and suppliers (gross) | normal year, 2035 |
| `trade_balance` | US battery trade balance, $m a year | normal year, 2035 |
| `affordability` | What battery buyers gain or lose against untariffed prices, $m present value | normal years, 2027–2052 |
| `climate` | Lifetime Mt CO2e avoided: batteries deployed or lost, plus making goods in the US rather than China | normal years |
| `states` | States expected to receive at least $100m, each matched to a funded plant of its own | by plant decision |

Fiscal cost and national cost are reported for every solve, and can be minimised under targets. The yearly budget is always a limit. In `scripts/101` tariffs share that budget with spending.

**The political goal is geographic breadth only.** It counts states. It does not use party, members or districts, so it cannot target them. [POLITICAL_PROFILE.md](POLITICAL_PROFILE.md) still reports who gains and who pays.

## The levers

- **Everything the model already had:** loans, price contracts, grants, allied offtake, joint ventures and stockpiles.
- **Tariffs, as a menu (`scripts/100`):** each of the eight packages in `battery_chain.yml` is solved and the best is kept. "None" drops even ordinary (MFN) duties, so read it as a comparator.
- **Tariffs, as a tool (`scripts/101`):** the model picks one of six duties (0, 3.5, 16, 28.5, 41 or 50%) for each of five product groups: nickel cells, LFP cells, LFP cathode, graphite and other materials.
- **Squeeze rule:** packages whose duties raise a US maker's input costs by more than its price, beyond 1% of the Chinese price, are never picked. The model does not show running plants cutting output, so it would flatter them. On the menu this rules out only "materials only".
- **New: buyer credits** of $2, 4, 8, 16 or 32 per kWh, separately for EVs and storage, paid 2028–2037 (`scripts/101` uses finer steps, from $1). The credit is paid on every battery bought, not only the extra ones, and comes out of the same yearly budget.

## Four questions

1. **The most of one goal**, then the cheapest portfolio that still delivers 99.9% of it.
2. **Balanced:** every goal moves the largest equal share of the way from today to its best, then total progress is maximised, then cost is cut. "Today" is the current duties and no new money. Goals balanced: security, competitive, GDP, affordability, climate, states. Giving each goal equal weight is a judgement, set in `goals.yml`.
   - `balanced_inside` does the same with the tariffs held fixed: from no new money to the best possible under the same duties.
3. **Targets:** a minimum for each goal, met at the lowest cost.
4. **The ideal package:** the most of one goal, or the balance, with tariffs chosen by the model and minimums on other goals if wanted.

## Results

> **These are best cases.** The model leaves out nine inputs, such as electrolyte salt and separators. When they are required too, a plan built for 80% coverage reaches about 42% ([INPUT_SCREEN.md](INPUT_SCREEN.md)). The security figures here carry the same gap.

Yearly figures are for 2035. Spending, federal balance, national cost and buyers are present values, 2027–2052. Buyers and climate are measured against a world with no battery duties. Federal cost and new spending leave out duty revenue.

### The ideal package for each goal (`scripts/101`)

Here the model sets the duty on five product groups itself, together with credits and every other tool. The answer depends on what "$1bn a year" means:

| Basis | The limit, in every year | What it allows |
|---|---|---|
| `change` | The federal balance may be at most $1bn worse **than under today's duties** | Cutting a duty uses up budget. The fairest test of a package. |
| `net` | New spending less all battery duty revenue is at most $1bn | Duties pay for programmes, but dropping today's duties is free |
| `gross` | New spending is at most $1bn | Duty revenue is ignored |

#### Federal balance at most $1bn a year worse than today (`change`)

| Asked for | Nickel cells | LFP cells | LFP cathode | Graphite | Other materials | Credit per kWh, EV / storage | New spending | Change in federal balance | National cost |
|---|---|---|---|---|---|---|---|---|---|
| Today | 30.6% | 40.9% | 41.2% | 41.2% | 28.7% | $0 / $0 | $0.0bn | — | $8.8bn |
| Climate | 0 | 28.5% | 16% | 0 | 0 | $0 / $0 | $0.0bn | $17.5bn worse | −$1.1bn |
| Affordability | 0 | 28.5% | 16% | 0 | 0 | $0 / $0 | $0.0bn | $17.5bn worse | −$1.1bn |
| Climate, at least half of cells safe | 0 | 41% | 41% | 3.5% | 0 | $1 / $0 | $3.8bn | $13.2bn worse | $1.8bn |
| Security | 0 | 50% | 50% | 50% | 28.5% | $0 / $0 | $4.4bn | $9.6bn worse | $17.7bn |
| GDP | 0 | 50% | 50% | 50% | 28.5% | $0 / $0 | $11.2bn | $10.4bn worse | $8.0bn |

| Asked for | Security | Stand-alone output | GDP | Jobs | Trade | Buyers | Climate, Mt | States |
|---|---|---|---|---|---|---|---|---|
| Today | 12% | $0.0bn | $9.3bn | 30.8k | −$16.9bn | −$76.5bn | −126 | 0 |
| Climate | 10% | $0.0bn | $9.1bn | 30.4k | −$17.1bn | −$40.8bn | −57 | 0 |
| Affordability | 10% | $0.0bn | $9.1bn | 30.4k | −$17.1bn | −$40.8bn | −57 | 0 |
| Climate, at least half of cells safe | 50% | $0.0bn | $9.7bn | 32.9k | −$16.1bn | −$58.3bn | −80 | 4 |
| Security | 68% | $0.0bn | $10.1bn | 35.4k | −$15.9bn | −$83.8bn | −129 | 7 |
| GDP | 36% | $5.0bn | $13.2bn | 39.9k | −$12.0bn | −$83.8bn | −119 | 14 |

- **For climate, the budget goes on cutting duties, not on subsidies.** The best package keeps 28.5% on LFP cells and 16% on LFP cathode, drops the rest, and spends nothing new. It more than halves the climate loss of today's duties (−57 Mt against −126). Affordability gives the same package.
- **Climate with half of cells safe needs duties on LFP cells and cathode,** both 41%, with 3.5% on graphite, a $1 EV credit and $3.8bn of spending. It beats today on safe cells, climate and buyers.
- **Security wants high duties on everything but nickel cells.** It reaches 68% of cells, at a national cost of $17.7bn.

#### Spending less duty revenue at most $1bn a year (`net`)

| Asked for | Nickel cells | LFP cells | LFP cathode | Graphite | Other materials | Credit per kWh, EV / storage | New spending | Change in federal balance | National cost |
|---|---|---|---|---|---|---|---|---|---|
| Security | 0 | 50% | 50% | 16% | 0 | $0 / $0 | $12.1bn | $34.8bn worse | $23.8bn |
| Competitiveness | 0 | 50% | 28.5% | 41% | 0 | $0 / $0 | $24.2bn | $39.9bn worse | $18.3bn |
| GDP | 0 | 50% | 41% | 41% | 0 | $0 / $0 | $22.9bn | $39.3bn worse | $19.1bn |
| Jobs | 0 | 50% | 50% | 50% | 16% | $0 / $0 | $22.0bn | $38.6bn worse | $24.5bn |
| Trade balance | 28.5% | 50% | 50% | 28.5% | 41% | $0 / $0 | $19.9bn | $37.7bn worse | $25.8bn |
| Affordability | 0 | 0 | 0 | 0 | 0 | $1 / $4 | $7.0bn | $50.6bn worse | $1.5bn |
| Climate | 0 | 0 | 0 | 0 | 0 | $4 / $0 | $6.8bn | $50.4bn worse | $1.5bn |
| States | 0 | 16% | 0 | 16% | 0 | $0 / $0 | $16.7bn | $47.3bn worse | $7.7bn |
| Climate, at least half of cells safe | 0 | 0 | 3.5% | 0 | 0 | $1 / $0 | $9.5bn | $52.9bn worse | $5.0bn |
| Climate, half of cells safe, GDP of $10bn, five states | 0 | 0 | 0 | 0 | 0 | $0 / $0 | $10.3bn | $53.9bn worse | $5.1bn |
| **Balanced** | 0 | 16% | 41% | 0 | 0 | $0 / $0 | $18.9bn | $48.9bn worse | $10.3bn |

| Asked for | Security | Stand-alone output | GDP | Jobs | Trade | Buyers | Climate, Mt | States |
|---|---|---|---|---|---|---|---|---|
| Security | 96% | $0.6bn | $11.6bn | 43.1k | −$14.4bn | −$73.5bn | −99 | 13 |
| Competitiveness | 34% | $7.4bn | $14.9bn | 47.3k | −$10.3bn | −$73.7bn | −91 | 17 |
| GDP | 60% | $5.5bn | $15.2bn | 49.1k | −$9.9bn | −$74.8bn | −90 | 19 |
| Jobs | 67% | $5.5bn | $15.3bn | 50.3k | −$9.7bn | −$80.5bn | −102 | 19 |
| Trade balance | 67% | $5.2bn | $15.3bn | 50.1k | −$9.6bn | −$90.8bn | −129 | 19 |
| Affordability | 10% | $0.0bn | $9.3bn | 30.7k | −$17.9bn | $6.9bn | 7 | 0 |
| Climate | 10% | $0.0bn | $9.3bn | 30.8k | −$17.8bn | $6.6bn | 14 | 0 |
| States | 10% | $1.6bn | $10.7bn | 35.3k | −$15.6bn | −$23.6bn | −31 | 20 |
| Climate, at least half of cells safe | 50% | $0.0bn | $9.8bn | 33.1k | −$17.1bn | $1.3bn | 4 | 4 |
| Climate, half of cells safe, GDP of $10bn, five states | 50% | $0.5bn | $10.3bn | 33.6k | −$16.6bn | $0.0bn | 4 | 6 |
| **Balanced** | 64% | $4.7bn | $13.3bn | 41.4k | −$12.9bn | −$26.1bn | −24 | 16 |

- **Climate and affordability choose no duties,** with buyer credits. That leaves the federal balance about $50bn worse than today, because giving up today's revenue does not count against this limit.
- **Output, GDP, jobs and trade choose high duties,** which also pay for more programmes: up to $24.2bn of spending.
- **The balanced package** puts duties only on LFP cells and cathode, and moves every goal 60% of the way from today to its best.
- **The GDP, output and trade answers build many LFP cathode plants.** For GDP it is 19 supported plants plus 6 smaller ones the market adds; for output, 23 plus 4; for trade, 21 plus 10. The model no longer limits supported ones, and no US plant is known to be under construction apart from one Chinese-owned project. Read these as what demand could absorb, not as a forecast.

#### New spending at most $1bn a year, duties ignored (`gross`)

| Asked for | Nickel cells | LFP cells | LFP cathode | Graphite | Other materials | Credit per kWh, EV / storage | New spending | Change in federal balance | National cost |
|---|---|---|---|---|---|---|---|---|---|
| Climate | 0 | 0 | 0 | 0 | 0 | $4 / $0 | $6.8bn | $50.4bn worse | $1.5bn |
| Affordability | 0 | 0 | 0 | 0 | 0 | $1 / $4 | $7.0bn | $50.6bn worse | $1.5bn |
| Security | 16% | 50% | 50% | 50% | 28.5% | $0 / $0 | $12.4bn | $31.5bn worse | $31.3bn |
| GDP | 41% | 50% | 50% | 0 | 41% | $0 / $0 | $11.4bn | $18.2bn worse | $10.9bn |

| Asked for | Security | Stand-alone output | GDP | Jobs | Trade | Buyers | Climate, Mt | States |
|---|---|---|---|---|---|---|---|---|
| Climate | 10% | $0.0bn | $9.3bn | 30.8k | −$17.8bn | $6.6bn | 14 | 0 |
| Affordability | 10% | $0.0bn | $9.3bn | 30.7k | −$17.9bn | $6.9bn | 7 | 0 |
| Security | 96% | $0.9bn | $11.6bn | 43.3k | −$14.5bn | −$86.9bn | −132 | 14 |
| GDP | 34% | $4.7bn | $13.4bn | 41.3k | −$11.5bn | −$90.9bn | −137 | 15 |

#### How sure the search is

- **Best found, not proven.** There are 7,776 duty combinations; 5,472 pass the squeeze rule below, and the search tried 528. It starts from the seven menu packages that pass the squeeze rule, rounded to the six duty levels, and ten random ones, then moves outward from the best.
- **Ties go to lower duties.** Answers within about 1% of the best (about one point for security) count as equal, and the one with the lowest duties wins. `best_in_search` in the file shows what any duties reached.
- **Close contenders are checked again.** One quick solve can make a combination look 1–3% worse than it is. An earlier run missed a better GDP package under `gross` for that reason. Now each combination within 5% of the best (up to 16 per goal) is solved again from the leading portfolios. In the last round no goal's best rose by more than 0.12%.
- **Exact duty levels are not firm.** 36 combinations come within 1% of the best on GDP under `net`, and 20 on jobs. Read the pattern (high or low, and on which products), not the exact rate.

### The eight packages on the menu (`scripts/100`), $1bn a year of new spending

| Asked for | Best tariffs | Security | Stand-alone output | GDP | Jobs | Trade | Buyers | Climate, Mt | States | Federal cost | National cost |
|---|---|---|---|---|---|---|---|---|---|---|---|
| Today, no new money | today's duties | 12% | $0.0bn | $9.3bn | 30.8k | −$16.9bn | −$76.5bn | −126 | 0 | $0.0bn | $8.8bn |
| Security | today plus excess-capacity duty | 95% | $0.6bn | $11.6bn | 43.2k | −$14.8bn | −$92.7bn | −149 | 14 | $12.3bn | $39.1bn |
| Competitiveness | today plus excess-capacity duty | 34% | $5.8bn | $13.0bn | 39.1k | −$12.1bn | −$92.7bn | −144 | 14 | $11.4bn | $11.3bn |
| GDP | today plus excess-capacity duty | 34% | $4.7bn | $13.4bn | 41.3k | −$11.6bn | −$92.7bn | −143 | 15 | $11.4bn | $13.3bn |
| Jobs | today plus excess-capacity duty | 41% | $2.5bn | $12.6bn | 45.8k | −$12.4bn | −$92.7bn | −148 | 12 | $11.5bn | $24.4bn |
| Trade balance | today plus excess-capacity duty | 34% | $4.6bn | $13.4bn | 42.0k | −$11.6bn | −$92.7bn | −144 | 16 | $11.6bn | $14.8bn |
| Affordability | no duties | 10% | $0.0bn | $9.3bn | 30.8k | −$17.8bn | $6.6bn | 14 | 0 | $6.8bn | $1.5bn |
| Climate | no duties | 10% | $0.0bn | $9.3bn | 30.8k | −$17.8bn | $6.6bn | 14 | 0 | $6.8bn | $1.5bn |
| States | today's duties | 12% | $1.6bn | $10.8bn | 35.5k | −$15.1bn | −$76.5bn | −123 | 19 | $10.7bn | $14.0bn |
| **Balanced** | MFN only | 46% | $2.4bn | $11.2bn | 37.0k | −$15.3bn | −$7.1bn | −8 | 9 | $11.0bn | $4.5bn |

- **Two camps.** Security, output, GDP, jobs and trade do best behind the highest duties. Affordability and climate do best with none.
- **Tariffs decide affordability and climate; money barely moves them.** Today's duties cost buyers $76bn and 126 Mt. The best $1bn a year of credits can give back is $6.4bn and 15 Mt while those duties stay.
- **Tariffs and money both drive security.** The same $1bn a year reaches 55% of cells with no duties, 86% under today's and 95% with the extra ones.

#### What tariffs do to the best reachable value, $1bn a year

| Goal | No duties | MFN only | Materials only (not eligible) | Cells only | LFP cells and cathode | Today less forced-labour duty | Today's duties | Today plus excess-capacity duty |
|---|---|---|---|---|---|---|---|---|
| Security | 55% | 57% | 67% | 69% | 83% | 75% | 86% | 95% |
| Stand-alone output | $4.5bn | $4.6bn | $5.1bn | $4.4bn | $4.6bn | $4.7bn | $5.1bn | $5.8bn |
| GDP | $12.1bn | $12.2bn | $13.1bn | $12.1bn | $12.6bn | $12.8bn | $13.2bn | $13.4bn |
| Jobs | 37.6k | 37.8k | 40.5k | 41.0k | 42.7k | 40.4k | 43.4k | 45.8k |
| Trade balance | −$14.5bn | −$14.3bn | −$13.2bn | −$13.4bn | −$12.9bn | −$12.9bn | −$12.1bn | −$11.6bn |
| Buyers | $6.6bn | −$0.6bn | −$14.1bn | −$57.0bn | −$55.0bn | −$51.3bn | −$70.0bn | −$86.3bn |
| Climate, Mt | 14 | 2 | −26 | −84 | −75 | −83 | −111 | −140 |
| States | 15 | 15 | 17 | 18 | 17 | 18 | 19 | 19 |

#### Balanced, by budget

`Progress` is the share of the way from today to the best that every goal reaches together.

| A year | Progress | Best tariffs | Security | Stand-alone output | GDP | Jobs | Trade | Buyers | Climate, Mt | States | Federal cost | National cost |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| $0.5bn | 28% | MFN only | 29% | $1.2bn | $10.3bn | 34.2k | −$16.3bn | −$7.1bn | −10 | 8 | $5.6bn | $2.9bn |
| $1bn | 41% | MFN only | 46% | $2.4bn | $11.2bn | 37.0k | −$15.3bn | −$7.1bn | −8 | 9 | $11.0bn | $4.5bn |
| $2bn | 57% | MFN only | 61% | $4.1bn | $12.7bn | 41.4k | −$13.8bn | −$7.1bn | −3 | 13 | $22.4bn | $11.5bn |

- **From the menu, balance means ordinary (MFN) duties at all three budgets,** with the money going to plants, allied supply and stockpiles, and none to buyer credits.
- **"Materials only" is not a recommendation.** Duties on inputs without duties on cells raise US cell makers' costs by more than their prices. The model does not show running plants cutting output, so it flatters that package (see the squeeze rule above).
- **Progress at different budgets is not comparable.** More money also raises the best that each goal is measured against.

#### If today's duties stay

| A year | Progress | Credit per kWh, EV / storage | Security | Stand-alone output | GDP | Jobs | Trade | Buyers | Climate, Mt | States | Federal cost | National cost |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| $0.5bn | 31% | $0 / $2 | 30% | $1.1bn | $10.2bn | 33.8k | −$16.1bn | −$74.1bn | −123 | 5 | $4.6bn | $11.3bn |
| $1bn | 50% | $2 / $0 | 61% | $2.6bn | $11.5bn | 38.2k | −$14.3bn | −$73.3bn | −114 | 10 | $10.0bn | $11.8bn |
| $2bn | 59% | $2 / $4 | 63% | $4.2bn | $12.8bn | 40.3k | −$13.2bn | −$68.5bn | −106 | 13 | $19.6bn | $14.2bn |

Progress here runs from no new money to the best possible under the same duties.

#### Example target set

At least half of cells safe, buyers no worse off than $8bn, no more than 12 Mt lost, and five states:

| A year | Tariffs | Security | Stand-alone output | GDP | Jobs | Trade | Buyers | Climate, Mt | States | Federal cost | National cost |
|---|---|---|---|---|---|---|---|---|---|---|---|
| $1bn | no duties | 50% | $0.0bn | $9.8bn | 33.3k | −$17.0bn | $0.0bn | 2 | 5 | $8.7bn | $4.7bn |
| $1bn | MFN only | 50% | $0.0bn | $9.8bn | 33.1k | −$17.0bn | −$7.1bn | −10 | 5 | $8.2bn | $5.2bn |
| $2bn | no duties | 50% | $0.0bn | $9.8bn | 33.3k | −$17.0bn | $0.0bn | 2 | 5 | $8.7bn | $4.7bn |
| $2bn | MFN only | 50% | $0.0bn | $9.8bn | 33.1k | −$17.0bn | −$7.1bn | −10 | 5 | $8.2bn | $5.2bn |

At $0.5bn a year no package meets it. The six packages with duties above MFN cannot meet it. Five cost buyers and the climate more than the targets allow. Materials only stays inside those two limits only at $2bn a year, and then cannot also reach the other targets.

#### $2bn a year: the most of each goal

| Asked for | Best tariffs | Security | Stand-alone output | GDP | Jobs | Trade | Buyers | Climate, Mt | States | Federal cost | National cost |
|---|---|---|---|---|---|---|---|---|---|---|---|
| Security | today plus excess-capacity duty | 98% | $0.6bn | $11.8bn | 44.2k | −$14.5bn | −$92.7bn | −148 | 14 | $13.3bn | $41.7bn |
| Competitiveness | today's duties | 34% | $7.0bn | $14.8bn | 47.1k | −$10.4bn | −$76.5bn | −110 | 17 | $23.4bn | $21.5bn |
| GDP | today plus excess-capacity duty | 73% | $5.1bn | $15.3bn | 50.4k | −$9.6bn | −$92.7bn | −134 | 19 | $23.0bn | $28.8bn |
| Jobs | today plus excess-capacity duty | 89% | $3.3bn | $14.0bn | 51.0k | −$10.9bn | −$92.7bn | −134 | 16 | $23.1bn | $34.2bn |
| Trade balance | today plus excess-capacity duty | 73% | $5.2bn | $15.3bn | 50.6k | −$9.5bn | −$92.7bn | −134 | 19 | $23.2bn | $30.6bn |
| Affordability | no duties | 10% | $0.0bn | $9.3bn | 30.7k | −$18.2bn | $13.8bn | 13 | 0 | $14.2bn | $3.1bn |
| Climate | no duties | 10% | $0.4bn | $9.6bn | 31.7k | −$17.6bn | $13.2bn | 28 | 1 | $14.3bn | $3.1bn |
| States | cells only | 11% | $1.6bn | $10.8bn | 35.3k | −$14.9bn | −$63.5bn | −95 | 20 | $14.0bn | $7.0bn |
| **Balanced** | MFN only | 61% | $4.1bn | $12.7bn | 41.4k | −$13.8bn | −$7.1bn | −3 | 13 | $22.4bn | $11.5bn |

Among the eight packages, the choice of tariffs is proven for every goal and for the balances by budget. It is not checked for the target set.

### What the corrected battery model changed

The first version (28 December) used the battery model before it was corrected. Allied supply is now worth less in a cutoff, and the limit on supported US LFP cathode plants is gone ([ALLIED_SUPPLY_CORRECTED.md](ALLIED_SUPPLY_CORRECTED.md)).

| Result | First version | Now |
|---|---|---|
| Safe cells, today's duties and no new money | 27% | 12% |
| Safe cells, climate package (`change`) | 24% | 10% |
| Most safe cells (`change`) | 70% | 68% |
| Safe cells, menu balance at $1bn | 57% | 46% |
| Climate with half of cells safe (`change`) | −78 Mt | −80 Mt |
| Most GDP (`net`) | $14.7bn | $15.2bn |
| Most stand-alone output (`net`) | $6.0bn | $7.4bn |

- **Unchanged:** the best packages for climate and affordability, and what they do for buyers and the climate.
- **Security starts lower and costs more to raise,** because Korean LFP cathode depends on Chinese iron phosphate, and only 90% of allied goods are now assumed to arrive.
- **GDP and output can go higher,** because more US cathode plants are allowed. The first version could support at most 12.

## How to read these numbers

- **Surplus earns nothing.** US output beyond US use has no modelled buyer, so it adds nothing to competitiveness, GDP, jobs, trade or climate, and a plant with no buyer does not count for a state. `export_share_of_use` in `goals.yml` relaxes this. US output that is already surplus before new policy (lithium) is taken as sold.
- **Everything is measured in 2035.** A plant that opens later adds nothing except to `states`. [ECONOMIC_IMPACT.md](ECONOMIC_IMPACT.md) reports plants at maturity, so its figures are not comparable line by line.
- **Equal progress depends on the tariff range.** Today-to-best is measured across all packages. Moving away from today's duties supplies most of the possible gain on affordability and climate, so the balanced answer is largely a tariff answer. `balanced_inside` shows what money alone can do.
- **`least_room`** in the files is about the squeeze rule, not the budget: the smallest gap at any US stage between what duties add to its price and to its input costs.
- **`proven`** means no other tariff package could have won even with more computing time. `gap` is how far the solver was from finishing. `cheapest` is false when the last, cost-cutting step ran out of time, so the portfolio may cost more than it needs to.

## Limits

- Subsidies to producers are assumed not to lower battery prices. Only tariffs and buyer credits move affordability.
- Buyers are assumed to keep the whole credit. The demand response uses the same price sensitivities as the tariff work.
- Affordability covers batteries in cars and storage. It leaves out electricity bills and price spikes in a cutoff.
- GDP and jobs are gross: they do not subtract workers and capital drawn from elsewhere. GDP from assembling extra EVs is left out, because those cars replace petrol cars that are also assembled.
- US output is assumed to replace Chinese imports first, then allied ones.
- Target solves minimise cost before changes in duty revenue and in the price paid to allied suppliers. Both are added before tariff packages are compared, so `proven` is left blank for them.
- Under `net` and `change`, the budget also counts the 45X production credits a package adds: for plants the market builds behind duties, and for today's nickel-cell plants whose output follows demand.
- National cost counts each dollar of duty revenue as saving 20 cents of the harm done by other taxes, as elsewhere in the model. That is why a few packages show a small negative cost, such as `cells_only` with no new money and the climate package under `change`.
- The state count uses today's plant locations to say where new plants could go. It is an upper view of reach, not a siting forecast.
- Battery chain only. Magnets, grid and nuclear are not in this layer.

## Files

| Path | Contents |
|---|---|
| `R/goals/pm_goals.R` | Goals, credits, solves and reports (no file access) |
| `R/goals/pm_goal_setup.R`, `pm_goal_search.R` | Builds each package; the squeeze rule; the faster solver used by the search |
| `config/portfolio/pilot_us/goals.yml` | Credit levels, budgets, thresholds, targets, goals balanced |
| `scripts/100_portfolio_goals.R` | Runs every goal, tariff package and budget (about 35 minutes with 10 workers; much slower if the screen turns off) |
| `scripts/101_portfolio_ideal_package.R` | Searches tariffs and spending together (5–6 hours with 10 workers; resumes if stopped) |
| `outputs/portfolio/pilot_us/battery_chain/goals/ideal_packages.csv` | The ideal package for each question and basis, with every goal reported |
| `…/ideal_portfolios.csv`, `ideal_search.csv` | What each ideal package buys; every combination tried |
| `outputs/portfolio/pilot_us/battery_chain/goals/goal_best.csv` | Best tariff package for each question, with every goal reported |
| `…/goal_runs.csv` | Every solve, including the packages that lost |
| `…/goal_ranges.csv`, `goal_portfolios.csv`, `credit_options.csv` | Today and best per goal; what each portfolio buys; cost and effect of each credit |
| `tests/testthat/test-portfolio-goals.R` | Checks against the tariff code, the engine and hand calculations |
