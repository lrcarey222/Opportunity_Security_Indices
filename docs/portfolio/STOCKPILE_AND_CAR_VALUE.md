# Two battery assumptions settled: stockpile resale and the value of a lost car

23 December 2026. Applies on top of [PRECURSOR_COUNTED_ONCE.md](PRECURSOR_COUNTED_ONCE.md). Costs are federal, present value 2027–52.

*Superseded figures, 29 December 2026: the two settled assumptions below still stand, but the portfolio costs in section 1 do not. The [correction to allied supply](ALLIED_SUPPLY_CORRECTED.md) raised 80% of both cell types from $20.0bn to $24.5bn and half of both from $3.3bn to $6.7bn. Section 3 is updated. All current figures: [BATTERY_CHAIN.md](BATTERY_CHAIN.md).*

## 1. A stockpile costs about 71% of its price, not 10%

PAM charged 10% of the purchase price and gave the other 90% back on the day of purchase, with no source. A stockpile is held until it is no longer needed, so any sale comes years later.

- **Rule:** net cost = 1 − resale share × 1.03^−years held (`pm_stockpile_net_share`). Holding costs of 3% a year are charged separately, as before.
- **Years held: 19.** PAM buys in 2033 and holds to the end of its horizon in 2052. Even 90% back would then leave a net cost of 49%. The 19 years are fixed: a few budget, 2030-target and side runs buy as early as 2027, where holding to 2052 would mean 72–76%, not 71%.
- **Resale share: 50%, range 0 to 90%.** This is a judgement. Fastmarkets put spherical graphite at $2,500–2,800 a tonne at the start of 2023; SMM quotes for a similar but not identical product were $1,500–1,600 in 2025. Battery grades also go out of date. By law, money from rotating stock can only buy replacement stock (50 USC 98h(c)).
- **Range of net cost: 49% to 100%.**
- **Not found:** what the National Defense Stockpile has lost or gained on its own sales. The Defense Logistics Agency's accounts could not be opened. GAO reports stockpile market value above cost in 1998 and 1999, but for metals and ores, not battery materials.

*The table and the two paragraphs after it show results as of 23 December. The 10% and 100% cases were not rerun after the correction of 28 December. The last column gives the settled case as rebuilt on 29 December.*

| Portfolio | Stockpile at 10% | Settled, 71% | No resale, 100% | Settled, 29 December |
|---|---|---|---|---|
| 80% of both cell types | $19.57bn | $20.03bn | $20.24bn | **$24.48bn** |
| 70% of vehicle output kept | $2.57bn | $2.77bn | $2.86bn | **$3.72bn** |
| PAM's choice at 5% cutoff odds | $3.07bn | $3.29bn | $3.39bn | **$3.11bn** |
| Half of both cell types | $3.15bn | $3.31bn | $3.38bn | **$6.72bn** |
| Coverage from $500m a year | 54% | 54% | 54% | **42%** |
| 80% of NMC cells (bought no stockpile; now buys 10 kt) | $1.66bn | $1.66bn | not run | **$2.17bn** |

**The plants, purchases and stockpile sizes stay the same across this range**, apart from which of two allied graphite contracts the 80% portfolio signs. Only the cost moves.

The budget runs still charge only the net cost in the year of purchase. The Treasury must find the whole price: about $390m for the 65 kt in the 70% portfolio. With no resale the $500m-a-year case still reaches 54%, buying the stockpile in 2032 instead of 2033.

## 2. A lost electric car costs $19,100 of US value: the figure stays, its basis changes

The old basis was the auto industry's value added divided by US vehicles built, described as an upper bound. A direct build-up from the BEA input-output tables (402 industries, 2017) lands on the same figure:

| US value added in one car, 2017 dollars | Average US car | Electric (no engine or transmission) |
|---|---|---|
| Assembler | $6,240 | $6,240 |
| US vehicle-parts makers | $2,330 | $1,710 |
| All other US suppliers | $8,710 | $7,750 |
| Total | $17,280 | $15,700 |
| **Total in 2025 prices** (new-vehicle CPI, +21.4%) | **$20,970** | **$19,060** |

- **Central $19,100**, now a middle estimate and not the top of a range.
- **Range $10,000 to $21,000.** The low end counts only the assembler and vehicle-parts makers, as if every other supplier found other customers. The high end is the average US car.
- **Not counted:** the battery, and US-made motors and power electronics.
- **It decides one result.** At 5% cutoff odds, protecting vehicle output is worth buying if a lost car costs more than somewhere between $12,000 and $13,000. Below that PAM buys nothing. The settled value is well above the line; the low end of the range is below it. *This line was found on 23 December and has not been searched for again. As a guide, the portfolio PAM now picks breaks even as a whole at about $11,600 a car, down from $13,000.*

## 3. The 5% cutoff odds remain a judgement

No evidence can settle this one, so quote break-even odds next to any result that uses it. As rebuilt on 29 December they are 3.0–5.1% for PAM's own choice and 3.4–5.7% for the 70% portfolio. (On 23 December they were 3.4–5.7% and 3.3–5.5%.) **5% still falls inside both ranges, so whether protecting car output pays is still a close call.** It is a little easier to justify for PAM's own choice, because more car output is now at risk with no new policy ($17.2bn, not $15.1bn) and the same five precursor plants protect more of it.

## Checks

- `--case=stockpile_undiscounted` rebuilt the dataset from before this change exactly, file for file; since the [correction of 28 December](ALLIED_SUPPLY_CORRECTED.md) use `--case=stockpile_undiscounted,before_2026_12_28`. `--case=before_2026_12_23` does the same for the dataset before the precursor fix.
- In the new dataset only the two stockpile rows differ.
- A hand calculation of the 65 kt stockpile gives $468m against PAM's $458m; PAM starts holding costs slightly later.

## What was rebuilt

On 23 December everything that uses the battery dataset was rebuilt on the settled values. It was rebuilt again on 29 December for the allied-supply correction, except the uncertainty draws and the NEIS battery page, which are still to follow: <!-- PENDING: uncertainty --> <!-- PENDING: neis -->

- the battery memo and the NEIS battery page, whose low car value is now $10,000;
- the uncertainty, tariff, 3-year, slip, export and net-zero cases ([BATTERY_CHAIN.md](BATTERY_CHAIN.md));
- the GDP, jobs, trade and interest-rate results ([ECONOMIC_IMPACT.md](ECONOMIC_IMPACT.md));
- the political profile ([POLITICAL_PROFILE.md](POLITICAL_PROFILE.md)).

**Not changed:** the magnet model has the same fault (`magnet_plants.yml`, which charges 15%).
