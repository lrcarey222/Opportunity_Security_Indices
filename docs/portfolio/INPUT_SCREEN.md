# Which missing battery inputs would limit US cells?

2026-12-28. **This is a screen, not a costed result. It changes no published figure.** The inputs were added as requirements with no funding options, on a copy of the dataset held in memory.

## Answer

The model follows lithium, cathode, precursor and graphite. It leaves out electrolyte, foils, separator and the smaller chemicals. When those are required too, the portfolio that buys "80% of cells" covers **about 45%** at central values (170 GWh instead of 304). The range is very wide: 3% if every input is at its bad value, 72% if every input is at its good value.

**Four inputs limit cells at central values.** In order of how tight they are in the 80% portfolio:

1. **LiPF6, the salt in electrolyte.** Trusted supply is about half of what is needed.
2. **Separator film.** Supply is about 61% of need.
3. **Iron phosphate for LFP cathode.** Mostly through Korean cathode makers, not US plants. This one is partly a fault in the stored model (see "Iron phosphate").
4. **Copper foil.** Supply is about 84% of need. With 6 micron foil it stops being a limit.

**The order is not firm.** The ranges overlap, and one changed assumption can swap the first two (see "Single changes"). At central values all four must be fixed to get back to 80%. Fixing any one alone helps by 5 points at most.

**Five inputs do not limit cells at central values:** electrolyte mixing, aluminium foil, and nickel, cobalt and manganese sulphate. Each does in its bad case.

![Coverage by input](../../outputs/portfolio/pilot_us/battery_chain/input_screen/input_coverage.png)

## Results

Year 2035, one-year cutoff of Chinese supply (`ADV_CUTOFF`), stored purchases held fixed. "Coverage" is the share of demand met for the worse-covered of the two cell types. Trusted inputs are shared between NMC and LFP cells to lift the lower one as far as possible. Each input is tested on its own, against 80% with nothing added.

| Input | Coverage: central (bad to good) | Limits cells centrally? | Trusted supply / need at 80% | Gap at 80% | Gap at 50% |
|---|---|---|---|---|---|
| LiPF6 salt | **43%** (9% to 80%) | Yes | 17 / 33 kt | 16 kt, 48% of need | 3.7 kt, 18% |
| Separator film | **50%** (14% to 80%) | Yes | 1,861 / 3,073 million m2 | 1,212, 39% | 78, 4% |
| Iron phosphate | **57%** (3% to 72%) | Yes, LFP cells only | 3.2 / 88 kt | 85 kt, 96% | 85 kt, 96% |
| Copper foil | **68%** (27% to 80%) | Yes, narrowly | 89 / 106 kt | 17 kt, 16% | none |
| Electrolyte (mixing) | 80% (37% to 80%) | No; 13% spare | 285 / 252 kt | none (bad case 188 kt) | none |
| Aluminium foil | 80% (34% to 80%) | No; 50% spare | 84 / 56 kt | none (bad case 46 kt) | none |
| Nickel sulphate | 80% (73% to 80%) | No; 35% spare | 15.8 / 11.7 kt nickel | none (bad case 9.1 kt) | none |
| Cobalt sulphate | 80% (75% to 80%) | No | 4.4 / 1.5 kt cobalt | none (bad case 1.5 kt) | none |
| Manganese sulphate | 80% (72% to 80%) | No | 9.7 / 1.4 kt manganese | none (bad case 2.4 kt) | none |
| **All nine** | **45%** (3% to 72%) | | | | |

- "Bad" and "good" are set by effect: bad means low supply, high use per GWh and a high Chinese share among allied makers.
- All nine together (45%) is slightly above LiPF6 alone (43%). When electrolyte is included, the allied electrolyte shipped to the US brings some non-Chinese salt with it.
- The three sulphates matter only for US precursor plants. The 50% portfolio has almost no US precursor, so they cannot limit it.
- "All at bad values" is a boundary, not a forecast. The inputs would have to go wrong together.

![Supply against need](../../outputs/portfolio/pilot_us/battery_chain/input_screen/input_gap.png)

### If all the money goes in

| | No money | Stored 50% portfolio ($3.3bn) | Stored 80% portfolio ($20.0bn) | Unlimited money |
|---|---|---|---|---|
| Stored model, nothing added | 25% | 50% | 80% | 98% |
| All nine, central | 9% | 27% | 45% | 46% |
| All nine, central, allied LFP cathode as in the stored model | 25% | 43% | 45% | not run |
| All nine, good values | 22% | 42% | 72% | 89% |
| All nine, bad values | 1% | 2% | 3% | 3% |

- **At central values, neither 50% nor 80% can be reached with the model's present options, whatever is spent.** LiPF6 alone holds coverage to 44% with unlimited money. Separator alone allows 50% (53% at most) but not 80%. Iron phosphate and copper foil alone each allow about 73%.
- At good values both targets can be reached. At bad values, LiPF6, separator, iron phosphate, either foil or electrolyte alone each rules out 50%.
- With no money, only iron phosphate lowers central coverage: at 25% of cells, supply of everything else is enough.

### Order of the limits

Each step removes one limit, the one whose removal helps most, and tests again (central values).

| Step | 80% portfolio | Coverage | 50% portfolio | Coverage |
|---|---|---|---|---|
| Start | all nine required | 45% | all nine required | 27% |
| 1 | LiPF6 salt | 50% | iron phosphate | 43% |
| 2 | separator film | 57% | LiPF6 salt | 48% |
| 3 | iron phosphate | 68% | separator film | 50% |
| 4 | copper foil | 80% | | |

At bad values all nine have to be fixed to restore 80%.

### If China cuts off the US only

Allied makers keep their Chinese inputs. The portfolio bought for that case covers 56% instead of 80% (range 20% to 80%). Separator sets the limit, then LiPF6 (51% alone), then copper foil (70%). Iron phosphate almost disappears. With unlimited money coverage reaches 64%. Allied supply to the US was not raised for this case, although allies would have more to spare, so these results are probably low.

### Single changes to the central case, 80% portfolio

| Change | That input alone | All nine |
|---|---|---|
| Central | | 45% |
| Chinese hydrogen fluoride also cut: allied salt 5 kt, not 10 | 31% | 33% |
| Allies keep only a quarter of their salt: 19 kt reaches the US | 64% | 50% |
| Orbia's salt plant counted as announced (0.30), not under construction: US salt 3.2 kt, not 7 | 34% | 36% |
| ENTEK's Indiana separator plant never runs | 36% | 36% |
| Separator use 13.5 million m2 per GWh for both cell types, not 9.5 and 11.5 | 40% | 40% |
| No copper foil from Malaysia (5 kt allied) | 15% | 15% |
| 6 micron copper foil | 80% | 45% |
| No US manganese sulphate plant | 80% | 45% |
| Iron phosphate counted for US plants only | 79.8% | 45% |

## What is sourced and what is judged

No input limits cells at central values because supply was assumed to be zero.

| Input | Limits centrally because | Basis |
|---|---|---|
| LiPF6 | One real US project (Orbia, 10 kt) and few plants outside China | **Plants sourced, allied shipments judged.** Orbia is counted at 0.80, the rate for plants under construction, but that rests on one trade report of a December 2026 groundbreaking seen only as a search snippet. The 10 kt from allies is well above actual 2025 flows (under 0.5 kt), so today's evidence points to a tighter limit |
| Separator | ENTEK and Celgard in the US, shrinking output in Korea | **Nameplates sourced; use rates and allied shares to the US judged.** No start of production was found at ENTEK. Film per GWh may be too low: the federal assessment of ENTEK says 1,400 million m2 serves about 1.4 million EVs, or 13 to 14 m2 per kWh at 70 to 75 kWh each |
| Iron phosphate | China makes over 90% of the world's precursor | **China's dominance sourced; the 70% share for Korean makers judged.** Trusted supply is a placeholder for two plants that are not built |
| Copper foil | US cells grow faster than allied foil plants | **Allied plants sourced; what they can spare is judged.** It is not a loss of Chinese imports, which were under 1% of US plain copper foil imports in 2025. No live US plant was found |

In the bad case, zero supply **is** assumed in one place: iron phosphate (no US or allied supply, and funded US plants assumed to use it). Its 3% is a labelled worst case, not a finding. The bad cases for copper foil and the three sulphates also set US output to zero, but keep some allied supply.

The manganese figure hides an all-or-nothing outcome. The central 6.3 kt of US supply is the average of two plants at 20% each; most likely neither is built. The 80% portfolio still holds without them, on allied supply alone.

## Iron phosphate

> **Corrected in the model on 28 December 2026** ([ALLIED_SUPPLY_CORRECTED.md](ALLIED_SUPPLY_CORRECTED.md)). The central dataset no longer lets US lithium restore this cathode, and the 90% delivery rate now reaches purchases. The numbers in this document were made before that and need a rerun. The script now replaces the model's iron loss with its own instead of adding to it.

**In the stored model, US lithium restores all allied LFP cathode.** Allied makers there lose 60% of their inputs in a cutoff, a figure meant to cover both Chinese lithium and Chinese iron phosphate. But it is attached to the lithium link, and the model lets the US ship spare lithium to make good the loss. So all 145 kt of allied LFP cathode in the 80% portfolio counts as trusted. With no money, 100 of the 110.5 kt does.

Lithium cannot replace iron phosphate. If Korean makers buy 70% of theirs from China, about 100 kt of that cathode, or 47 GWh of LFP cells, is lost. This accounts for nearly all the iron phosphate result. US plants lose about 1 kt of cathode, because the funded design uses iron powder.

**This is a question about the stored model, not only about a missing input.** It should be settled first: it needs no new funding option, and it lowers coverage even at good values.

How it was modelled:

- The model's links allow one intensity per material. US pipeline plants, funded US plants and Korean makers use very different amounts. The script therefore adds its own rows for this input (`pis_add_split_link`), and reset the lithium share from 0.60 to 0.40 so that iron phosphate is not counted twice. The 0.40 was a hydroxide figure and the wrong one; a rerun uses 0.15 (`research/lfp_partner_iron.md`).
- The checked single average (0.014 per tonne of US cathode) was run for comparison and gives 62% instead of 57%. It overstates the loss at US plants and lets a little US iron phosphate restore a lot of Korean cathode.
- That average also divides by 253.5 kt of US cathode. The model's nine funded plants deliver 21.6 kt each, not 27, so US output is 204.9 kt.

## What this means for "80% of cells for $20.0bn"

- **Do not quote it without its scope.** The claim holds for the seven stages in the model. Suggested wording: *"$20.0bn would secure the lithium, cathode, precursor, graphite and cell capacity for 80% of US demand in 2035. It does not cover electrolyte salt, separator film, copper foil or iron phosphate, which at central estimates would hold output to about 45%, with a very wide range."*
- **$20.0bn is not the full price of 80%.** The missing inputs would add cost. This screen does not say how much.
- **The money still buys something.** Coverage rises from 9% with no money to 45%, or from 25% with allied LFP cathode as in the stored model. But the gain beyond the 50% portfolio depends on also fixing salt and separator. With allied LFP cathode as in the stored model, going from $3.3bn to $20.0bn moves coverage only from 43% to 45%.
- **The 50% result is closer to holding.** Its gaps are small for salt (3.7 kt) and separator (4%). Iron phosphate is the exception.

## Limits

- **Need is lower here than in the research notes.** The notes multiply 80% of all demand by use per GWh. The screen leaves out cells the US buys from allies, which bring their own inputs.
- **Expected values, not plants.** Supply is capacity times a probability. Real outcomes are lumpy: ENTEK runs or it does not.
- **Allied supply to the US is judgement for every input.** It is the weakest number for most of them.
- **No response.** No stockpiles, new plants, thinner foil or substitutes are allowed, and purchases are held fixed in the main test. Some inputs would be cheap to stockpile: a year of manganese sulphate at full demand costs about $16m. A salt stockpile also looks workable if kept sealed and dry; its shelf life is judged, not sourced.
- **Not covered:** mining, equipment, solvents and additives, separator coating powder, binders, cell cases. Chinese hydrogen fluoride appears only as a sensitivity. Manganese inside allied cathode is not modelled anywhere.
- **Partner cells.** China's share of electrolyte at allied cell makers (0.79) is above graphite (0.75) by less than its error. It affects only the few allied cells the US buys, unless the US ships them trusted electrolyte.
- **Sharing rule.** Lifting the lower cell type first gives 45% for both. Serving NMC first would give 80% NMC and less LFP, and more GWh in total (199 instead of 170), because NMC cells use less of each input.
- **A point to check in the stored dataset.** The rule that Korea delivers 90% of contracted output in a crisis is written for `partner:KOR`. Korean offtake has the delivery type `sourcing`, so the rule did not reach it. Corrected on 28 December 2026.

## Before adding funding options

1. **Settle iron phosphate in allied LFP cathode:** L&F's and POSCO Future M's precursor contracts, and the process routes at Mitra Chem, Wildcat and the South Carolina plant.
2. **LiPF6:** Orbia's start date and customers; what Korean and Japanese makers would really ship to the US; dependence on Chinese hydrogen fluoride; shelf life and cost of a stockpile; LiFSI tonnage at Chunbo.
3. **Separator:** whether ENTEK has started, film use per GWh at a US LFP plant, and contracts between allied film makers and US cell plants.
4. **Copper foil:** foil thickness at US LFP plants, and what the Malaysian plants can commit to the US.
5. **Then cost data:** plant cost, operating cost and the price gap with China, for salt and separator first.

## Files and method

| | Path |
|---|---|
| Parameters, with tags and sources | `config/portfolio/pilot_us/input_screen.yml` |
| Functions | `R/portfolio_screen/` |
| Script | `scripts/102_screen_battery_inputs.R` (`--part=check`, `fixed`, `reach` or `charts`) |
| Results | `outputs/portfolio/pilot_us/battery_chain/input_screen/` |
| Research notes and plant lists | `outputs/portfolio/pilot_us/battery_chain/research/input_*` |
| Tests | `tests/testthat/test-portfolio-input-screen.R` |

- **Check first.** With nothing added, the engine gives back the stored results: 25.2% with no money, $3.3bn for 50% and $20.0bn for 80% (`reproduction.csv`).
- **Fixed purchases** are linear programmes with exact answers. The 35 unlimited-money runs search all plans; none hit the 300-second limit.
- **The target stays on the two cell types.** New stages carry a 2035 need on the same basis as the scenario but are never the thing being maximised.
- **LiPF6 acts through US electrolyte plants.** Tested alone, mixing capacity is assumed ample.
- **Overlaps.** The high Chinese share for nickel sulphate repeats the Indonesian nickel already in the precursor factor, so the bad case keeps the central share.
