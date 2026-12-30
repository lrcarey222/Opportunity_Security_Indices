# Which missing battery inputs would limit US cells?

First run 28 December 2026; rerun 29 December on the corrected model ([ALLIED_SUPPLY_CORRECTED.md](ALLIED_SUPPLY_CORRECTED.md)). **This is a screen, not a costed result. It changes no published figure.** The inputs were added as requirements with no funding options, on a copy of the dataset held in memory.

## Answer

The model follows lithium, cathode, precursor and graphite. It leaves out electrolyte, foils, separator and the smaller chemicals. When those are required too, the $24.5bn portfolio that buys "80% of cells" covers **about 42%** at central values (158 GWh instead of 304). The range is very wide: 3% if every input is at its bad value, the full 80% if every input is at its good value.

**Four inputs limit cells clearly at central values.** In order of how tight they are in the 80% portfolio:

1. **LiPF6, the salt in electrolyte.** Trusted supply is half of what is needed.
2. **Separator film.** Supply is 57% of need.
3. **Copper foil.** Supply is 73% of need. With 6 micron foil it stops being a limit.
4. **Nickel sulphate, for US precursor plants.** Supply is 64% of need. It limits NMC cells only. It is new on this list: the corrected plan makes more precursor in the US, so it needs twice as much nickel.

**The order is not firm.** The ranges overlap, and one changed assumption can swap the first two (see "Single changes"). All four must be fixed to get back to 80% (79.8%, to be exact). Fixing any one alone helps by about 5 points at most.

**Iron phosphate has moved into the model.** The model now takes the loss at Korean cathode makers itself. What is left for the screen is US cathode plants, and there the result rests on one assumption: that the 14 funded plants use iron powder. If they do, the shortfall is 0.3 kt. If 35% of them use iron phosphate instead, coverage falls to 56% on that input alone (see "Iron phosphate").

**Four inputs do not limit the 80% portfolio at central values:** electrolyte mixing, aluminium foil, and cobalt and manganese sulphate. Each does in its bad case.

**The extra money buys little without salt and separator.** With all nine inputs required, the $6.7bn portfolio covers 41% and the $24.5bn portfolio 42%.

![Coverage by input](../../outputs/portfolio/pilot_us/battery_chain/input_screen/input_coverage.png)

## Results

Year 2035, one-year cutoff of Chinese supply (`ADV_CUTOFF`), stored purchases held fixed. "Coverage" is the share of demand met for the worse-covered of the two cell types. Trusted inputs are shared between NMC and LFP cells to lift the lower one as far as possible. Each input is tested on its own, against 80% with nothing added.

| Input | Coverage: central (bad to good) | Limits cells centrally? | Trusted supply / need at 80% | Gap at 80% | Gap at 50% |
|---|---|---|---|---|---|
| LiPF6 salt | **42%** (8% to 80%) | Yes | 16 / 32 kt | 16 kt, 50% of need | 3.8 kt, 19% |
| Separator film | **47%** (13% to 80%) | Yes | 1,769 / 3,109 million m2 | 1,340, 43% | 177, 9% |
| Copper foil | **60%** (24% to 80%) | Yes | 81 / 110 kt | 29 kt, 27% | none |
| Nickel sulphate | **73%** (64% to 80%) | Yes, NMC cells only | 14.6 / 22.9 kt nickel | 8.4 kt, 36% | none |
| Iron phosphate, US plants | **79.8%** (3% to 80%) | Barely, LFP cells only | 3.1 / 3.4 kt | 0.3 kt, 8% | none |
| Electrolyte (mixing) | 80% (37% to 80%) | No; 11% spare | 282 / 254 kt | none (bad case 190 kt) | none |
| Aluminium foil | 80% (32% to 80%) | No; 38% spare | 79 / 57 kt | none (bad case 49 kt) | none |
| Cobalt sulphate | 80% (66% to 80%) | No | 4.1 / 2.9 kt cobalt | none (bad case 4.4 kt) | none |
| Manganese sulphate | 80% (63% to 80%) | No | 9.4 / 2.7 kt manganese | none (bad case 5.0 kt) | none |
| **All nine** | **42%** (3% to 80%) | | | | |

- "Bad" and "good" are set by effect: bad means low supply, high use per GWh and a high Chinese share among allied makers.
- **Trusted supply is what arrives.** Allied shipments count at 90%, the delivery rate the model uses for all allied supply.
- All nine together (41.6%) is just below LiPF6 alone (41.9%). Salt sets the limit; the other eight take off almost nothing more.
- The three sulphates matter only for US precursor plants. The 50% portfolio needs no US precursor, so they cannot limit it.
- "All at bad values" is a boundary, not a forecast. The inputs would have to go wrong together.

![Supply against need](../../outputs/portfolio/pilot_us/battery_chain/input_screen/input_gap.png)

### If all the money goes in

| | No money | Stored 50% portfolio ($6.7bn) | Stored 80% portfolio ($24.5bn) | Unlimited money |
|---|---|---|---|---|
| Model, nothing added | 11% | 50% | 80% | 98% |
| All nine, central | 10% | 41% | 42% | 43% |
| All nine, good values | 11% | 50% | 80% | 98% |
| All nine, bad values | 2% | 3% | 3% | 4% |

- **At central values, neither 50% nor 80% can be reached with the model's present options, whatever is spent.** LiPF6 alone holds coverage to 44% with unlimited money. Separator alone allows 50.3%, but not 80%. Copper foil alone allows 66%. Nickel sulphate alone allows 81%, so more money can get round it.
- At good values both targets can be reached. At bad values, LiPF6, separator, iron phosphate, either foil or electrolyte alone each rules out 50%.
- With no money the inputs hardly matter centrally: LFP cathode is scarcer than any of them.

### Order of the limits

Each step removes one limit, the one whose removal helps most, and tests again (central values).

| Step | 80% portfolio | Coverage | 50% portfolio | Coverage |
|---|---|---|---|---|
| Start | all nine required | 42% | all nine required | 41% |
| 1 | LiPF6 salt | 47% | LiPF6 salt | 46% |
| 2 | separator film | 60% | separator film | 50% |
| 3 | copper foil | 73% | | |
| 4 | nickel sulphate | 79.8% | | |
| 5 | iron phosphate | 80% | | |

At bad values all nine have to be fixed to restore 80%, and iron phosphate comes first.

### If China cuts off the US only

Allied makers keep their Chinese inputs. The portfolio bought for that case ($18.8bn) covers 53% instead of 80% (range 19% to 80%). Separator sets the limit, then LiPF6 (56% alone), then copper foil (64%). With unlimited money coverage reaches 60%. Allied supply to the US was not raised for this case, although allies would have more to spare, so these results are probably low.

### Single changes to the central case, 80% portfolio

| Change | That input alone | All nine |
|---|---|---|
| Central | | 42% |
| Chinese hydrogen fluoride also cut: allied salt 5 kt, not 10 | 31% | 31% |
| Allies keep only a quarter of their salt: 19 kt for the US | 61% | 47% |
| Orbia's salt plant counted as announced (0.30), not under construction: US salt 3.2 kt, not 7 | 33% | 33% |
| ENTEK's Indiana separator plant never runs | 32% | 32% |
| Separator use 13.5 million m2 per GWh for both cell types, not 9.5 and 11.5 | 37% | 37% |
| No copper foil from Malaysia (5 kt allied) | 12% | 12% |
| 6 micron copper foil | 80% | 42% |
| No US manganese sulphate plant | 80% | 42% |
| 35% of funded US cathode plants use iron phosphate | 56% | 42% |
| 70% of funded US cathode plants use iron phosphate | 32% | 32% |

Allied tonnages in this table are before the 90% delivery rate.

## What changed since 28 December

Coverage of the 80% portfolio, central (bad to good):

| Input | 28 December | Now |
|---|---|---|
| Nothing added | 80% for $20.0bn | 80% for $24.5bn |
| LiPF6 salt | 43% (9% to 80%) | **42%** (8% to 80%) |
| Separator film | 50% (14% to 80%) | **47%** (13% to 80%) |
| Copper foil | 68% (27% to 80%) | **60%** (24% to 80%) |
| Nickel sulphate | 80% (73% to 80%) | **73%** (64% to 80%) |
| Iron phosphate | 57% (3% to 72%) | **79.8%** (3% to 80%) |
| Electrolyte (mixing) | 80% (37% to 80%) | 80% (37% to 80%) |
| Aluminium foil | 80% (34% to 80%) | 80% (32% to 80%) |
| Cobalt sulphate | 80% (75% to 80%) | 80% (66% to 80%) |
| Manganese sulphate | 80% (72% to 80%) | 80% (63% to 80%) |
| **All nine** | 45% (3% to 72%) | **42%** (3% to 80%) |
| All nine, 50% portfolio | 27% (2% to 42%) | **41%** (3% to 50%) |
| All nine, no money | 9% (1% to 22%) | **10%** (2% to 11%) |
| All nine, unlimited money | 46% (3% to 89%) | **43%** (4% to 98%) |
| All nine, China cuts off the US only | 56% (20% to 80%) | **53%** (19% to 80%) |

- **Iron phosphate dropped out as a central limit,** because the model now counts the Korean loss and pays for US cathode plants instead.
- **The other inputs got tighter.** Allied shipments of them now arrive at 90%, and US cell plants must make more because allied cells also arrive at 90%.
- **The 50% portfolio holds up better** (41%, not 27%). It now builds US cathode instead of buying Korean.
- **The good case now reaches the target.** Before, iron phosphate held it to 72%.

**One fault in the screen was fixed in the rerun.** LiPF6 alone came out lower than all nine together, which is impossible: a longer list of requirements cannot help. The single run left out the electrolyte that allies ship to the US, some of it made without Chinese salt, while the full run counted it. Now both count it. This raised LiPF6 alone from 40% to 42% in the 80% portfolio; the 28 December figure of 43% had the same fault. "All nine" did not change. A second fault affected good values only: a low Chinese share of Korean iron phosphate undid part of the loss the model itself takes. The screen can now only add to that loss. The script stops if a longer list ever gives a better result.

## What is sourced and what is judged

No input limits cells at central values because supply was assumed to be zero.

| Input | Limits centrally because | Basis |
|---|---|---|
| LiPF6 | One real US project (Orbia, 10 kt) and few plants outside China | **Plants sourced, allied shipments judged.** Orbia is counted at 0.80, the rate for plants under construction, but that rests on one trade report of a December 2026 groundbreaking seen only as a search snippet. The 10 kt from allies is well above actual 2025 flows (under 0.5 kt), so today's evidence points to a tighter limit |
| Separator | ENTEK and Celgard in the US, shrinking output in Korea | **Nameplates sourced; use rates and allied shares to the US judged.** No start of production was found at ENTEK. Film per GWh may be too low: the federal assessment of ENTEK says 1,400 million m2 serves about 1.4 million EVs, or 13 to 14 m2 per kWh at 70 to 75 kWh each |
| Copper foil | US cells grow faster than allied foil plants | **Allied plants sourced; what they can spare is judged.** It is not a loss of Chinese imports, which were under 1% of US plain copper foil imports in 2025. No live US plant was found |
| Nickel sulphate | The plan builds US precursor plants, and few trusted plants sell nickel sulphate | **Judged on weak or uncommitted projects,** both US and allied |
| Iron phosphate at US plants | It does not, if funded plants use iron powder | **The iron powder design is sourced (DOE EA-2229); that all 14 plants copy it is an assumption.** Trusted supply is a placeholder for two plants that are not built |

In the bad case, zero supply **is** assumed in one place: iron phosphate (no US or allied supply, and funded US plants assumed to use it). Its 3% is a labelled worst case, not a finding. The bad cases for copper foil and the three sulphates also set US output to zero, but keep some allied supply.

The manganese figure hides an all-or-nothing outcome. The central 6.3 kt of US supply is the average of two plants at 20% each; most likely neither is built. The 80% portfolio still holds without them, on allied supply alone.

## Iron phosphate

**The fault reported here on 28 December is fixed.** The model let US lithium make good the iron that Korean LFP cathode makers buy from China. It now takes a 60% loss off their output, on top of the 90% delivery rate, so 36% of it survives a cutoff. The same change put the 90% on purchases, which this document had also questioned.

**So the screen no longer tests Korean makers at central values.** It uses the model's own 60% and adds nothing. In the bad case (90%) it adds only the part beyond 60%.

**What is left is the supply for US cathode plants, which the model does not check.**

- **The three pipeline plants** (10.5 kt of expected cathode) have not published how they make it. If 35% of output uses iron phosphate, they need 3.6 kt at full output. Trusted supply is 3.1 kt, from two plants that are not built.
- **The 14 funded plants** (302 kt of expected cathode) are assumed to copy the ICL design, which uses iron powder and needs no iron phosphate. Nothing in the model makes them do so.
- **If some of them use iron phosphate,** the plants that do would stop. At 35% of them they would need about 103 kt, against 3.1 kt of supply, and coverage falls to 56% on this input alone. At 70% of them it falls to 32%, and iron phosphate, not salt, then sets the limit for all nine.
- **The bad case is harsher still.** It spreads iron phosphate over every plant and assumes no trusted supply, so all US cathode stops, even plants that would not need it. That gives the 3%.
- **Iron powder and phosphoric acid would need the same check.** This screen does not cover them.

How it is modelled: the model's links allow one intensity per material, but pipeline plants, funded plants and Korean makers use very different amounts. The script therefore adds its own rows for this input (`pis_add_split_link`). A single average (0.0114 per tonne of US cathode: 10.5 kt x 0.34 over 312.9 kt) was run for comparison and gives 71% instead of 79.8%. It overstates the loss, because it lets a small shortage stop plants that use no iron phosphate.

## What this means for "80% of cells for $24.5bn"

- **Do not quote it without its scope.** The claim holds for the seven stages in the model. Suggested wording: *"In the model, $24.5bn is the least federal cost of the lithium, cathode, precursor, graphite and cell capacity for 80% of US demand in 2035. It assumes 14 new US LFP cathode plants get built, about five times the non-Chinese capacity announced so far. It does not cover electrolyte salt, separator film, copper foil or nickel sulphate, which at central estimates would hold output to about 42%, with a very wide range. It also assumes the new US cathode plants run on iron powder, not iron phosphate."*
- **$24.5bn is not the full price of 80%.** The missing inputs would add cost. This screen does not say how much.
- **The first money still buys a lot; the rest waits on salt and separator.** Coverage rises from 10% with no money to 41% for $6.7bn. The next $17.8bn adds less than one point until those two inputs are fixed.
- **The 50% result is closer to holding.** Its only gaps are salt (3.8 kt) and separator (9% of need).

## Limits

- **Need is lower here than in the research notes.** The notes multiply 80% of all demand by use per GWh. The screen leaves out cells the US buys from allies, which bring their own inputs.
- **Expected values, not plants.** Supply is capacity times a probability. Real outcomes are lumpy: ENTEK runs or it does not.
- **Allied supply to the US is judgement for every input.** It is the weakest number for most of them. The 90% delivery rate on top of it is also judgement, and may partly repeat a caution already in the estimate.
- **No response.** No stockpiles, new plants, thinner foil or substitutes are allowed, and purchases are held fixed in the main test. Some inputs would be cheap to stockpile: a year of manganese sulphate at full demand costs about $16m. A salt stockpile also looks workable if kept sealed and dry; its shelf life is judged, not sourced.
- **Not covered:** mining, equipment, solvents and additives, separator coating powder, binders, cell cases, iron powder and phosphoric acid. Chinese hydrogen fluoride appears only as a sensitivity. Manganese inside allied cathode is not modelled anywhere.
- **Partner cells.** China's share of electrolyte at allied cell makers (0.79) is above graphite (0.75) by less than its error. It affects only the few allied cells the US buys, unless the US ships them trusted electrolyte.
- **Sharing rule.** Lifting the lower cell type first gives 42% for both. Serving NMC first would give 73% NMC and less LFP. The most GWh in total is 185 instead of 158, because NMC cells use less of each input.

## Before adding funding options

1. **LiPF6:** Orbia's start date and customers; what Korean and Japanese makers would really ship to the US; dependence on Chinese hydrogen fluoride; shelf life and cost of a stockpile; LiFSI tonnage at Chunbo.
2. **Separator:** whether ENTEK has started, film use per GWh at a US LFP plant, and contracts between allied film makers and US cell plants.
3. **Iron at US cathode plants:** the process routes at Mitra Chem, Wildcat and the South Carolina plant; whether funding could require the iron powder route; trusted supply of iron powder and phosphoric acid.
4. **Copper foil:** foil thickness at US LFP plants, and what the Malaysian plants can commit to the US.
5. **Nickel sulphate:** what Terrafame, Kemco and Vale Becancour could sell to US precursor plants.
6. **Then cost data:** plant cost, operating cost and the price gap with China, for salt and separator first.

## Files and method

| | Path |
|---|---|
| Parameters, with tags and sources | `config/portfolio/pilot_us/input_screen.yml` |
| Functions | `R/portfolio_screen/` |
| Script | `scripts/102_screen_battery_inputs.R` (`--part=check`, `fixed`, `reach` or `charts`) |
| Results | `outputs/portfolio/pilot_us/battery_chain/input_screen/` |
| Research notes and plant lists | `outputs/portfolio/pilot_us/battery_chain/research/input_*` |
| Tests | `tests/testthat/test-portfolio-input-screen.R` |

- **Check first.** With nothing added, the engine gives back the stored results: 10.8% with no money, $6.7bn for 50% and $24.5bn for 80% (`reproduction.csv`).
- **Fixed purchases** are linear programmes with exact answers. The 35 unlimited-money runs search all plans; none hit a time limit.
- **The target stays on the two cell types.** New stages carry a 2035 need on the same basis as the scenario but are never the thing being maximised.
- **LiPF6 acts through US electrolyte plants.** Tested alone, US mixing capacity is assumed ample and allied electrolyte arrives as in the full run.
- **Overlaps.** The high Chinese share for nickel sulphate repeats the Indonesian nickel already in the precursor factor, so the bad case keeps the central share.
