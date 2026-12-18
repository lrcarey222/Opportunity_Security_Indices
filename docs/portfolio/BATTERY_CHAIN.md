# US battery supply-chain policy portfolio: linked chain (v2, 2026-12-12)

**PROVISIONAL.** This is the second version of the battery-chain test. It replaces the first version (four independent stages, same day). Three things change:

1. **The stages are linked.** Cells count as trusted only as far as trusted cathode and graphite feed them. Cathode counts only as far as trusted precursor and lithium feed it.
2. **Cathode is split into NMC and LFP**, with an NMC precursor (pCAM) stage.
3. **Baselines and policy options are built from data.** Baselines come from a plant-by-plant pipeline. Policy options follow current law (P.L. 119-21).

| | Path |
|---|---|
| Inputs and judgements (`[S]` sourced, `[D]` derived, `[J]` judgement) | `config/portfolio/pilot_us/battery_chain.yml` |
| Research notes behind the inputs, each with an adversarial verification section | `outputs/portfolio/pilot_us/battery_chain/research/` (`china_content`, `pcam_lfp`, `pipeline`, `naatbatt`, `lithium_ownership`, `current_law`) |
| Dataset builder | `scripts/61_build_portfolio_battery_chain.R` (`--disruption-years=1\|3`, `--pipeline=central\|slip`, `--links=on\|off`, `--demand=`) |
| Scenario template (script 61 writes `config/portfolio/scenarios_<dataset>.yml` from it) | `config/portfolio/pilot_us/battery_chain_scenarios.yml` |
| Outputs (`stage_coverage.csv` gives trusted supply by stage) | `outputs/portfolio/pilot_battery_chain*` |

## How the chain is built

### Demand: two segments × chemistry × BatPaC intensities

US cell demand splits into **EV** and **stationary storage**.

| Segment | 2030 | 2035 | LFP share (2030 / 2035) |
|---|---|---|---|
| EV | 220 GWh | 270 GWh | 20% / 30% `[J]` |
| Storage | 120 GWh | 140 GWh | 95% `[S/J]` |
| **Total** | 340 GWh | 410 GWh | |

The total equals the IEA GEVO 2026 stated-policies US cell output. The IEA path appears to include storage, but this is inferred rather than stated.

| Stage | Intensity | 2030 demand | 2035 demand |
|---|---|---|---|
| NMC/NCA cells | — | 182 GWh | 196 GWh |
| LFP cells | — | 158 GWh | 214 GWh |
| NMC cathode (CAM) | 1,408 t/GWh | 256 kt | 276 kt |
| LFP cathode | 2,148 t/GWh | 339 kt | 460 kt |
| NMC precursor (pCAM) | 0.969 t per t NMC CAM | 72 kt (needs of US cathode plants only) | 94 kt |
| Lithium chemicals | 0.389 t LCE per t NMC CAM; 0.236 per t LFP CAM | 180 kt LCE | 216 kt |
| Anode graphite | 907 t/GWh (NMC); 1,028 t/GWh (LFP) | 328 kt | 398 kt |

### Chain links (`chain_links.csv`)

- **Links:**
  - NMC cells ← NMC CAM + graphite.
  - LFP cells ← LFP CAM + graphite.
  - NMC CAM ← pCAM + lithium.
  - LFP CAM ← lithium.
- **How a China cutoff is treated:**
  - **Domestic output** counts only up to what the trusted supply of each input can feed (a material balance).
  - **Partner output** keeps only the share of its inputs that does not come from China. It uses min-over-inputs: Leontief, with inputs fungible within a country.
  - **US backfill:** the US can ship trusted input to partners to restore their output.
- **China share of partner inputs** (`research/china_content.md`, from a Comtrade re-pull plus a checker's corrections) gives these survival rates:

| Partner product | 1-year cutoff | 3-year cutoff | Binding input |
|---|---|---|---|
| Partner NMC cathode | 0.55 | 0.80 | LiOH in Japan, pCAM in Korea |
| Partner cells | 0.25 | 0.50 | graphite: China supplies 87% of Korea's graphite and 74% of Japan's |
| Partner LFP cathode | 0.40 | 0.65 | Chinese lithium and FePO4 `[J]` |
| Partner pCAM | 0.80 | 0.90 | Chinese-owned Indonesian nickel `[J]` |

- **Two disruptions:**
  - `ADV_CUTOFF`: the cutoff reaches partners' Chinese inputs. This is the main case; China controlled precursors, graphite anode and cells in October 2025 (Decision 58, suspended to January 2027).
  - `ADV_US_ONLY`: China cuts off the US only, and partners keep their inputs.

### Baselines: expected trusted output from the US plant pipeline

Source: `research/pipeline.md`. Completion probabilities are 0.80 for plants under construction, 0.30 announced and 0.20 paused `[J]`. Chinese-owned plants count 0 and Chinese-licensed plants 0.5.

Updated 2026-12-13 after a cross-check against the NAATBatt/NLR facility database (September 2026). NAATBatt flagged conflicts and missing plants, and each change was then confirmed against primary sources: 45 edits, of which 18 are new plants. See `research/naatbatt.md` and `scripts/62_naatbatt_crosscheck.R`. Previous values are in brackets.

| Stage | Domestic 2030 → 2035 | Partner (2030 → 2035) | "Slip" case, domestic |
|---|---|---|---|
| Lithium | 80 → 123 kt LCE (76 → 101) | 16 kt (Chile/Argentina, trusted owners) | 28 → 60 |
| pCAM | 0 → 1 kt (7.6 → 8.1; Ascend Apex 1 sold in bankruptcy) | 85 → 110 kt | 0 → 0 |
| NMC CAM | 74 → 96 kt (75 → 97) | 140 → 170 kt | 38 → 50 |
| LFP CAM | 8.8 → 10.5 kt (4.6 → 4.9) | 65 → 100 kt | 0 → 2.5 |
| Graphite | 30 → 45 kt (28 → 42) | 74 kt | 5 → 15 |
| NMC cells | 90% of demand (pipeline output, 224 GWh in 2030, exceeds NMC demand) | 5% | 65% |
| LFP cells | 93 → 102 GWh (81 → 89; StarPlus Kokomo and Samsung SDI New Carlisle converted to LFP for storage) | 5 GWh | 62 → 74 |

The 2031–35 additions are committed capacity at zero additional cost. They are forced on, and online from 2031.

### Policy options under current law (`research/current_law.md`)

- **45X (P.L. 119-21):**
  - Cells ($35/kWh) and electrode active materials (10% of costs): full rate to 2029, 75/50/25% in 2030–32, nothing from 2033.
  - Lithium chemicals: 10% to 2030, nothing from 2034.
  - Modelled as about 3.5 and 4.5 full-year equivalents. Tax cost now runs only for those years, not for the 15-year CfD period; this is an engine fix (`tax_years`).
- **Materials CfDs and offtake are existing DoD authority:** Industrial Base Fund critical minerals ($5bn) and DPA Title III, with OSC loans ($1.5bn credit subsidy).
- **Cell CfDs and allied JVs need new authority.**
- **Stockpiles:** National Defense Stockpile Transaction Fund ($2bn to FY2029).
- **Existing-authorities budget (central):** $671m (FY27), $463m (FY28), $438m (FY29), then about $100m/yr. 45X is kept off this budget because it is an uncapped entitlement.
- **Options:**

| Stage | Options |
|---|---|
| Lithium | DLE plant CfD; allied offtake, 30 kt at +$1,000/t then 15 kt at +$3,000/t (`research/lithium_ownership.md`: the trusted surplus is 69 kt in 2030 and 44 kt in 2035 once Chinese-controlled Argentine projects and existing contracts are removed); stockpile |
| pCAM | 30 kt US plant CfD ($480m; strike $15.7k vs $13k/t); Korean/Japanese offtake |
| NMC CAM | Ultium-scale CfD; Korean offtake; co-funded Korean plant |
| LFP CAM | ICL-scale plant CfD ($494m, EA-2229; strike $11.7k vs $8k/t); Korean offtake |
| Graphite | From the graphite pilot (learning, data-based allied access) |
| Cells | 10 GWh LFP plant CfD (strike $64.7 vs $50/kWh); Korean/Japanese NMC and LFP cell offtake |

## Results: minimum additional federal cost (PV, $bn)

A cell floor is now a floor on the whole chain behind the cells. These are the results after the NAATBatt pipeline update of 2026-12-13. Earlier values (2fcdeaf5) are in brackets where they changed materially.

| Floor | 1-year cutoff | 3-year cutoff |
|---|---|---|
| Cells 50% by 2030 | 4.1 | 4.4 |
| Cells 80% by 2030 | infeasible (LFP 14% short) | infeasible (LFP 9% short) |
| Cells 50% by 2035 | **2.8** (3.7) | **3.9** (4.7) |
| Cells 80% by 2035 | **14.8** (16.2) | **17.3** (18.8) |
| NMC cells only, 80% by 2035 | 0.1 | 0.2 |
| LFP cells only, 80% by 2035 | 12.9 | 13.1 |
| Every stage 80% by 2035 (except pCAM) | 15.6 | 18.6 |
| Cells 80% by 2035, China cuts off the US only | 13.2 | 16.1 |
| Cells 80% by 2035, no stockpiles | 19.4 | 18.7 |
| Cells 80% by 2035, domestic only | infeasible (LFP 7% short) | infeasible (LFP 6% short) |
| Cells 80% by 2035, existing authorities (with or without the appropriation caps) | infeasible: no cell CfD authority (LFP 21% short with unlimited money) | infeasible |
| Graphite only, 80% by 2035 | 2.4 | 5.4 |

The **80% cells by 2035** portfolio (1-year cutoff, $14.8bn) contains:

- **LFP:**
  - 9 LFP cathode CfD plants ($4.4bn);
  - 6 LFP cell CfD plants ($6.5bn; 8 before the update);
  - LFP cell and cathode offtake ($1.8bn).
- **Graphite:**
  - 1 natural-graphite CfD plant ($0.8bn);
  - allied offtake ($0.7bn);
  - a stockpile ($0.6bn).

The 3-year case adds three more natural-graphite plants and more allied graphite offtake.

### Budget curve: lowest cell coverage (NMC or LFP) in 2035

Each run maximises coverage under the annual cap, then finds the cheapest portfolio that keeps it.

| Annual cap | 1-year: coverage (PV) | 3-year: coverage (PV) | Pipeline slips, 1-year: coverage (PV) |
|---|---|---|---|
| $0 | 24% | 25% | 22% |
| Existing authorities | 37% ($0.6bn) | 38% ($0.8bn) | 36% ($0.7bn) |
| $250m | 47% ($2.4bn) | 44% ($2.8bn) | 38% ($2.2bn) |
| $500m | 57% ($4.8bn) | 52% ($5.0bn) | 46% ($4.3bn) |
| $1bn | 70% ($10.7bn) | 64% ($10.9bn) | 57% ($9.7bn) |
| $2bn | 92% ($20.4bn) | 87% ($21.4bn) | 80% ($21.7bn) |
| $4bn | 95% ($20.8bn) | 95% ($24.2bn) | 82% ($20.8bn) |

- **The ceiling of about 95%** (82% if the pipeline slips) is set by the size of the LFP programmes: 10 cell plants and 12 cathode plants. More money cannot raise it.
- **$4bn/yr can cost less PV than $2bn/yr** for about the same coverage. A $2bn/yr cap forces flatter, costlier instruments into the years where it binds.
- **Spending order:**
  1. LFP cathode CfD plants, LFP cathode offtake and a graphite stockpile.
  2. LFP cell offtake, from $500m/yr.
  3. LFP cell CfD plants, from about $1bn/yr.
  4. Graphite plants, allied graphite and pCAM offtake, and a lithium stockpile, at $2bn/yr.

### What the links change

| | Unlinked (`_nolinks`) | Linked |
|---|---|---|
| Cells 80% by 2035 | $7.8bn | $14.8bn |
| Coverage with no new money | 50% | 24% |

Without links, the model would count partner cells and cathode as fully trusted, and US cell plants as running whatever their inputs.

### Where coverage stands with no new money (2035, 1-year cutoff)

Source: `stage_coverage.csv`, `trusted_supply`. This is the trusted supply each stage can deliver as solved, with the portfolio fixed. When cell floors are kept equal (maximin), graphite is split so that both cell types reach 24%.

| Stage | Trusted share of demand |
|---|---|
| pCAM (for US cathode plants; partner supply) | 95% |
| NMC CAM | 79% |
| Lithium | 64% |
| NMC cells | 39% |
| Graphite | 30% |
| LFP cells | 24% |
| LFP CAM | 24% |

### Investment, jobs and emissions

See [OUTCOMES.md](OUTCOMES.md). For 80% cells by 2035 (1-year cutoff):

- **Investment:** $8.6bn of US plants, of which $2.6bn is private.
- **Jobs:**
  - about 3,700 additional direct jobs;
  - about 5,500 total local jobs;
  - 180–2,600 national net jobs (a judgement range).
- **Emissions:**
  - production location: about 3 Mt CO2e avoided over plant lifetimes;
  - deployment kept going if the cutoff happens: about 22 Mt (121 Mt for a 3-year cutoff).

### Who pays: trade regimes (`--trade=none|current|excess_capacity`)

Method: [PRICE_DEPLOYMENT_DESIGN.md](PRICE_DEPLOYMENT_DESIGN.md). Each regime does the following:
- **Duties.** It sets US duties on Chinese supply at each stage.
- **Prices.** The duties pass through to US prices at each stage (in proportion to Chinese supply's share in setting the price) and cascade through the input intensities to cells.
- **Demand.** EV and storage demand respond to the cell price.
- **US plants.** They earn the higher market price and pay more for tariffed inputs. Their social value stays at untariffed prices, because duties are transfers.
- **Allied offtake.** Premiums shrink by the price rise.
- **Market response.** The market builds more US capacity on its own: the rise in the counterfactual investment probability, capped at the 2035 import gap.

The configured demand is IEA STEPS, projected under today's duties, so `current` reproduces it and `none` is the untariffed counterfactual. Buyer cost and revenue are PV over the model's fiscal horizon (2027–2052, 3%).

| 2035, 1-year cutoff | Untariffed (`none`) | Current duties (Dec 2026) | + pending excess-capacity 301 |
|---|---|---|---|
| Cell price rise, NMC / LFP ($/kWh) | 0 / 0 | 5.3 / 12.0 | 8.7 / 20.1 |
| Deployment lost vs untariffed, 2035 | – | 17 GWh (EV 5.6, storage 11.8) | 29 GWh (EV 9.4, storage 19.8) |
| Certain deployment emissions | – | 4.8 Mt per year of deployment (115 Mt, 2027–52) | 8.0 Mt (192 Mt) |
| Buyer cost (PV) | – | $62bn | $100bn |
| … returned as tariff revenue | – | $40bn | $56bn |
| … deadweight loss | – | $1.4bn | $3.9bn |
| Coverage with no new money | 23% | 27% | 32% |
| Federal cost, 50% cells | $3.9bn | $0.9bn | $0.3bn |
| Federal cost, 80% cells | $16.6bn | $7.6bn | $4.9bn |
| Transition potential of the 80% portfolio, if the cutoff happens | 24 Mt | 22 Mt | 21 Mt |
| … expected per year at a 5%/yr cutoff probability | 1.2 Mt | 1.1 Mt | 1.0 Mt |

What it says:

- **Tariffs move the cost of security from taxpayers to buyers, at a steep exchange rate.** Today's duties cut the federal cost of 80% trusted cells by about $9bn. Buyers pay about $62bn more:
  - about $40bn comes back as tariff revenue;
  - most of the rest is a transfer to US and allied producers;
  - about $1.4bn is a real efficiency loss.
- **The climate cost is certain; the climate benefit of security is insurance.** Current duties lose about 17 GWh of deployment a year by 2035, about 4.8 Mt of lifetime emissions per year of deployment. The 80% portfolio's insurance value is about 22 Mt if a 1-year cutoff happens, or about 1.1 Mt a year at a 5% annual cutoff probability. Duties only break even on climate if the annual cutoff probability is above roughly 20%.
- **Tariffs do buy some security on their own.** The market builds more US cathode and LFP cells without support, so coverage with no new money rises from 23% to 27% (current) and 32% (excess-capacity).
- **EV exposure is small; storage carries most of the loss.** US EV cells are mostly NMC from Korean- and Japanese-owned US plants. Storage is Chinese LFP.

Caveats:
- **Judgements, untested.** Pass-through to vehicle and storage prices, the storage demand responses, Chinese supply's share in setting each price, and the investment-response calibration behind the market response are all judgements. None has been put through a sensitivity run.
- **Forced-labour 301 coverage.** Coverage of graphite and LFP cathode is inferred from collected rates, and the action is under challenge.
- **The legacy base dataset is a hybrid.** Without `--trade`, it prices Chinese supply untariffed but keeps today's demand. Compare regimes with `--trade=none`.
- **Solver limits.** Two solves hit the 5-minute solver limit, flagged in `scenario_summary.csv` (`time_limited`): `STAGES80_2035` under current duties and `B2000_2035` under excess-capacity.

### Net-zero demand (`--demand=net_zero`)

US cell demand in 2035 on a path to net zero by 2050 is about 1,430 GWh (EV 1,200, storage 230), against 410 GWh in the central case. Source: `research/net_zero_demand.md`. No US-specific source exists; the figure scales global IEA NZE. Everything else (pipeline, partners, options) stays at the central case. With demand far above the central case, domestic NMC cells are now capped at the pipeline's output (`pipeline_dom`).

- **Every cell floor is infeasible with today's option set**, even 50% or NMC-only 80%.
- **Budget runs:**
  - no new money gives 7% coverage;
  - $1bn a year gives 20% ($10.6bn PV);
  - $4bn a year gives 27% ($20.1bn PV).
- **Why coverage stops at 27%:** the option sizes were set for central demand, and there is no NMC cell plant option.
- **In GWh,** 27% is about 380 GWh of trusted cells, more than the central 80% target protects (about 330 GWh).
- **With every option size cap multiplied by 4** (`--programme-scale=4`, a partial run that crashed later), 50% by 2035 becomes feasible at about $46bn. 80% is still infeasible.

### Security, climate and cost together (`frontier_cost_transition.csv`)

The optimiser can now target climate directly. The climate measure is transition potential: emissions avoided because EV and storage deployment continues during a cutoff, in Mt CO2e net of the no-new-policy baseline. It is conditional on the cutoff and not probability-weighted. Each cell below is the minimum federal PV for a common cell floor and a transition-potential floor, for 2035. The 3-year cutoff is shown in brackets. Method: [PORTFOLIO_MODEL_SPEC.md](PORTFOLIO_MODEL_SPEC.md), "Climate term".

| Transition potential floor | No cell floor | Cells ≥ 50% | Cells ≥ 80% |
|---|---|---|---|
| None | $0 | $2.8bn, delivers 11 Mt ($3.9bn, 65 Mt) | $14.8bn, delivers 22 Mt ($17.3bn, 121 Mt) |
| 10 Mt | $0.3bn ($0.1bn) | $2.9bn ($3.9bn) | $14.8bn ($17.3bn) |
| 20 Mt | $2.0bn ($0.2bn) | $3.3bn ($3.9bn) | $14.8bn ($17.3bn) |
| 30 Mt | $9.2bn ($0.3bn) | $9.2bn ($3.9bn) | $17.0bn ($17.3bn) |
| 35 Mt (about the 1-year maximum) | $19.8bn | $19.8bn | $19.8bn |
| 100 Mt (3-year) | – | ($6.1bn) | ($17.3bn) |
| 150 Mt (3-year) | – | ($13.4bn) | ($19.6bn) |

The trade-offs:

- **Climate and security buy different things.**
  - The cheapest climate portfolio protects NMC deployment first, through a graphite stockpile and allied pCAM, NMC cathode and NMC cell offtake. NMC cells avoid more emissions per GWh than storage LFP cells.
  - It reaches the 80% portfolio's 22 Mt for about $2–3bn, against $14.8bn. Lowest cell coverage is then only about 30%, because LFP storage is left exposed.
- **Security already buys most of the climate value.**
  - An 80% cell floor delivers 22 Mt (1-year) or 121 Mt (3-year) at no extra cost.
  - Raising that to 30 Mt (1-year) adds $2.2bn. Raising it to 150 Mt (3-year) adds $2.3bn.
- **A 3-year cutoff makes climate insurance cheap.** A graphite stockpile alone gives about 50 Mt for $0.5bn, and allied offtake takes it to about 125 Mt for $6.1bn. This is because more deployment is lost, not deferred, in a long cutoff (forgone share 0.6 against 0.35–0.4).
- **The 1-year ceiling is about 35–40 Mt.** Beyond that, no portfolio in the option set keeps more deployment going.

## What it says

1. **The NMC chain is nearly secure on today's pipeline.**
   - 80% trusted NMC cells by 2035 costs $0.1–0.2bn, mostly a graphite stockpile.
   - Domestic NMC cell output exceeds NMC demand. Korean and Japanese cathode survives at 55–80%.
   - US cathode plants need only about 94 kt of pCAM, which partners cover. Domestic pCAM is now about zero: Ascend's Kentucky plant was sold in bankruptcy.
2. **LFP is the gap, and storage drives it.**
   - LFP demand rises to 214 GWh by 2035, mostly stationary storage.
   - Trusted LFP cathode is almost nil: 9–11 kt domestic, against 460 kt of demand.
   - LFP accounts for about $13bn of the $15bn cost of 80% trusted cells.
   - Conversions of EV lines to LFP for storage (StarPlus Kokomo, Samsung SDI New Carlisle, LGES Lansing) raised the LFP cell pipeline by about 12 GWh. That cut the 80% cost by about $1.5bn and made 80% feasible even if the pipeline slips.
   - A lower floor for storage cells (cells 50%: $2.8bn) or a deferral plan for storage deployment in a cutoff would cost far less. That trade-off is a policy choice, not a model output.
3. **Graphite still binds the whole chain with no new money.** It covers 30%, and the cell floor needs graphite stockpiles and natural-graphite plants.
4. **Embedded China content matters.** Ignoring it understates the cost of 80% cells by about half ($7.8bn vs $14.8bn) and overstates no-money coverage (50% vs 24%).
5. **Existing authorities are not enough.**
   - There is no authority for cell CfDs.
   - The appropriated money ($0.67bn in FY27, falling to about $0.1bn after FY29) buys 37% coverage for about $0.6bn PV, mostly LFP cathode offtake and a graphite stockpile.
6. **Disruption length and scope move the cost moderately:**
   - a 3-year cutoff adds about $2.6bn;
   - a US-only cutoff saves about $1.5bn.
7. **If the pipeline slips, 80% by 2035 costs $20.1bn** (it was infeasible before the update), and 50% costs $6.8bn instead of $2.8bn.

## Caveats

- **LFP shares and storage demand.** The EV LFP share (20%/30%) and the storage GWh are judgements; S&P implies a lower North American LFP share. Storage duration (3.8 h) is high against the 2025 average of 2.7 h. The LFP result is sensitive to all three. A `--demand=low` run, or a lower EV LFP share, is the first sensitivity to add.
- **Survival factors** for partner inputs are judgements calibrated on 2025 trade, which is partly destocking. With 2024 trade they would be lower.
  - Electrolyte (LiPF6), separators, copper foil and nickel/cobalt sulphates are not traced.
  - Chinese ownership of Indonesian nickel intermediates is folded into the pCAM factor only.
- **Partner baselines** (pCAM 85 kt, LFP CAM 65 kt, NMC CAM 140 kt to the US) are judgements; no dataset tracks them.
- **US plants that depend on Chinese inputs** do not qualify for 45X after the material-assistance thresholds rise (60% in 2026, 85% from 2030). The model assumes CfD plants comply. Compliant inputs may cost more than assumed.
- **Programme caps** (10 LFP cell plants, 12 LFP cathode plants) set the coverage ceiling. They are throughput judgements.
- **Lithium.** Hydroxide-ready supply is tighter than total lithium: about 20 kt of the allied surplus. The model has one lithium stage.
- **Stockpiles** assume the material stays usable. Holding costs are judgements.
- **Plant data** for pCAM and LFP cathode come partly from snippets (EA-2229 is primary). See the research notes.
- **Graphite and magnet pilots.** The 45X correction (current-law phase-down, tax counted for 45X years only) lowered their costs by 2–4%. Their outputs were rerun on 2026-12-12; the tables in `GRAPHITE_FRONTIER.md` and `MAGNETS_FRONTIER.md` give the earlier values, with a dated note.
