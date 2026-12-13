# US battery supply-chain policy portfolio: linked chain (v2, 2026-12-12)

**PROVISIONAL.** This is the second version of the battery-chain test. It replaces the first version (four independent stages, same day). Three things change:

1. **The stages are linked.** Cells count as trusted only as far as trusted cathode and graphite feed them. Cathode counts only as far as trusted precursor and lithium feed it.
2. **Cathode is split into NMC and LFP**, with an NMC precursor (pCAM) stage.
3. **Baselines and policy options are built from data.** Baselines come from a plant-by-plant pipeline. Policy options follow current law (P.L. 119-21).

| | Path |
|---|---|
| Inputs and judgements (`[S]` sourced, `[D]` derived, `[J]` judgement) | `config/portfolio/pilot_us/battery_chain.yml` |
| Research notes behind the inputs, each with an adversarial verification section | `outputs/portfolio/pilot_us/battery_chain/research/` (`china_content`, `pcam_lfp`, `pipeline`, `lithium_ownership`, `current_law`) |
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

| Stage | Domestic 2030 → 2035 | Partner (2030 → 2035) | "Slip" case, domestic |
|---|---|---|---|
| Lithium | 76 → 101 kt LCE | 16 kt (Chile/Argentina, trusted owners) | 27 → 55 |
| pCAM | 7.6 → 8.1 kt | 85 → 110 kt | 1.3 → 2.4 |
| NMC CAM | 75 → 97 kt (15% of the old CAM demand, against the 30% assumed in v1) | 140 → 170 kt | 42 → 53 |
| LFP CAM | 4.6 → 4.9 kt | 65 → 100 kt | 0 → 1 |
| Graphite | 28 → 42 kt | 74 kt | 5 → 14 |
| NMC cells | 90% of demand (pipeline output exceeds NMC demand) | 5% | 65% |
| LFP cells | 81 → 89 GWh | 5 GWh | 50 → 61 |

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

A cell floor is now a floor on the whole chain behind the cells.

| Floor | 1-year cutoff | 3-year cutoff |
|---|---|---|
| Cells 50% by 2030 | 4.5 | 4.8 |
| Cells 80% by 2030 | infeasible (LFP 15% short) | infeasible (LFP 10% short) |
| Cells 50% by 2035 | **3.7** | **4.7** |
| Cells 80% by 2035 | **16.2** | **18.8** |
| NMC cells only, 80% by 2035 | 0.1 | 0.3 |
| LFP cells only, 80% by 2035 | 14.3 | 14.4 |
| Every stage 80% by 2035 (except pCAM) | 17.1 | 20.6 |
| Cells 80% by 2035, China cuts off the US only | 14.8 | 17.7 |
| Cells 80% by 2035, no stockpiles | 21.1 | 20.2 |
| Cells 80% by 2035, domestic only | infeasible (LFP 8% short) | infeasible (LFP 8% short) |
| Cells 80% by 2035, existing authorities (with or without the appropriation caps) | infeasible: no cell CfD authority (LFP 27% short with unlimited money) | infeasible |
| Graphite only, 80% by 2035 | 2.5 | 5.6 |

The **80% cells by 2035** portfolio (1-year cutoff, $16.2bn) contains:

- **LFP:**
  - 10 LFP cathode CfD plants ($4.7bn);
  - 8 LFP cell CfD plants ($7.9bn);
  - LFP cell and cathode offtake ($1.5bn).
- **Graphite:** 2 natural-graphite CfD plants ($1.5bn) and a graphite stockpile ($0.6bn).
- **Lithium:** a small stockpile.

The 3-year case adds graphite allied offtake and two more graphite plants.

### Budget curve: lowest cell coverage (NMC or LFP) in 2035

Each run maximises coverage under the annual cap, then finds the cheapest portfolio that keeps it.

| Annual cap | 1-year: coverage (PV) | 3-year: coverage (PV) | Pipeline slips, 1-year: coverage (PV) |
|---|---|---|---|
| $0 | 23% | 24% | 22% |
| Existing authorities | 36% ($0.6bn) | 37% ($0.8bn) | 31% ($0.4bn) |
| $250m | 44% ($2.1bn) | 43% ($2.8bn) | 36% ($2.2bn) |
| $500m | 52% ($4.8bn) | 50% ($5.0bn) | 41% ($5.0bn) |
| $1bn | 64% ($10.3bn) | 60% ($10.8bn) | 51% ($9.2bn) |
| $2bn | 89% ($21.6bn) | 84% ($21.5bn) | 76% ($20.4bn) |
| $4bn | 89% ($19.9bn) | 89% ($22.5bn) | 76% ($19.3bn) |

- **The ceiling near 89%** is set by the size of the LFP programmes: 10 cell plants and 12 cathode plants. More money cannot raise it.
- **$4bn/yr can cost less PV than $2bn/yr** for about the same coverage. A $2bn/yr cap forces flatter, costlier instruments into the years where it binds.
- **Spending order:**
  1. Graphite stockpile and LFP cathode offtake.
  2. LFP cathode CfD plants.
  3. LFP cell offtake.
  4. LFP cell CfD plants, above about $1bn/yr.
  5. Graphite plants and allied offtake, at $2bn/yr.

### What the links change

| | Unlinked (`_nolinks`) | Linked |
|---|---|---|
| Cells 80% by 2035 | $9.0bn | $16.2bn |
| Coverage with no new money | 44% | 23% |

Without links, the model would count partner cells and cathode as fully trusted, and US cell plants as running whatever their inputs.

### Where coverage stands with no new money (2035, 1-year cutoff)

Source: `stage_coverage.csv`, `trusted_supply`. This is the trusted supply each stage can deliver as solved, with the portfolio fixed. When cell floors are kept equal (maximin), graphite is split so that both cell types reach 23%.

| Stage | Trusted share of demand |
|---|---|
| pCAM (for US cathode plants) | 100% |
| NMC CAM | 82% |
| Lithium | 54% |
| NMC cells | 39% |
| Graphite | 29% |
| LFP CAM | 23% |
| LFP cells | 23% |

### Investment, jobs and emissions

See [OUTCOMES.md](OUTCOMES.md). For 80% cells by 2035 (1-year cutoff):

- **Investment:** $10.8bn of US plants, of which $3.2bn is private.
- **Jobs:**
  - about 4,800 additional direct jobs;
  - about 7,200 total local jobs;
  - 240–3,400 national net jobs (a judgement range).
- **Emissions:**
  - production location: about 4 Mt CO2e avoided over plant lifetimes;
  - deployment kept going if the cutoff happens: about 23 Mt (128 Mt for a 3-year cutoff).

## What it says

1. **The NMC chain is nearly secure on today's pipeline.**
   - 80% trusted NMC cells by 2035 costs $0.1–0.3bn, mostly a graphite stockpile.
   - Domestic NMC cell output exceeds NMC demand. Korean and Japanese cathode survives at 55–80%.
   - US cathode plants need only about 94 kt of pCAM, which partners cover.
2. **LFP is the gap, and storage drives it.**
   - LFP demand rises to 214 GWh by 2035, mostly stationary storage.
   - Trusted LFP cathode is almost nil: 5 kt domestic, against 460 kt of demand.
   - LFP accounts for about $14bn of the $16bn cost of 80% trusted cells.
   - A lower floor for storage cells (cells 50%: $3.7bn) or a deferral plan for storage deployment in a cutoff would cost far less. That trade-off is a policy choice, not a model output.
3. **Graphite still binds the whole chain with no new money.** It covers 29%, and the cell floor needs graphite stockpiles and natural-graphite plants.
4. **Embedded China content matters.** Ignoring it understates the cost of 80% cells by about 45% ($9.0bn vs $16.2bn) and overstates no-money coverage (44% vs 23%).
5. **Existing authorities are not enough.**
   - There is no authority for cell CfDs.
   - The appropriated money ($0.67bn in FY27, falling to about $0.1bn after FY29) buys 36% coverage for about $0.6bn PV, mostly LFP cathode offtake and a graphite stockpile.
6. **Disruption length and scope move the cost moderately:**
   - a 3-year cutoff adds about $2.6bn;
   - a US-only cutoff saves about $1.4bn.
7. **If the pipeline slips, 80% by 2035 becomes infeasible** (LFP 4% short), and 50% costs $8.2bn instead of $3.7bn.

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
