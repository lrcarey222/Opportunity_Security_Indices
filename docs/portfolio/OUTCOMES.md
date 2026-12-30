# Outcomes beyond cost and coverage: investment, jobs, emissions (updated 2026-12-29)

**PROVISIONAL.** Every portfolio run now writes `outcomes.csv` alongside cost and coverage. Outcomes are **reported, not optimised**: they never enter the objective.

| | Path |
|---|---|
| Engine | `R/portfolio/pm_outcomes.R`; reporting LPs in `R/portfolio/pm_solve.R` (`pm_flow_max`) |
| Inputs (battery chain) | `outcomes` block in `config/portfolio/pilot_us/battery_chain.yml` → dataset table `outcome_params.csv` and the intervention columns `investment`, `investment_private`, `investment_mult`, `jobs` and `emissions_mt` (`scripts/61`, `scripts/59`) |
| Research notes, each with adversarial verification | `outputs/portfolio/pilot_us/battery_chain/research/`: `jobs.md`, `bartik_jobs.md`, `production_emissions.md`, `deployment_emissions.md` |

## What is measured

### Investment

- **Expected plant investment.** Capex × investment probability, with cross-plant learning. Only US plants count as US investment; allied plants, offtake and stockpiles count 0.
- **Split.**
  - Public finance: the federal loan and grant, both already probability-weighted.
  - Private: equity and private debt.
- **How to read it.** The CfD packages lend 70% of capex, so "investment enabled" is not "private money mobilised". Both figures are reported.

### Jobs

The jobs follow Timothy Bartik's (Upjohn) guidance, from `research/bartik_jobs.md`. The measures are never summed with one another.

| Measure | Definition | Central (range) |
|---|---|---|
| Additional direct jobs (`jobs_operating`) | Jobs per unit of nameplate capacity (company, state and DOE announcements) × expected plants × additionality × realisation factor | Cells 60/GWh; LFP cathode 6/kt; NMC cathode 7.2/kt; pCAM 7/kt; lithium 5/kt; natural graphite 7.5/kt; synthetic graphite 13/kt. Realisation 0.75 `[J]` |
| Total local jobs | Additional direct jobs × commuting-zone multiplier for manufacturing (Bartik & Sotherland 2019: "closer to 1.5 than to 2.0") | 1.5 (1.3–2.0); county about 1.1, state about 1.9 |
| National net jobs | Additional direct jobs × net share; no Bartik estimate exists, so this is always a range | 0.3 (0.05–0.7) `[J]` |
| Construction job-years | Investment × direct construction job-years per $m | 2.0 (0.8–3.5) |
| Earnings gains to original residents | Total local jobs × wage × share of wage gained (employment-rate channel) | Booming / average / distressed site: 0.10 / 0.20 / 0.36 of a $60k wage `[J]`; present value over 20 years at 3% |
| Federal PV per additional direct job | Descriptive only. Bartik counts cost only per job created "but for" the policy, and never alone | — |

**Bartik's main points as applied here.**

- **His "but for" evidence is not this model's additionality.**
  - His 2–25% describes typical state incentives that decide *which state* a plant goes to.
  - The model's 0.85–1.0 describes whether a plant that is unviable at import-parity prices is built in the US at all.
  - His own formula, 1 − (1 − s)^10, gives 0.76–0.97 for support worth 30% of value-added. That is in line with the model, but outside his evidence base.
  - A June 2026 Upjohn report on 50 large clean-energy deals (project list from RMI) finds a median "but for" of 78%. It was read as a summary page only.
- **Sensitivity.** Jobs scale linearly with additionality. At 0.6, multiply the direct and derived jobs by about 0.6 / 0.95.
- **Who gets the jobs.**
  - In the long run about 80% of new local jobs go to in-migrants.
  - The share going to residents who were not working is about 0.45 in distressed areas and 0.04–0.14 in booming ones.
  - The benefit per job is therefore about 1.8× higher in distressed places.
- **What the model cannot yet do: plant locations.** It has no plant counties, commuting zones, local employment rates or wages, so earnings are shown for three stylised sites.
- **Design lessons from Bartik:**
  - target distressed commuting zones;
  - prefer customised services to cash;
  - pay cash with caps and clawbacks;
  - pair plants with first-source hiring.

### Emissions: two channels, never summed

The method follows a transition-acceleration framework:

- **Transition potential:** avoided emissions with the policy minus the no-new-policy baseline.
- **Transition efficiency:** that potential per $bn.

No Rhodium TAF numbers are used. The report's licence is for the recipient only.

**1. Production location (`production_emissions_avoided_mt`).**

- Lifetime emissions avoided by producing in the US instead of importing from China, assuming each US tonne displaces a Chinese tonne.
- Each stage counts only its own process step, using China-minus-US cradle-to-gate figures averaged over the 2030 and 2035 grids:

| Stage | China minus US (per unit) | Note |
|---|---|---|
| Cells | 1.3 kg CO2e/kWh | Range 0.2–6.5 |
| LFP cathode | 0.38 t/t | A plant on the Missouri grid would be −0.40 |
| NMC cathode | 0.36 t/t | |
| pCAM | 0.9 t/t | |
| Lithium chemicals | 2.5 t/t `[J]` | Positive against China's spodumene route; about 0 or negative against Chile/Argentina brine |
| Natural graphite | 1.4 t/t | |
| Synthetic graphite | 3.4 t/t | |

- **Shrinking gap.** The cell and cathode gaps shrink because China's grid is decarbonising faster than the US grid.
- **Missing sensitivities.** There is no site-specific grid factor yet, and no market-based (green power purchase) sensitivity.

**2. Transition potential (`transition_potential_mt`).**

- **Definition.** Deployment kept going during a China cutoff, compared with the no-new-policy baseline: (trusted cells with the portfolio − baseline) × cutoff years × forgone share × lifetime avoided emissions per GWh.
- **Inputs:**
  - NMC cells (about 97% EV): 0.58 Mt/GWh. ICCT 2024 US light-duty inputs give 0.60 t/kWh, net of battery manufacture.
  - LFP cells (one-third EV, two-thirds storage): 0.27 Mt/GWh. The range of −0.15 to 0.68 crosses zero for storage, whose effect depends on dispatch.
  - Forgone share (deployment lost, plus deferral delay over asset life), weighted within LFP by avoided emissions:
    - 1-year cutoff: 0.39 (NMC) / 0.35 (LFP);
    - 3-year cutoff: 0.63 / 0.60.
- **Conditional, not probability-weighted.** It is the value if the cutoff happens.
- **Transition efficiency** is reported per $bn of investment and per $bn of federal PV.
- **Avoiding double counts.** Only delivered cell GWh are credited; upstream material plants are not credited again.
- **Three reporting LPs, each with the chosen portfolio fixed** (every tranche, not only whole plants):
  - **Report:** stage coverage as solved, with floors and the coverage level kept. Source: `stage_coverage.csv` `trusted_supply`.
  - **Climate:** the scenario's own allocation for transition potential (`climate_supply`).
  - **Baseline:** every policy choice off and committed capacity on (`baseline_supply`).
- **Climate and baseline use the same rule.** Floors are relaxed, and scarce shared inputs (graphite) go first to the cells with the higher avoided emissions per GWh (NMC). The baseline is therefore the best a no-policy world could do for the climate, which makes the potential conservative.
- **Comparability.** Cell stages are tracked in every scenario, whatever it floors, so transition potential can be compared across scenarios. If a reporting LP fails, the result is NA, never a silent zero.

## Results: US battery chain, 2035

The 1-year cutoff is shown first, with the 3-year cutoff in brackets. Source: `outputs/portfolio/pilot_battery_chain*/outcomes.csv`, rebuilt 2026-12-29 after the [correction to allied supply](ALLIED_SUPPLY_CORRECTED.md). The table that stood here before was from 2026-12-13.

**Read the 80% column as a best case.** It assumes 14 supported US LFP cathode plants (12 for a 3-year cutoff). That is about five times the announced capacity that is not Chinese-owned, and the model does not check their iron phosphate supply. If the plants are not built, neither the coverage nor the jobs appear.

| | 80% cells | 50% cells | NMC only 80% | LFP only 80% | Graphite only 80% | $1bn/yr budget |
|---|---|---|---|---|---|---|
| Federal PV, $bn | 24.5 (26.3) | 6.7 (6.5) | 2.2 (1.6) | 20.8 (20.5) | 2.2 (5.7) | 9.9 (9.9) |
| Investment, $bn (private) | 11.3 (11.7), private 3.4 (3.5) | 3.2 (2.5), private 1.0 (0.7) | 0.8 (0.4), private 0.2 (0.1) | 10.5 (9.7), private 3.1 (2.9) | 0 (1.5), private 0 (0.4) | 4.0 (3.3), private 1.2 (1.0) |
| Additional direct jobs | 4,400 (4,700) | 970 (730) | 280 (140) | 4,100 (3,900) | 0 (680) | 1,200 (1,000) |
| Total local jobs, ×1.5 | 6,600 (7,100) | 1,460 (1,090) | 420 (210) | 6,200 (5,800) | 0 (1,020) | 1,800 (1,500) |
| National net jobs, range | 220–3,100 (central 1,300) | 49–680 | 14–200 | 210–2,900 | 0 | 61–850 |
| Construction job-years | 22,600 (23,300) | 6,500 (4,900) | 1,700 (900) | 20,900 | 0 (3,000) | 8,000 |
| Local earnings gain, $m/yr (average site; distressed ×1.8) | 79 (85) | 17 (13) | 5 (3) | 74 | 0 (12) | 22 |
| Federal PV per direct job, $m | 5.5 | 6.9 | 7.6 | 5.0 | – | 8.1 |
| Production-location emissions, lifetime Mt | 4.0 (6.0) | 1.3 (1.0) | 0.8 (0.4) | 3.2 (2.9) | 0 (2.7) | 1.6 (1.8) |
| Transition potential if the cutoff happens, Mt | 28 (121) | 10 (35) | 11 (30) | 8 (30) | 0 (0) | 16 (60) |
| Efficiency, Mt per $bn of federal PV | 1.1 (4.6) | 1.5 (5.5) | 5.0 (18.7) | 0.4 (1.4) | 0 (0) | 1.6 (6.0) |

In the 80% cells portfolio, the production-location saving comes from:
- LFP cathode: about 2.3 Mt;
- cells: about 0.9 Mt;
- precursor: about 0.8 Mt.

No US graphite or lithium plant is selected.

## What it says

1. **This is a security programme, not a jobs programme.**
   - The 80% cell floor buys about 4,400 additional direct jobs at about $5.5m of federal PV each.
   - About 6,600 local jobs follow, but only a few hundred to about 3,100 are net new nationally.
   - Bartik's state incentives cost about $200k per job created "but for" the incentive. The comparison is only indicative, since the purposes differ.
2. **Siting matters for the jobs case.** Earnings gains to residents are about 1.8× higher in a distressed commuting zone than in an average one, and half in a booming one. Plant locations are used in [ECONOMIC_IMPACT.md](ECONOMIC_IMPACT.md), "Macro conditions".
3. **The climate value is mainly insurance.**
   - Making in the US instead of China avoids about 4 Mt over plant lives in the 80% portfolio. The gap shrinks as China's grid cleans up.
   - The larger value is deployment kept going in a cutoff: about 28 Mt for a 1-year cutoff, and about 120 Mt for a 3-year one because more deployment is lost rather than deferred.
4. **The most climate-efficient spending protects NMC cells.**
   - The NMC-only floor gives 5 Mt per federal $bn (19 for a 3-year cutoff). The expected-value EV optimum gives 5.7 (20). Both pay for US precursor plants.
   - **Graphite alone now gives nothing.** Cathode runs out first, so extra graphite keeps no more cells going. In the table of 2026-12-13 it gave 4 (14).
   - LFP is expensive, and storage has a low, uncertain avoided-emissions value per GWh, so the LFP floor gives 0.4 (1.4).
5. **The first dollars are no longer the most climate-efficient.** The budget runs aim at the weaker cell type, which is LFP. At $250m a year they give 1.3 Mt per $bn (1.9 for a 3-year cutoff), at $1bn 1.6 (6.0) and at $2bn 1.1 (4.8).

## Caveats

- **Jobs** are announced figures scaled by a judgement realisation factor of 0.75; no audited battery-plant headcounts exist. The pCAM jobs figure is judgement only. National net jobs is a judgement range.
- **The wage** ($60k) is Bartik's worked example. Use QCEW battery-manufacturing wages by site once plant locations exist.
- **Production emissions** use average grids. A plant on a coal-heavy grid (Missouri, Kentucky) can be dirtier than China unless it contracts clean power. The lithium figure depends on what US output displaces. Shipping emissions (about 0.7 kg/kWh for cells) are left out.
- **Transition potential** rests on judgements about forgone shares. It is conditional on the cutoff and not probability-weighted. Storage's avoided-emissions value can be negative. Global diffusion (learning spilling over abroad) is set to zero for mature, China-scale LFP.
- **The baseline allocation rule** (graphite to NMC first) is a convention. Under the budget runs' maximin allocation, scarce inputs go to the weaker cell type first. That no longer changes much with no new money, because LFP cells (11%) are limited by LFP cathode, which NMC cells do not use.
