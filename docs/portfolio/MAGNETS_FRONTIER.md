# Rare-earth magnets pilot: cost of trusted-supply floors (2026-12-12, corrected 2026-12-22)

**PROVISIONAL.** This is the same pipeline as graphite ([GRAPHITE_FRONTIER.md](GRAPHITE_FRONTIER.md)), applied to NdFeB permanent magnets (`US_REE_MAG`). Inputs and judgements are in `config/portfolio/pilot_us/magnet_plants.yml`, tagged `[S]` sourced, `[D]` derived and `[J]` judgement. The dataset builder is `scripts/60_build_portfolio_magnets_dataset.R`; the scenarios are in `config/portfolio/scenarios_pilot_magnets.yml`. Outputs are in `outputs/portfolio/pilot_magnets*` and `outputs/portfolio/pilot_us/magnets/`.

> **2026-12-22 corrections.** `scripts/60` now uses the same shared builder as graphite and batteries, so three faults are fixed. All `pilot_magnets*` datasets and outputs were rebuilt, and the tables below hold the corrected values.
> 1. **Learning.** Plants started together no longer share learning savings. Second-wave plants get them, once earlier plants are finished.
> 2. **Contract length.** Sponsors are paid the contract price for 15 years, not for the plant's life.
> 3. **45X.** Finished magnets are not on the statute's list of eligible components (26 USC 45X(c)(1); purified rare earths are, under (c)(6)), so new plants no longer get the credit. The Treasury final regulations were not checked. `--credit=mineral` tests what the credit would do if magnets did qualify, on the critical-mineral phase-down: it lowers cost by $0.2bn at most.
>
> **Effect.** Direct-use results do not change, except without a stockpile (up 8–10%). On the consumption basis, 80% floors cost 16–31% more. No scenario became feasible or infeasible.
>
> **Not modelled.** A separate magnet credit of $20–30/kg (H.R. 9227) passed the House in June 2026, according to Adamas Intelligence; no Senate action was found. For scale, the first plant's gap between contract and market price is about $45/kg.

## Inputs

| Input | Value | Basis |
|---|---|---|
| US imports, metal permanent magnets (HS 8505.11), 2024 | 9.4 kt; **China 75%** | Comtrade dyads (cib worktree) |
| US imports, rare-earth compounds (2846.90) / metals (2805.30) | 10.9 kt (China 82%) / 0.08 kt (China 85%) | same |
| Demand, **direct basis** (magnets used by US manufacturers) | 10.6 kt (2030), 11.9 kt (2035), central | 2024 direct imports × 90% NdFeB share [J] × IEA global magnet rare-earth demand growth (STEPS: +25% by 2030, +41% by 2035) |
| Demand, **consumption basis** (incl. magnets embedded in imported motors and parts) | 48 kt (2030), 54 kt (2035) | IEA global magnet demand ~257 kt (92.6 kt REO ÷ 0.36) × US share 15% [J] |
| Existing US capacity | 1 kt (MP Independence) | MP |
| **Committed under existing policy** | MP Independence expansion + 10X: +9 kt (DoD 2025 deal: $110/kg NdPr floor, 100% offtake of 10X magnets, $400m equity, $150m loan, $1bn bank financing). e-VAC Sumter: capacity undisclosed, 1.5 kt placeholder [J] | Payne Institute, FAS, MP; Fastmarkets/Argus |
| Committed completion | 75% central (50% low, 95% high) [J] | Enters at **zero additional cost**; its existing-policy cost is outside these numbers (FAS: about $300m/yr for the floor at $60/kg) |
| New US magnet plant | 5 kt/yr; capex ~$143k per t/yr ($1bn 10X financing as a proxy); conversion cost $25/kg [J] vs China conversion margin $17.5/kg [J] | Strike for a 90% probability of investment: **~$62.9k/t conversion margin** for a first plant; $52.8–58.3k/t in the second wave |
| Stockpile | $60k/t of stock value [D]; 15% lost on rotation; 3%/yr carrying cost [J]; covers a **one-year** disruption [J] | DLA under the Stock Piling Act (appropriation needed) |
| Allied offtake / co-funded allied plant | 2 kt at a $20/kg premium [J] / Japan-Korea-EU maker, 50% US funding and offtake [J] | Non-China magnet output is only 20–25 kt/yr of ~250 kt globally (SMM) |
| Stress cases | China cutoff; **allied-feed** (allied magnets lose Chinese feed: 60% survive; US non-MP makers 90%) [J]; **heavy REE** (Dy/Tb cutoff: 70% of US and allied output survives) [J] | |

## Results: minimum additional federal cost (PV, $bn)

| Scenario | Direct basis (central) | Direct basis: high demand + low completion | Consumption basis (central) |
|---|---|---|---|
| 50% by 2030 | 0 | 0 | 0.8 |
| 80% by 2030 | 0 | 0.08 (stockpile) | **10.3** (was 8.5) |
| 80% by 2030, allied-feed stress | 0 | 0.17 | 14.2 (10.9) |
| 80% by 2035 | 0 | 0.12 (stockpile) | **8.1** (7.0) |
| 100% by 2035 | 0.04 | 0.24 | 12.2 (10.2) |
| 80% by 2035, all stresses | 0.06 | 0.23 | 13.2 (10.9) |
| 80% by 2035, no stockpile | 0 | 0.81 (0.75) | 12.1 (10.0) |
| 80% by 2035, all stresses, **no stockpile** | 0.78 (0.72) | 2.7 (2.5) | **infeasible** (19% of demand short) |
| 80% by 2035, existing authorities only | 0 | 0.12 | **infeasible** (33% of demand short) |

Brackets give the last run before the 2026-12-22 corrections, where the value changed.

**What it says:**
1. **For the magnets US factories use directly, the DoD–MP deal already does most of the work.** With the committed MP and e-VAC capacity, 80% trusted supply by 2030 or 2035 needs little or no *additional* federal money. Under stress, about $0.1–0.25bn of strategic stockpile covers the remaining gap. The cost of that security is already being paid through the existing deal.
2. **Stockpiles are the cheapest marginal instrument for magnets, unlike graphite.** A thousand tonnes of stock covering a one-year disruption costs about $40m PV, against about $470m PV per thousand tonnes a year from a first CfD-backed plant (about 11 times more). Magnets are high-value and low-volume, which suits stocks; graphite is the reverse. The stock only covers disruptions as long as its design duration: a two-year disruption roughly doubles its cost, which is still far below plants.
3. **The answer depends on how demand is defined.** Counting magnets embedded in imported motors, drive units and electronics (about 48–54 kt), 80% trusted supply costs about **$8–14bn**. It needs new domestic CfD-backed magnet plants, an allied joint venture, offtake and the maximum stockpile. It is **infeasible** under existing authorities or without stockpiles under stress. Protecting embedded demand also needs the downstream motor and component assembly to be in the US or trusted countries; this model does not cover that.
4. **Feed and heavy rare earths matter less than magnet-making capacity.** IEA projects non-China magnet rare-earth refining (US 9.4 kt, Malaysia/Lynas 10.1 kt and others) to support about 79 kt of magnets by 2030. The binding constraint is magnet manufacturing. Heavy REE (Dy/Tb) and allied-feed stresses add only modestly to cost, because a stockpile absorbs them.

## Caveats

- **The "direct" demand basis** uses 2024 imports of all metal permanent magnets (HS 8505.11 includes SmCo and AlNiCo). There is no public US tonnage demand forecast, so growth follows IEA *global* magnet rare-earth demand.
- **Committed capacity is assumed to happen:** 75% central completion of MP's 10X plant. e-VAC's capacity is a placeholder.
- **Magnet prices and conversion costs are judgements.** No public finished-magnet price series was found, so the magnet economics are on a conversion-margin basis.
- **Stockpile cover assumes a one-year disruption.** Its costs (rotation loss, carrying cost) are judgements.
- **The 2035 demand multiplier (1.128) is the central ratio.** The high-demand case slightly understates 2035 demand (14.6 vs 14.9 kt).
- **The consumption-basis US share (15%) is a judgement,** and the floor there does not model downstream motor assembly.
- **Separation (US_REE_SEP) is not modelled as its own capability;** feed risk enters through stress-case survival factors.
