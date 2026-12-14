# Graphite pilot: decisions needed from NEIS

The portfolio model can be calibrated for battery-grade graphite (`US_GRAPHITE`) only after NEIS makes the judgement calls below. Each one changes what the model selects. None can be read from data, and the model will not guess them. The data behind the numbers here is in [GRAPHITE_INPUTS.md](GRAPHITE_INPUTS.md).

## 1. Resilience floor: how much US cell-plant graphite demand must be met in a disruption?

The floor is the share of US cell-plant anode demand that must still be supplied if adversary supply is cut off. It is the model's main security requirement for graphite.

To show the scale of the choice, here is **2030 central demand (546 kt)** against trusted supply that survives a China cutoff:
- **Domestic:** 14.7 kt (IEA projection), or about 29 kt if GCIM's under-construction 14.5 kt is completed.
- **Non-China imports:** 74 kt in 2024 across the three HS codes. This is an upper bound for battery-grade material, since the codes include non-battery graphite.

| Floor | Required in 2030 | Trusted supply (89–103 kt) | Additional trusted capacity needed |
|---|---|---|---|
| 25% | 137 kt | 89–103 kt | about 34–48 kt |
| 50% | 273 kt | 89–103 kt | about 170–184 kt |
| 75% | 410 kt | 89–103 kt | about 307–321 kt |

This table is arithmetic to frame the decision, not a model result. It ignores ramp-up, partner disruption and the demand band: 2030 demand could be 281–888 kt.

**Decision:** the floor value, and the year it must hold (2030, 2033 or 2036). It could be set as a range for the model to cost; the cost-of-resilience frontier then shows the price of each step.

## 2. Which disruptions to stress

| Case | What it means in the model | Default |
|---|---|---|
| China cutoff | Adversary supply survives at 0 | Yes |
| Partial China restriction | Adversary supply survives at 0.5 (like AIB `china_50`) | Suggested |
| China cutoff that also hits China-owned capacity in partner countries | Partner supply from China-owned plants (Indonesia, Morocco to check) survives at a low share | Needs the ownership data first |
| Trusted-partner outage | One trusted supplier (for example Canada, Korea or Japan) offline | Optional |

**Decision:** which cases the floor must hold under. No probabilities are needed: the model requires the floor under every case chosen.

## 3. Adversary definition

The default treats only China as adversary for graphite. **Decision:** keep China only, or add others. Russia is not a material supplier here. Also decide whether China-owned capacity abroad counts as adversary, which would need ownership data that the repo does not yet have.

## 4. Review of the judgement inputs in the demand estimate

`config/portfolio/pilot_us/graphite_demand.yml` holds four choices that NEIS should accept or replace:
- **Utilisation of US cell plants:** 0.4/0.5/0.65 in 2025, rising to 0.6/0.75/0.85 by 2035. The 2025 values sit below an IEA-based upper bound of about 0.79.
- **Pipeline completion:** 50–100% of under-construction and 0–80% of announced cell capacity online by 2030–2035.
- **Graphite intensity:** 931 t/GWh central (745–1,024), from BatPaC 6.0 by chemistry at an 80% nickel / 20% LFP mix held constant.
- **Demand definition:** feedstock for US cell plants, not graphite embedded in imported cells.

## 5. Candidate interventions to keep or drop

The pilot list (`config/portfolio/pilot_us/interventions_curated.csv`) has six graphite packages:
- `US_GRA_LPO`: loan guarantee plus production incentive
- `US_GRA_PF`: price floor plus offtake
- `US_GRA_FEED`: feedstock qualification
- `US_GRA_IDN`: partner plant
- `US_GRA_JPN`: Japan joint venture
- `US_GRA_TARIFF`: gated tariff and FEOC rules

**Decision:** whether this is the right candidate set, and whether a natural-graphite partner option should be added. GCIM shows 558 kt/yr of mined capacity in Mozambique and 164 kt in Madagascar, but that supply needs processing outside China to become anode-grade.

## What happens after these decisions

Provisional plant economics are in [GRAPHITE_ECONOMICS.md](GRAPHITE_ECONOMICS.md). A US synthetic plant needs about $4,100/t, and a natural AAM plant about $2,000/t, of security value to break even for the nation. That is the price of the floor per tonne of domestic output. Once those package values are promoted into the intervention table, the model can run its first calibrated graphite scenarios: the minimum fiscal cost of each floor, and which package mix delivers it.
