# Graphite pilot: cost of trusted-supply floors (first optimiser run, 2026-12-11)

**PROVISIONAL.** This is the first run of the portfolio optimiser on empirically derived graphite inputs. The package parameters rest on judgement inputs (`[J]` in `config/portfolio/pilot_us/graphite_plants.yml`) and on **illustrative** investment-response parameters. The results show the shape and order of magnitude of the trade-offs. They are not a budget estimate.

> **2026-12-12 correction.** 45X now follows current law (P.L. 119-21: 10% of costs at full rate to 2029, phased down 2030–32, about 3.5 full-year equivalents). The tax cost is now counted only for those years, not for the 15-year CfD. All `pilot_graphite_*` datasets were rebuilt and rerun, and their costs fell by 2–4%. For example, 80% by 2035 with central learning and allied access went from $23.4bn to $22.8bn; G80_2035 without learning went from $28.7bn to $27.8bn. The tables below keep the earlier values; `outputs/portfolio/pilot_graphite_*/scenario_summary.csv` has the current ones.

> **2026-12-22 correction.** Four changes in the shared plant builder raise graphite costs: a contract now pays its price for 15 years, not the plant's whole life; plants started together no longer share learning (later plants learn through a second wave); 45X follows the calendar from each plant's first year of production; and additionality is measured against no programme. Only the four `_learn-central_allied-central` datasets the battery chain reads were rebuilt. The tables below, and the other `pilot_graphite_*` datasets and outputs, predate this. The first synthetic plant's strike is now about $12,900/t and the first natural plant's about $7,800/t.

## Set-up

- **Question.** What is the minimum federal cost (PV, 3%) of keeping a share of US cell-plant anode-graphite demand supplied if China's supply is cut off, by 2030 or by 2035?
- **Demand.** 546 kt/yr in 2030 and 684 kt/yr in 2035 (central; [GRAPHITE_INPUTS.md](GRAPHITE_INPUTS.md)).
- **Trusted supply that survives a cutoff.** 14.7 kt domestic (IEA) plus 73.8 kt of non-China imports (2024; an upper bound, since the codes include non-battery graphite).
- **Options.** Each is a programme of identical plants. The model chooses how many plants and the start year. Plants take 3 years to build and 3 to ramp, and run for 20 years.

| Option | Strike / design | Expected cost (per plant or tranche) |
|---|---|---|
| `GRA_SYN_CFD` | DOE loan + 15-yr contract-for-difference at **$12,240/t**, the strike at which sponsors invest with 90% probability | ~$187m/yr CfD per 31.5 kt plant at China parity |
| `GRA_NAT_CFD` | Same design at **$7,660/t** | ~$89m/yr per 33.75 kt plant. Capped at 4 plants (~100 kt/yr) by trusted mined-flake feedstock [J] |
| `GRA_*_LPO`, `GRA_*_GRANT` | Loan or 30% grant without a CfD | Nearly zero capacity: <0.01 kt per plant |
| `GRA_ALLY_OFFTAKE` | Reserve allied (JPN/KOR/EU) anode output | $1,500/t premium, up to 80 kt [J, illustrative] |

- **Fiscal cost** is budget-scored and covers the CfD payments, 45X on the extra output, loan subsidy cost at the observed 7.8% rate, and administration. Loan face value is reported separately.
- **The horizon runs to 2052,** so every 15-year CfD is counted in full.
- **Institutional rule.** A CfD needs **incremental** institutional reform (new authority); loans, grants and offtake need only existing authority.

Generated datasets: `config/portfolio/pilot_graphite_*`, built by `scripts/59_build_portfolio_graphite_dataset.R`. Scenarios: `config/portfolio/scenarios_pilot_graphite_*.yml`. Outputs: `outputs/portfolio/pilot_graphite_*`.

## Results: minimum federal cost by floor

Central case (US price = China parity, $4,000/t; natural capped at 4 plants):

| Floor | 2030 | 2035 |
|---|---|---|
| 25% | **$0.6bn** PV: allied offtake only (~48 kt) | **$1.6bn**: 1 natural CfD plant + allied offtake |
| 50% | **$25.3bn** PV ($33.9bn nominal): 4 natural + 9.5 synthetic CfD plants, all started 2027, + 80 kt allied | **$11.3bn** ($16.5bn nominal): 4 natural + 3.4 synthetic, started 2030, + allied |
| 80% | **Infeasible.** Shortfall 122 kt, or 22% of demand: the maximum reachable is about **58% trusted** | **$28.7bn** PV ($42.1bn nominal; $8.9bn loan face): 4 natural + 12.4 synthetic CfD plants started 2030, + 80 kt allied |

Sensitivities on the 80% floor in 2035:

| Variant | Result |
|---|---|
| US price $6,000/t, protected by tariffs or FEOC rules | **$21.6bn** PV. Federal cost falls about 25%, because buyers pay the premium. National cost barely changes (−$21.9bn vs −$23.3bn net value): the premium is a transfer, not a saving |
| Natural feedstock cap at 8 plants instead of 4 | **$24.3bn**: 8 natural + 8.1 synthetic. 2030 can then reach about 64% trusted (shortfall 16%) |
| Domestic only (no allied offtake) | Infeasible by 3% of demand at the 4-plant natural cap; **$30.2bn** at the 8-plant cap |
| Existing authorities only (no CfD) | **Infeasible.** Shortfall 55% of demand: without new authority only about 25% trusted is reachable, through allied offtake |

## What this says

1. **The minimum-cost package for a high floor is a long-term price instrument.** It is a CfD or equivalent price guarantee, plus DOE loans, plus allied offtake. Loans and grants alone deliver almost nothing: the plants' problem is the price gap, not access to capital. Every feasible 50% and 80% portfolio uses CfDs; none uses the loan-only or grant-only packages.
2. **80% by 2030 is not reachable on any budget.** Build and ramp times cap 2030 at about 58–64% trusted. 80% by 2035 is reachable at roughly **$22–29bn PV of federal cost**, or $32–42bn nominal over 15-year contracts, depending on the US price premium and feedstock.
3. **Cost rises steeply above about 25%.** Up to 25%, allied offtake and one natural plant cover the floor for about $1–2bn. Beyond that, each extra ~25 kt of output needs another synthetic plant, at about $1.9bn (started 2030) to $2.1bn (started 2027) PV of federal support. From 25% to 50% to 80% in 2035, cost goes roughly $1.6bn → $11bn → $29bn.
4. **Timing matters a great deal.** A 50% floor by 2030 costs about twice as much as by 2035 ($25bn vs $11bn PV). The earlier date needs about 13.5 plants started in 2027 to make up for ramp time, against about 7.4 plants for 2035.
5. **New authority is a binding constraint.** Under existing authorities (loans, grants, offtake), the floor tops out at about 25%. Any higher target needs Congress or a new financing instrument for long-term price guarantees.
6. **Allied cooperation is cheap and always selected,** but it is small (capped at 80 kt [J]) and rests on an assumed premium. Without it, 80% by 2035 fails narrowly at the 4-plant natural cap.
7. **National economic cost is large either way.** Net national value (at import parity, before security benefit) is −$20bn to −$23bn for an 80% floor by 2035. That is the price of the security objective, and NEIS has to judge whether it is worth paying.

## Caveats

- **Investment response is illustrative.** The CfD strikes ($12,240 and $7,660/t) are the prices at which the illustrative response gives a 90% chance of investment. With a different response, strikes and costs shift roughly in proportion to the gap above break-even. For reference, break-even is $9,100/t (synthetic) and $6,300/t (natural).
- **Plant build rate is not capped.** The model allows about 13 plants to start in the same year. Real construction, equipment and workforce limits would make high-floor 2030 scenarios harder still.
- **The natural feedstock cap and the allied offtake cap and premium are judgements**, and they move the results (see the sensitivities).
- **Synthetic plant inputs** come from one company's public eligible-investment figure, which includes expansion infrastructure; synthetic opex is a judgement.
- **Demand uses central values;** the 2035 demand band is 367–974 kt.
- **Non-China imports (73.8 kt) are treated as trusted,** and they may include non-battery graphite and China-owned capacity.
- **Fractional plant counts** are programme sizes, not literal plants.

## Learning-by-doing and allied co-investment (added 2026-12-11)

Two features were added to the graphite model and the floors re-run. Both are **provisional** and rest on judgement inputs.

**Learning-by-doing** (`learning_cases` in `graphite_plants.yml`; `scripts/59 --learning=`) works through two channels:

| Channel | How it works | Central case | High case |
|---|---|---|---|
| **Across plants** | The k-th plant of a programme has capex and variable opex equal to the first plant's × k^b. Its contract-for-difference (CfD) strike and support cost are recomputed. Later plants are cheaper, so plants are whole and built in order (integer tranches, `tranche_cost_mult`). | b = −0.113: the Evidence Base battery-cell learning elasticity (Barwick et al.), **transferred to anode material as a judgement**. The 15th synthetic plant's strike falls from $11,800 to $9,000/t | b = −0.2: the 15th plant's strike is $7,100/t |
| **Within a plant** | Variable opex falls each operating year for five years | 3%/yr | 5%/yr |

**Allied co-investment** (`allied_jv`; `scripts/59 --allied=low|central|high`). *The judgement-based allied numbers in this section are superseded by the data-based update in the next section.* New partner plants are co-funded by the US:
- **Synthetic, Korea/Japan producer:** capex ×0.7, opex ×0.85, 2-year build, up to 6 plants [J].
- **Natural AAM, Canada:** capex ×0.9, opex ×0.95, up to 3 plants [J].
- **Funding and delivery:** the US pays 50% of the support. No US 45X applies abroad. 90% of US-contracted output is assumed delivered in a crisis [J]. Cross-plant learning in these plants accrues to the partner, so it is **not** applied.

Allied **demand growth** sets how much partner output the US can claim:

| Allied demand case | US share of JV output | Offtake cap |
|---|---|---|
| Low | 70% | 160 kt |
| Central | 50% | 80 kt |
| High | 30% | 40 kt |

**US support per US-secured tonne, first plant (central learning; $ per tonne-year, CfD + 45X):**

| Option | Low allied demand | Central | High |
|---|---|---|---|
| Domestic synthetic CfD | 8,260 (falling to ~5,300 by the 15th plant) | same | same |
| Domestic natural CfD | 3,680 | same | same |
| Allied synthetic JV | **3,640** | **5,100** | **8,490** |
| Allied natural JV | **2,060** | **2,890** | **4,810** |
| Allied offtake of existing output | 1,500 [J] | 1,500 | 1,500 |

**Minimum federal cost of the floors (PV, $bn; US price at China parity):**

| Case | 50% by 2030 | 80% by 2030 | 50% by 2035 | 80% by 2035 |
|---|---|---|---|---|
| Base (no learning, offtake only) | 25.3 | infeasible (58% max) | 11.3 | **28.7** |
| Learning, central | 20.0 | infeasible | 10.2 | **21.8** |
| Learning, high | 16.2 | infeasible | 8.8 | **17.2** |
| Allied co-investment (central demand), no learning | 13.4 | infeasible (69% max) | 8.6 | **25.6** |
| Learning central + allied, low allied demand | 3.0 | **24.8 (feasible)** | 4.5 | **14.9** |
| Learning central + allied, central allied demand | 12.6 | infeasible (69% max) | 7.4 | **20.6** |
| Learning central + allied, high allied demand | 24.4 | infeasible | 11.5 | **23.0** |

**What it says:**
1. **Learning lowers the cost of high floors by about a quarter (central) to 40% (high)** at 80% by 2035: $28.7bn falls to $21.8bn or $17.2bn. It barely changes low floors, which use one or two plants. It does not make 2030 feasible, because the constraint there is build and ramp time.
2. **Learning favours concentrating synthetic production at home.** With learning, the optimiser adds domestic synthetic plants (11 at 80% by 2035) instead of the allied synthetic JV under central allied demand. Each extra US plant gets cheaper, while allied plants do not build US learning.
3. **Allied money is most effective when allied demand is low and for near-term targets.**
   - With low allied demand, allied offtake plus co-investment cut the 50%-by-2030 cost from $20bn to **$3bn**, and make **80% by 2030 feasible** ($24.8bn). That is the only case where 2030 reaches 80%.
   - Under central demand, allied plants are chosen mainly for the 2030 and 50% targets.
   - Under high allied demand, the allied synthetic JV costs more per US-secured tonne than a domestic plant, and the model mostly builds at home.
4. **Allied natural-graphite processing is the most cost-effective option** at every allied-demand level ($2,000–4,800/t). It is selected in almost every floor scenario.
5. **The allied value depends on its scale assumptions:** the offtake cap and premium, the JV cost advantage, and partner willingness (plant caps). Those are the most valuable things to pin down with partner data.

**Additional caveats:**
- Learning rates for anode material are a transfer from cell manufacturing.
- Allied JV cost advantages and plant caps are illustrative.
- Crisis survival of allied output (0.9) is a judgement; the "disruption of a trusted supplier" stress case is not yet run for graphite.
- The 80%-by-2035 domestic-only case stays infeasible under every learning case, because the binding limit is the trusted natural feedstock cap.

## Allied update: replacing the judgements with data (2026-12-12)

**Trusted allies are short of graphite themselves.** Source: `outputs/portfolio/pilot_us/graphite/allied_graphite_balance.csv`, built by `scripts/57` and `pm_partner_balance()`. It compares IEA battery-grade graphite supply by country with each partner's own cell-plant demand. Demand is GCIM cell capacity × completion × utilisation × 931 t/GWh, central case.

| | 2030 | 2035 |
|---|---|---|
| Allied supply (Japan, Korea, Germany, "rest of world") | 222 kt | 305 kt |
| Allied own demand (Japan, Korea, EU, UK, Norway, Canada) | 472 kt | 638 kt |
| **Allied balance** | **−250 kt** | **−333 kt** |
| Japan's surplus (the only one) | 129 kt | 139 kt |
| US pro-rata claim on the pooled trusted supply | 119 kt | 158 kt |
| US claim beyond 2024 non-China imports (74 kt) | **45 kt** | **84 kt** |

- **Ownership screen** (CM-FDI): anode capacity in Indonesia (BTR, two completed plants), Morocco (BTR, Shinzoom) and Malaysia (Putailai) is Chinese-owned. It stays outside the trusted pool.
- **"Rest of world" supply is assumed trusted** but is not checked.
- **Allied plant costs** (public studies):
  - Canada natural AAM is *dearer* than the US plant. NMG Bécancour's 2025 updated feasibility study gives US$911m for 44,100 tpa, about $20.7k per tonne of annual capacity, against about $13.2k for Syrah Vidalia. Capex multiplier: 1.57.
  - No allied synthetic AAM cost data was found. Synthetic is assumed to cost the same as in the US, with 10% lower opex [J].
  - Vianode's Ontario synthetic plant (35 kt initial, 150 kt full) is seeking a new funding partner.
- **Allied premium:** NMG's study assumes US$9,350–10,400/t for non-China anode material, about **$5,500/t above China parity**. That replaces the $1,500/t judgement.

**Data-based access cases** (`demand_scenarios` in `graphite_plants.yml`):

| Case | Extra allied offtake for the US | Premium | US share of JV output |
|---|---|---|---|
| Low allied demand: the US outbids for Japan's surplus | 130 kt | $6,500/t [J] | 70% |
| Central: pro-rata sharing | 45 kt, plus 39 kt from 2032 | $5,500/t | 50% |
| High: allies supply themselves first | 0 | n/a | 30% |

**Minimum federal cost, central learning (PV, $bn):**

| Case | 25% by 2035 | 50% by 2030 | 80% by 2030 | 50% by 2035 | 80% by 2035 |
|---|---|---|---|---|---|
| Learning, original allied assumption (80 kt at $1,500/t, no JVs) | 1.5 | 20.0 | infeasible | 10.2 | 21.8 |
| Data: low allied demand | 2.8 | 12.2 | **40.1** | 10.1 | 23.0 |
| Data: central (pro-rata) | 2.7 | 24.2 | infeasible (62% max) | 11.1 | 23.4 |
| Data: high (allies first) | 2.9 | infeasible (49% max) | infeasible | 13.6 | 25.7 |

*No-learning, central-access data case: 80% by 2035 costs $29.7bn (vs $28.7bn under the original assumption).*

**What changed:**
1. **Allies can supply much less, and at a higher price, than assumed.** Correcting the premium from $1,500 to $5,500/t, and the cap to the data-based pro-rata share, makes low floors more expensive: 25% by 2035 rises from about $1.5bn to $2.7–2.9bn. It moves 80% by 2035 only modestly ($21.8bn → $23.0–25.7bn), because high floors are dominated by domestic CfD plants anyway.
2. **Allied co-investment is no longer clearly cheaper than building at home.** Canadian natural processing costs more than Vidalia, and allied synthetic has no documented cost edge. The optimiser still uses allied plants for **early targets**: they need no US 45X, the partner pays half, and they build faster.
3. **80% by 2030 is reachable only if the US outbids its allies for Japan's surplus,** at about **$40bn**. Under pro-rata sharing it tops out at about 62%. If allies supply themselves first, even **50% by 2030 is infeasible**.
4. **The policy conclusion holds and sharpens.** A high trusted-supply floor for US graphite is mainly a *domestic* build-out problem financed by long-term price guarantees. Allied supply is scarce because allies face the same shortage. **Allied cooperation is most valuable as joint demand and supply planning:** pooling and sharing during disruption, and co-investment for early targets. It is less valuable as a cheap source of spare output, because there isn't any.

**Remaining caveats:**
- "Rest of world" trusted supply is unverified.
- The partner-demand utilisation and completion assumptions mirror the US ones.
- The allied synthetic cost is still a judgement.
- The synthetic programme hits its 15-plant cap in the high-allied-demand 80% case.
