# Battery prices, deployment and emissions: design (draft, 2026-12-16)

Status: **phase 1 built (2026-12-16)**. The code is `R/portfolio/pm_trade.R` and `scripts/61 --trade=<regime>`; the results are in BATTERY_CHAIN.md, "Who pays". The build changed the design in these ways after review:
- **Demand is anchored on today's duties:** demand under regime r = configured × mult(r) / mult(current). A `none` regime is the untariffed comparator.
- **Emissions use segment factors:** EV NMC 0.60, EV LFP 0.75, storage 0.10 Mt/GWh.
- **Social values exclude duties:** social price and social variable cost stay untariffed.
- **A market response is added:** the rise in the counterfactual investment probability × capacity over the configured candidate plants, capped at the 2035 import gap, entered as committed capacity from 2031.
- **Graphite options are re-priced** at the regime's US AAM price (graphite_plants.yml `tariff_*` price scenarios).
- **Revenue counts only direct imports** (cells, LFP CAM and AAM net of what is inside imported cells), over 2027–2052.
- **FEOC/MACR sourcing rules are not yet in.**
- Parameters: `outputs/portfolio/pilot_us/battery_chain/research/price_deployment_parameters.csv`.
- Checked reports: `price_deployment_verification.md`.
- Tags: **[S]** sourced, **[D]** derived, **[J]** judgement.

## The gap

Every battery instrument in the model is paid for by the federal government: CfDs, loans, allied offtake premiums, stockpiles and 45X. Security costs therefore land on the budget, and battery prices never change. Demand is fixed.

Most real US battery security policy is regulatory: tariffs, the foreign-entity sourcing rules attached to 45X and 48E, and domestic-content rules. Buyers pay for these through higher EV and storage prices every year, not only in a cutoff. Higher prices mean less deployment and more emissions. The model cannot yet see that trade-off.

## A finding that matters before any build

The model's plant economics price competing Chinese supply **without US duties**. For example:
- LFP cells: $50/kWh;
- LFP cathode: $8,000/t, "excludes US duties".

Under December 2026 duties, a Chinese LFP storage cell lands at about **$64/kWh**: $48 ex-works × (1 + 28.4% × 0.94 pass-through) + freight [D]. That is about the model's $64.7 CfD strike price. So:

- **The headline cost is the "no tariffs" case.** The $14.8bn federal cost of 80% trusted cells, about $13bn of it LFP, is what taxpayers would pay if buyers faced untariffed Chinese prices.
- **Under today's duties, buyers already pay most of the LFP premium.** The federal CfD cost for LFP cells would fall close to zero. The cost has not gone away: buyers now carry it, and deployment falls.
- **This is the trade-off to make visible:** pay from the budget and keep batteries cheap, or let buyers pay and deploy less.

## Proposed design (phase 1: trade regime as a scenario dimension)

### 1. Trade regimes

A new scenario dimension, `trade`, sets the US duty on Chinese supply at each stage. All rates are ad valorem, with sources in the parameter file.

| Stage | `none` (MFN only) | `current` (Dec 2026) | `excess_capacity` (pending 25 Nov 301) |
|---|---|---|---|
| Lithium carbonate/hydroxide | 3.7% | 28.7% | 48.7% |
| LFP CAM | 3.7% | 41.2% [D] | 61.2% |
| NMC CAM / pCAM | MFN | 301 25% + MFN | +20% |
| Anode graphite (AAM) | 3.7% | 41.2% [D]; no AD/CVD order | 61.2% |
| LFP storage cells (8507.60.0020) | 3.4% | 28.4% | 48.4% |
| EV cells (8507.60.0010) | 3.4% | 30.6% collected (53.4% if 232 applies) | 50.6% |

Two other inputs sit alongside the duties:
- **FEOC/MACR sourcing rules for 45X and 48E** (P.L. 119-21: 60→85% for components, 55→75% for storage) are a separate switch. They raise the cost of credit-eligible supply. The 48E ITC absorbs up to $125/kWh of the non-FEOC premium while it lasts.
- **The forced-labour Section 301 action** (12.5% stacked for China, from 2026-07-24) is under challenge at the Court of International Trade. Its exemption status for graphite and LFP CAM is inferred from collected rates. It is the main uncertainty in the `current` column.

### 2. Price effect at each stage (normal times, no cutoff)

`Δp_s = pass-through (0.94) × τ_s × p_China_s × m_s`
- **τ_s:** the duty on stage s.
- **p_China_s:** the untariffed Chinese price already in the config.
- **m_s:** the import-exposed share of the US market price. It is high for storage LFP cells and LFP CAM. It is low for EV cells, which are 96% NMC/NCA and made mostly in Korean- and Japanese-owned US plants.

Input price changes cascade to cells through the BatPaC intensities already in the config (t CAM, t AAM, t LCE per GWh), giving Δ$/kWh at the cell for NMC and for LFP.

### 3. Deployment response

- **EVs:** %ΔGWh = ε × pass-through to vehicle price × Δ$/kWh_pack × kWh / vehicle price.
  - Values: ε = −2.0 (range −0.9 to −2.8), pass-through 0.9 [J], 89 kWh, $57.1k.
  - This gives about −0.28% of EV GWh per $1/kWh (range −0.07 to −0.51).
  - Medium and heavy-duty vehicles get a separate ε of −0.5 [J].
- **Storage:** %ΔGWh = ε × cell share of turnkey price × %Δcell price.
  - Values: ε = −0.8 short run, −1.5 long run (2030–35), both [J]; cell share 0.30.
- **How lower deployment enters the model:**
  - Lower demand flows into the stage demands, so coverage denominators fall.
  - Committed pipeline capacity does not change.
  - CfD market prices rise by Δp, which lowers CfD fiscal cost.

### 4. New outputs per scenario

- **Affordability:** PV of extra cost paid by buyers, Σ Δp × volume, plus a Harberger triangle on the forgone units. This fills the `afford_pv` slot.
- **Deployment emissions, certain:** forgone GWh × avoided Mt per GWh, each year. This is not conditional on a cutoff.
- **Tariff revenue:** duty × import value. Reported, and optionally netted against fiscal PV.
- **A common climate basis:** transition potential stays conditional on the cutoff. The outputs also show it weighted by a user-chosen annual cutoff probability, so the certain deployment cost and the insurance value can be compared on one scale.

### 5. What this lets the model answer

For a given security floor, the model can compare:
- **budget-funded:** no tariffs, CfDs and offtake;
- **buyer-funded:** current tariffs and FEOC rules;
- **mixes of the two.**

Each comes with federal cost, buyer cost, deployment lost, certain emissions and cutoff insurance side by side.

## Phase 2 (later)

Make tariff levels decision variables:
- discrete levels per stage, with linearised price, deployment and CfD interactions;
- the optimiser chooses the mix of budget and buyer funding under epsilon limits on affordability and emissions.

This needs care: a tariff changes the market price that every CfD is costed against, so it interacts with every CfD. Phase 1 shows whether the effect is large enough to justify it.

## Weak points to carry into results

- **No US estimate exists for how battery cost shocks pass through** to EV or storage prices. The 0.9 used is a judgement anchored on credit pass-through.
- **The EV elasticities come from years when purchase credits existed.** The 30D credit ended on 2025-09-30.
- **Storage elasticities have no econometric basis.** They are judgements anchored on AEO2022 and scenario evidence.
- **The forced-labour 301 annex has not been read** for 2504.10, 3801.10 or 2842.90.
- **Estimates of the US-made vs Chinese storage premium vary about 2.6×:** about $40/kWh turnkey (BNEF) vs about $100 (Modo/Benchmark).
