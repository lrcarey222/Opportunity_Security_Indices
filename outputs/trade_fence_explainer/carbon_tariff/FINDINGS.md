# Findings: the implicit carbon tariff of US tariffs (draft, 5 December 2026)

Main estimate unless stated. 2024 import weights are held fixed, and duty is the statutory or observed rate times
2024 imports. Embodied emissions are cradle to gate: scope 1, scope 2 and upstream scope 3, all GHGs. Method and
caveats: [README.md](README.md). Tables: the `ct_*.csv` files beside this note.

## Headline numbers

- **Embodied emissions.** 2024 US goods imports embodied about **1.95 GtCO2e**: 0.63 kg per dollar, on $3.11tn of
  imports, leaving out HS chapters 98-99.
  - The OECD's own figure for 2022 US gross imports of goods and services is 2.04 Gt. By exporter the two agree within
    -30% to +21% for the big suppliers (China 0.81x, Canada 1.09x, Mexico 1.21x, India 0.70x, Japan 1.04x, Germany
    1.01x); Taiwan is the outlier at 1.49x. The OECD figure is for 2022 trade and includes services, so differences
    are expected.
  - Across intensity variants the total runs from 1.34 Gt (EPA level) to 2.28 Gt (2019 intensities). The pure
    US-technology assumption gives 0.78 Gt: it understates foreign supply chains, China most of all (0.17 vs 0.86
    kg/$).
- **Intensity by supplier group:** trusted partners 0.44 kg/$, nonaligned 0.68, coercive 0.84, China 0.86. The
  explainer's coercive bloc is therefore about twice as carbon-intensive per dollar as the trusted network.

### Duty and implicit carbon tariff

$ of duty per tCO2e embodied. Dec 4 and the proposal exclude AD/CVD; the figure with AD/CVD is in brackets.

| Scenario | Duty ($bn) | Mean rate | All suppliers | Trusted | Nonaligned | Coercive | China |
|---|---|---|---|---|---|---|---|
| 2024 without 232 metals/201 (pre-2018 proxy) | 75 | 2.4% | $39 | $18 | $11 | $101 | $128 |
| 2024 applied | 77 | 2.5% | **$39** | $18 | $11 | $104 | $131 |
| August 2026 observed | 298 | 9.6% | **$153** | $170 | $98 | $224 | $264 |
| 4 Dec 2026 statutory | 309 (318) | 10.0% | **$159** ($164) | $186 | $99 | $226 | $264 |
| USTR 25 Nov proposal, base | 407 (414) | 13.1% | **$209** ($213) | $202 | $117 | $366 | $412 |

Range across intensity variants for all suppliers on 4 December:
- **$136-$231/t** for the main method, the sector-only, EPA-level, CBAM-override and 2019-intensity variants;
- **$399/t** on US-technology intensities.

For 2024 the same ranges are $34-$57/t, and $99/t on US-technology intensities.

## What the numbers say

1. **The 2025-26 tariffs quadrupled the average duty per tonne of embodied carbon,** from about $40 to about $160,
   and the USTR proposal would take it to about $210. That is above the $60/t of the 2025 Clean Competition Act and
   the $25-$75/t IMF price-floor tiers. But it is a flat levy, not a carbon price (point 4).
2. **Per tonne, allies pay more than nonaligned suppliers.**
   - Trusted partners face $186/t against $99/t for nonaligned suppliers. Trusted goods are cleaner per dollar (0.44
     vs 0.68 kg/$) and their mean rate is higher (8.2% vs 6.7%).
   - The highest country figures on 4 December are Germany ($346/t), Israel ($344), France ($298), Italy ($293), the
     UK ($279) and Japan ($275).
   - Lower down are China ($264), Vietnam ($180; $354 under the proposal), Canada ($110), Mexico ($97), India ($91)
     and Taiwan ($91).
   - A carbon-based border measure would rank these the other way round: India, China and Mexico are among the most
     intensive suppliers (1.24, 0.86 and 0.53 kg/$).
3. **No sign of Shapiro's negative US bias at line level in the pre-2018 proxy.**
   - On lines excluding China, the slope of the 2024 MFN-proxy rate on embodied intensity is +$1.7/t pooled and
     +$0.8/t within partner (r = 0.02-0.04): essentially carbon-neutral.
   - Only with one US-technology intensity per product does the sign turn negative: -$8/t, r = -0.03. That is
     Shapiro's direction, but small, because US MFN rates are low. His $85-$120/t is a global figure over industries.
   - Across NAICS-6 industries the 2024 slope is +$4-5/t.
   - The 2018-19 actions were already in the 2024 rates: China's Section 301 and Section 232 metals give the pooled
     2024 slope of +$12/t.
4. **The 2025-26 regime adds a modest carbon gradient.**
   - On 4 December the slope is +$30/t pooled, +$21/t within partner (comparing products), +$33/t within HS6
     (dirtier suppliers of the same product pay more) and +$29/t across NAICS-6 industries. Excluding China, the
     within-partner slope is +$10/t.
   - Under the proposal the pooled slope is +$43/t and the within-HS6 slope +$58/t. The excess-capacity actions are
     aimed at dirtier suppliers.
   - The correlations are weak: weighted r = 0.16, or 0.25 on log intensity.
   - A charge of $30/t on all 1.95 Gt would raise about $58bn, a fifth of the $309bn duty. The rest is a levy
     unrelated to carbon content.
   - The gradient is not robust to the intensity basis: on US-technology intensities it is +$14/t on 4 December and
     -$16/t under the proposal.
5. **Section 232 is where tariffs and carbon line up.**
   - Section 232 metals lines go from $51/t (2024) to $369/t on 4 December; 232 autos and parts from $49 to $270.
   - Imported steel carries 2.0 tCO2e/t on the main estimate (2.6 t on CBAM country defaults). Duty per tonne of steel
     rises from $63 (2024) to $623 (Dec 4), $310 per tCO2e ($216 on the CBAM basis).
   - Aluminium: 4.1 tCO2e/t, $148 to $1,824 duty per tonne, $446 per tCO2e. CBAM direct-only defaults give 2.3 t/t
     and $764 per tCO2e.
   - Cement and nitrogen fertiliser, the other CBAM goods, stay almost untaxed: $1-$7/tCO2e. These are cement from
     Canada, Mexico and Vietnam and fertiliser from Canada and the rest of the world.
6. **Tariff escalation in the electro-industrial stack runs against carbon** (Shapiro's mechanism, within the basket).
   - The clean-technology basket goes from $45/t (2024) to $259/t (Dec 4) and $294/t (proposal).
   - On 4 December, Assembly pays $294/t, Components $203/t, Refining $65/t and Extraction about $1/t, while embodied
     intensity rises upstream: Refining 0.91 kg/$, Assembly 0.60 kg/$.
   - The fossil part of the basket (oil, gas and coal extraction and refining) stays at about $19/t on its
     cradle-to-gate emissions. Counting combustion would add about 1 GtCO2 for crude oil alone, so the implicit carbon
     tariff on fuels is near zero.
   - By technology on 4 December: wind $318/t, grid $294, solar $283, EVs $265, batteries $186. Batteries are the most
     carbon-intensive clean technology per $ (1.26 kg/$) and the least taxed per tonne.

## Caveats in brief

- The weights are static: duty is not revenue, and prohibitive rates on China overstate the actual duty paid.
- Intensities are from 2022 and per dollar. Price levels leak into them, so cheaper suppliers look dirtier.
- Product detail within an industry comes from US relative factors, not exporter technology.
- CBAM defaults are conservative for cement and steel, and direct-only for aluminium.
- Fuel combustion is out of scope.
- Rest-of-world partners (5.8% of imports) use the OECD rest-of-world average.

## What a publishable estimate would need

1. **A product-level multi-regional table** for exporter-specific product detail: EXIOBASE 3.10 (200 products x 49
   regions, 2022) under a licence that allows publication, or a comparable MRIO. Run Shapiro's industry-level
   regression on it as a direct replication.
2. **Physical intensities for the heavy goods.** Use per-tonne, route-specific data beyond CBAM defaults for steel
   (BF-BOF vs EAF by exporter), aluminium (primary vs secondary, grid mix), cement, chemicals and fertilisers. Treat
   Section 232 derivatives on their metal content.
3. **Price harmonisation.** Deflate 2022 output-based intensities to 2024 prices by exporter and sector, or use unit
   values, so that per-$ intensities are not driven by price levels.
4. **Formal uncertainty.** Monte Carlo over the variants and the HS-to-ISIC bridge (check it against the OECD BTDIxE
   conversion keys), with confidence intervals on the slopes (bootstrap clustered by HS6 and partner).
5. **Behavioural weights.** Re-weight with August 2026 trade, or a gravity response, to separate the tariff schedule
   from realised duty.
6. **A decision on scope:** whether fuels' combustion emissions belong in an implicit-carbon-tariff measure (a fuel
   tax view) or not (the CBAM and CCA view). Report both.
7. **Legal checks.** Confirm whether the CBAM workbook values include the mark-up in the consolidated 2025/2621 text.
   Confirm the CCA 2025 price and the FPFA 2025 product list from the bill texts.
