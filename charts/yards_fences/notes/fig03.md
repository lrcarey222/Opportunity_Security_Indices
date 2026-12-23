# Figure 3: Cooperation versus new productive capacity

## Charts

| id | version | headline | status |
|---|---|---|---|
| `fig03a_coordination_vs_capacity` | A (main) | Coordinating trade closes some supply gaps; magnets, batteries and solar need new capacity | Requires targeted validation |
| `fig03b_trade_vs_production_constrained` | B (technical box / appendix) | Trade data alone overstate what partners can supply in wafers, cobalt and lithium ores | Requires targeted validation |

**3A caption.** Coverage of the 64-economy trusted network's traded demand after a full stop of Chinese exports (AIB
headline scenario: `china_100`, hold, reallocation, production-constrained). Grey: supply from other countries that
continues unchanged (AIB state A, `static_coverage`). Light blue: observed 2024 relationships grow, up to 2x (B - A).
Dark blue: new relationships (`coordination_dividend`, C - B). Orange: residual gap (1 - C). Ten nodes are grouped by the
AIB's own classification thresholds: exposure < 15% ("little exposure"); residual gap >= 10% ("capacity"); otherwise
"coordination". Nodes marked * have credible production data, so only listed producers may expand.

**3B caption.** The same scenario for the 18 nodes with credible production or capacity data. Each node has three
markers: coverage before adaptation (grey); after reallocation using trade data only (hollow); and after reallocation
where production data decide who can expand (filled). Labels show the difference where it is 3 points or more.

**Source note (both).** Source: NEIS Center Allied Industrial Base model (OSI), UN Comtrade 2024 bilateral trade, IEA
and GCIM production and capacity shares.

## Finding

- **Key finding.** The AIB optimizes 74 nodes under the headline China shock:
  - 24 have little exposure to China.
  - 8 have a gap that trade reallocation closes, or brings below 10%.
  - 42 keep a residual gap of 10% or more, even when any non-Chinese exporter may redirect its observed exports to the network.

  For magnets, anode graphite, Li-ion cells and PV modules, reallocation recovers about 1 point against 53-65 points
  lost. Coordination is not the binding constraint there; capacity is. For overhead conductors (+20 points), wind
  towers (+17) and transformers (+11, 6% gap left), redirecting existing and new partners' exports closes all or most
  of the gap.
- **Why it matters.** It supports the paper's point that the small-yard remedy differs by node: coordination and
  offtake arrangements for the first group, new productive capacity (finance, hosts) for the second.
- **Reinforces / qualifies / challenges.** *Reinforces with qualifications.*
  - Coordination fixes few exposed nodes. Only 4 exposed nodes gain 5 or more points from new relationships, and
    exposed nodes with a capacity gap far outnumber those coordination closes (42 vs 8).
  - The grid "coordination" cases depend on the data vintage. They are coordination cases in the 2024-trade posture
    run but keep 15-19% gaps in the Explorer's current-trade run (see Discrepancies).
  - All recovered supply is diversion from buyers outside the network, not spare capacity. Coordination would mean
    outbidding third countries.
- **Strongest example.** Rare-earth permanent magnets: 65% exposure, coordination adds 1 point, 64% of traded demand
  stays uncovered under every variant (hold/release, trade-only/production-constrained). Contrast: overhead conductors,
  20% exposure, fully recovered.
- **3B.** The physical rule matters only where an HS code mixes products or carries re-exports:
  - wafers (19 points; semiconductor wafers share HS 3818.00);
  - cobalt intermediates (13 points) and lithium minerals (9 points);
  - rare-earth oxides and polysilicon (4 points each).

  For cells, modules, solar cells, anode graphite and lithium chemicals, both methods agree that reallocation recovers
  almost nothing, so the capacity verdict in 3A does not depend on the production rule.

## Method

- **Inputs** (logged with md5 in `data/inputs_used/fig03.csv`):
  - `posture_outputs/aib/allied_trade_stress_test.csv`: AIB run of the canonical posture rebuild, main c1bbb369,
    2026-12-05; 2024 Comtrade; 64-economy scope.
  - `posture_outputs/aib/aib_node_classification.csv`.
  - `aib_current/allied_trade_stress_test.csv`: Explorer bundle, current trade, Nov 2026; used only for the
    discrepancy check.
  - `repo/config/aib.yml`: thresholds and headline settings, asserted in the script.
- **Scenario** (docs/aib_methodology.md section 5; R/aib):
  - Coalition / demand scope: the 64-economy trusted network (`demand_scope = coalition`, 31 core + 28 partner + 5
    treat-as-allied). Only its traded demand is restored.
  - Disrupted supplier: China, with Hong Kong and Macao re-exports (`trade.reexport_hubs`), losing 100% of its exports
    (`china_100`).
  - Disruption assumption: `hold`. China keeps buying, so third countries' sales to China stay with China.
  - Supply scenario: `reallocation`. Candidate exporters may redirect observed exports from buyers outside the scope.
  - Candidate partners: global (any economy except China with >= USD 1m and >= 0.05% of world exports in the node),
    not only trusted partners.
  - Demand denominator: the scope's observed 2024 imports of the node's HS6 codes (USD, importer-reported, CIF/FOB
    adjusted). Domestic production consumed at home is outside the model.
  - Time horizon: none. A static one-year (2024) reallocation, not a time path.
  - "Production constrained" means: where IEA/GCIM production or capacity shares cover >= 80% of world output,
    exporters the data do not list as producers keep their current shipments but cannot expand or redirect. Shares are
    not converted to trade values. "Trade only" lets every candidate's observed exports bound its supply.
  - States: A static; B existing relationships only, each at most 2x its observed size
    (`existing_relationship_growth`); C any candidate to any importer. `coordination_dividend` = C - B (AIB
    definition). The chart's "existing partners ship more" = B - A. The four segments sum to 1, and the script asserts
    this identity.
- **Selection (3A).** Each SPEC candidate that the AIB models as a node:
  - rare-earth separation -> `rare-earth-oxides-and-compounds`;
  - permanent magnets;
  - anode -> `synthetic-graphite-anode-grade`;
  - Li-ion cells & packs;
  - solar modules;
  - grid equipment -> transformers;
  - nuclear fuel cycle -> uranium conversion & enrichment.

  Added to cover all three outcomes: grain-oriented electrical steel (the transformer input, a capacity case), and
  overhead conductors and wind towers (the two exposed nodes with the largest recovery). Cathode materials and wafers
  are in 3B, where their mode contrast matters. The examples span resilient (1), coordination (3) and capacity (6)
  cases. They are not chosen as the worst cases: transformers sit in the coordination group despite their prominence
  as a supply concern.
- **3B.** Every node where `physically_constrained` is TRUE (18), showing optimized coverage under both supply modes,
  sorted by the difference.
- **New calculations.** None beyond differences of AIB coverage states and the grouping by AIB thresholds
  (`classification.low_exposure` 0.15, `build_gap` 0.10).

## Caveats

- **Recovered supply is not spare capacity.** It is reallocation of observed exports. Under hold, all of it is
  diversion from buyers outside the 64 economies (`optimized_diversion` equals the recovered share).
- **Traded demand only.** Coverage omits domestic production consumed at home.
- **Not a forecast.** There is no time horizon, and gaps are model results, not shortage forecasts.
- **Hold vs release.** Under the release sensitivity (China also stops buying), the rare-earth oxides gap falls from
  38% to 11% and cathode materials from 36% to 0%. Magnets, anode graphite, Li-ion cells and PV modules keep gaps of
  52% or more, so their capacity verdict is robust; the rare-earth-oxide and cathode verdicts depend on the hold
  assumption.
- **Growth bound.** The split between "existing partners ship more" and "new relationships" depends on the 2x growth
  bound (`allied_trade_growth_sensitivity.csv`; overhead conductors are COORDINATE under one of the four tested bounds,
  the tightest by row order, and LOW INTERVENTION under the other three). Their sum, and the gap, do not.
- **AIB classes vs chart groups.** The AIB class of the three "coordination" nodes is LOW INTERVENTION, because
  existing relationships already restore >= 90%. The chart's group is a description of the bars, not a new class.
- **Rare-earth oxides.** The HS code mixes concentrates and separated oxides. China holds 84% of rare-earth refining
  against 16% of 2846.90 exports (docs/aib_methodology.md section 4), so trade exposure understates dependence.
- **Uranium.** The shock tests China only. It says nothing about Russian enrichment supply, and HS codes do not separate
  LEU from HALEU. The "little exposure" result must not be read as fuel-cycle security.
- **Data quality.** Several nodes are "Usable with caution": wind towers, rare-earth oxides, anode graphite, PV
  modules, wafers, cathodes.
- **3B scope.** The physical rule decides who can supply, not how much. Exposure is still trade-measured, so
  polysilicon dependence embodied in wafers and cells is not captured.

## Discrepancies

- **Posture run vs Explorer.** The posture run (2024 trade) and the Explorer's current-trade run (Nov 2026) disagree on
  the grid nodes. In the Explorer run, transformers (17% gap), overhead conductors (19%) and wind towers (15%) all keep
  gaps above the 10% build threshold and would fall in the capacity group. Exposure is also higher there (23-33% vs
  17-20%). The coordination group of 3A is therefore vintage-sensitive. Recorded, not resolved; the figure uses the
  pinned posture run (PLAN.md).
- **Paper vs OSI on transformers.** The paper treats large power transformers as a capacity constraint. OSI treats them
  as low exposure to China in traded value: 17% exposure, mostly recoverable by trade. Both can hold, because the AIB
  measures Chinese supply risk, not domestic lead times or non-Chinese capacity limits. The HS code also mixes all
  transformer sizes, not only LPTs.
- **Grain-oriented electrical steel.** The transformer input is a capacity case (28% gap), with Russia among the
  large non-Chinese exporters (methodology section 7).
- **Wafers.** The AIB wafer node mixes solar and semiconductor wafers under HS 3818.00. The node's resilience is an
  artefact under trade-only (93% coverage) and disappears with GCIM capacity (75%). The paper should cite the
  production-constrained figure.

## QC

- Every bar segment and number in 3A is computed from the stress-test row for the node (filter: subsector, china_100,
  hold, reallocation, production_constrained; one row per node, asserted). The script asserts that the segments sum to
  1 (tolerance 1e-6).
- Printed values were checked against an independent read of the CSV (scratch script):
  - magnets: static 0.350, optimized 0.363, gap 0.637;
  - Li-ion: static 0.389, gap 0.603;
  - PV modules: static 0.466, gap 0.528;
  - transformers: static 0.829, existing 0.930, optimized 0.939, gap 0.061;
  - overhead conductors: static 0.798, existing 0.907, optimized 1.000;
  - wind towers: static 0.832, existing 0.933, optimized 1.000;
  - GOES: static 0.651, existing 0.716, gap 0.284;
  - rare-earth oxides: static 0.601, gap 0.382;
  - anode graphite: static 0.368, gap 0.622;
  - uranium: static 0.978, optimized 1.000.

  These match the methodology doc's validation table (magnets 36.3% / 63.7%, oxides 61.8% / 38.2%, anode 37.8% /
  62.2%, wafers 74.5% / 25.5%; trade-only wafers 93.4%).
- 3B differences come from the same filter with `supply_constraint` = trade_only. Labels are rounded points: wafers
  18.9 -> 19, cobalt 12.5 -> 13, lithium minerals 9.2 -> 9, oxides 4.4 -> 4, polysilicon 4.2 -> 4.
- Group counts (24 / 8 / 42 of 74) and the count of exposed nodes with a dividend >= 5 points (4) are printed by the
  script.
- The release-sensitivity caveat numbers are computed in the script, not typed.
- Both grounds were inspected at 6.5 in: no clipped or overlapping text; the column headers sit inside the card margin.

## Status

Requires targeted validation. The model numbers reproduce, but the coordination group is vintage-sensitive (see
Discrepancies) and the rare-earth-oxide verdict depends on the hold semantics. Validate the grid-node results against
the current-trade run before publication, or state the vintage in the caption.

## Placement

3A: small yard, after the vulnerability-remediation discussion. 3B: technical box or appendix (why trade data alone
are not enough).
