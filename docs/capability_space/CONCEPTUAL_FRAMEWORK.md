# Conceptual framework

The module keeps six concepts apart. Every indicator in `tables/indicators.csv` declares which one it measures (`concept_dimension`). It also says, in `does_not_measure`, what it is commonly mistaken for.

| Concept | Meaning here | Typical evidence | Common confusion avoided |
|---|---|---|---|
| **Industrial activity** | Observable economic activity: production, employment, exports, installed capacity, investment. | BEA gross output, CES employment, CBP establishments, trade flows, capacity | Activity is not capability. A plant can run imported equipment under foreign process recipes. |
| **Industrial capability** | Accumulated knowledge, skills, routines, equipment, infrastructure and institutional relationships that let an economy or firm perform a productive function. | Indirect only: occupational composition, O*NET knowledge profiles, patents by CPC, equipment-making presence, ramp and learning records, supplier networks | Employment is not capability. Capacity is not technological capability. Patent counts are not innovation quality. |
| **Industrial performance** | How efficiently, reliably and competitively an activity is performed: cost, quality, yield, hours per unit, ramp speed. | Hours per vehicle, scrap and yield, warranty, cost curves | Engineering-model estimates (BatPaC) are kept separate from observed performance (`evidence_type`). |
| **Productivity** | Output relative to inputs: labour productivity, capital productivity, multifactor/total factor productivity, physical measures. | BLS industry LP/TFP, NBER-CES TFP, BEA real value added per hour | Labour productivity is not MFP. Automation can raise LP without raising MFP. |
| **Economic value** | Contribution of a capability to value creation, downstream productivity, innovation, spillovers, welfare and future opportunities. | Evidence Base findings linked through `relationship_links` | Industry productivity does not establish the social value of preserving the industry. Private value is not social value. |
| **Economic security** | Contribution to resilience, reliable access, strategic autonomy and lower disruption risk. | Out of scope for measurement here. Linked to the AIB's existing security measures. | Strategic importance is not evidence of a market failure. Capability value is not evidence that domestic production is the cheapest way to secure it. |

## How capabilities are evidenced

Capabilities are latent. The module never assigns a capability "score". It records:

1. **Definitions** (the registry), each with a parent family and a technology-independent id.
2. **Requirements**: which activities draw on which capabilities (`capability_applications`). Each requirement carries its nature, an essential, complementary or substitutable rating, an ICE/EV relation hypothesis, its evidence, a basis and a confidence.
3. **Signatures**: classification codes through which a capability leaves traces in data (`capability_concordances`: SOC occupations, O*NET elements, CPC patent groups, NAICS industries). Curated links are marked `inferred`. Computed similarity links carry a `score` and a method.
4. **Observations** at their native statistical granularity (`observations/*.csv.gz`): industry, occupation, product or patent class, never pushed down to AIB nodes.
5. **Relationships** from the literature (`relationship_links` → Evidence Base findings), each with causal credibility and external validity.
6. **Episodes** of competitive and policy change (`events`) that future causal work could use.

## Guardrails

The module tests these propositions rather than assuming them: that domestic production should be maximised, that competition or protection is always beneficial, that upstream is more valuable than assembly, that domestic ownership is preferable, or that relatedness implies feasibility of transfer. In practice:

- Evidence statuses (`measured`, `partially_evidenced`, `hypothesized`, `unknown`, `contested`) are reported, never combined into a composite score.
- Relatedness measures are kept separate by method (occupational, O*NET knowledge, patent, input-output, co-location).
- Input-output linkages are not treated as knowledge spillovers without separate evidence.
- Import penetration is reported with its components and is not treated as the full measure of competitive pressure.
- Industry-level data are never assigned to AIB nodes as if measured there.
