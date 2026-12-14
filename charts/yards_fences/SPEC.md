# Claude Code Prompt: Yards & Fences Publication Charts

## 1. Objective

Create a set of publication-quality analytical charts for the NEIS Center's forthcoming **Yards & Fences** report, leveraging the existing data, analytical pipelines, methodologies and visualization infrastructure in the `Opportunity_Security_Indices` (OSI) repository.

The paper distinguishes three strategic objectives for clean energy industrial strategy:

- **Small yard — Security:** Identify and remediate acute national security and economic coercion vulnerabilities.
- **Medium yard — Competitiveness:** Build, preserve and develop industrial capabilities that enable sustained competitiveness, technological learning and innovation.
- **Large yard — Deployment:** Enable affordable, abundant and diversified access to technologies where the case for domestic industrial protection is weaker.

An important refinement to the framework is that **yard placement and fence height are analytically distinct**. The yard establishes the strategic rationale for intervention. Fence height should reflect the minimum effective intervention necessary to achieve the objective.

The charts should illustrate the framework, demonstrate how it can be applied empirically, and assess how existing US trade policy aligns with these objectives.

Do not redesign the AIB Explorer, change the underlying strategic assessment methodology, or unnecessarily refactor existing pipelines. This is a publication-focused analytical and visualization project.

## 2. Initial repository review

Before creating charts, thoroughly inspect the latest state of the repository, including:

- `R/strategic_position/`
- `R/aib/`
- `dashboard/fence/`
- `scripts/trade_fence_explainer/`
- `scripts/chart_of_day/`
- `charts/`
- `config/raw_inputs_manifest.yml`
- `docs/strategic_position.md`
- `docs/aib_methodology.md`
- `docs/yards_fences.md`
- `docs/us_trade_restrictiveness.md`

These paths are indicative. Locate the current equivalents if the repository structure has changed.

Identify the latest available versions of:

- Strategic industrial value and competitive position assessments.
- Technology and supply-chain-stage strategic choices.
- Component-level Yards & Fences assessments.
- Production, trade and supplier concentration data.
- Allied Industrial Base disruption scenarios.
- Coordination dividends and residual supply gaps.
- US tariff restrictiveness and tariff alignment audits.
- Historical trade and revealed comparative advantage data.
- Country and coalition classifications.
- Existing NEIS chart themes, fonts, palettes and export functions.

In particular, locate and inspect:

- `strategic_position_tbl.rds`
- `strategic_posture_layers_tbl.rds`
- `yards_fences_assessments.csv`
- `05_yards_fences_audit.csv`

Do not assume that these filenames, schemas or paths remain unchanged. Verify them against the current repository.

Review existing methodology documentation and tests before interpreting any metric.

## 3. Project structure and deliverables

Create a self-contained publication chart project within the repository:

```text
charts/yards_fences/
├── README.md
├── run_all.R
├── scripts/
│   ├── 01_three_yards.R
│   ├── 02_concentration_vulnerability.R
│   ├── 03_coordination_capacity_gap.R
│   ├── 04_industrial_opportunity.R
│   ├── 05_component_yards.R
│   ├── 06_partner_tariff_exposure.R
│   ├── 07_tariff_alignment.R
│   ├── 08_deployment_sensitivity.R
│   ├── 09_competitiveness_history.R
│   └── 10_allied_capabilities.R
├── data/
├── figures/
│   ├── svg/
│   ├── png/
│   └── pdf/
├── captions.md
├── methodology.md
├── findings.md
├── chart_manifest.csv
└── qc_report.md
```

Adapt this structure to established repository conventions where appropriate.

For every chart, provide:

- A publication-ready SVG.
- A high-resolution PNG of at least 300 DPI.
- A vector PDF.
- A CSV containing the exact underlying plotted data.
- A reproducible chart-generation script.
- A proposed publication headline.
- A concise caption and source note.
- A short explanation of the substantive finding.
- Relevant methodological caveats.

Create a single entry-point script that regenerates all charts using the latest available validated repository outputs.

Reuse existing analytical outputs wherever possible. Do not create competing definitions of existing OSI metrics.

## 4. Visual identity

Follow the existing NEIS Center and OSI publication chart aesthetic.

Inspect existing publication-quality charts, including the Year in Review, trade explainer and Chart of the Day outputs, to identify the appropriate typography, color palette, layout and source-note conventions.

The charts should be designed for a professional policy report, not a dashboard.

Requirements:

- Clean, restrained editorial design.
- White or light backgrounds suitable for publication.
- Consistent typography and visual hierarchy.
- Clear, substantive headlines rather than generic chart titles.
- Direct labels wherever feasible.
- Minimal unnecessary legends, gridlines and visual clutter.
- Consistent treatment of the three strategic objectives across exhibits.
- Colorblind-accessible colors and redundant visual encodings where necessary.
- Legible text when figures are reduced to normal report-page width.

Use a consistent three-yard palette across the project:

- Small yard: security.
- Medium yard: competitiveness.
- Large yard: deployment.

Select colors from the existing NEIS palette rather than introducing a separate visual identity.

For country-level charts, distinguish the United States, trusted partners, China, other potentially coercive suppliers and non-aligned suppliers using existing OSI classifications and conventions.

Do not silently equate all non-allied or non-aligned countries with potentially coercive suppliers.

## 5. Core publication charts

### Figure 1 — Three yards, variable fences

**Proposed headline:** Three strategic objectives require different approaches to industrial policy.

**Report placement:** Introduction.

Create a conceptual framework diagram introducing the three yards.

For each yard, communicate:

| Yard | Strategic objective | Policy question | Test of success |
|---|---|---|---|
| Small | Security | Can a foreign actor disrupt a critical function? | Ability to withstand disruption |
| Medium | Competitiveness | Is there a capability worth building or preserving? | Sustained learning, innovation and competitiveness |
| Large | Deployment | Is domestic production worth its additional cost? | Affordable, diversified access |

Visually communicate that the small yard should be narrowly defined, the medium yard more expansive, and the large yard the default for most mature technologies.

However, distinguish yard size from fence height.

The diagram should establish that:

- Yard placement identifies the strategic objective.
- Fence height represents the intensity of intervention.
- Protection and promotion are complementary.
- Selective gates may enable trusted sourcing, technology transfer and investment.
- Affordability is a constraint across all three yards.
- Yard placement and intervention intensity can change over time.

Produce two alternatives:

**Version A:** An evolution of the traditional small-yard/high-fence metaphor, with three progressively larger yards and a clear qualification that fence height is adjustable.

**Version B:** A cleaner conceptual diagram showing the three objectives alongside a separate continuum of intervention intensity.

Do not imply that the relative yard sizes represent measured counts of technologies.

This figure should be suitable for reuse in presentations and policy briefings.

---

### Figure 2 — Concentration is not vulnerability

**Proposed headline:** Not every concentrated supply chain poses a national security threat.

**Report placement:** Small yard.

Create a scatterplot or categorical matrix comparing exposure to potentially coercive suppliers with the consequences of supply disruption.

Suggested axes:

- X-axis: Exposure to potentially coercive suppliers.
- Y-axis: Severity of disruption to a critical function.

Use component-specific assessments rather than broad technology-level averages.

Potential examples include:

- Rare-earth separation.
- Permanent magnets.
- HALEU enrichment.
- LEU enrichment.
- Large power transformers.
- Battery cells.
- Graphite anode materials.
- Conventional solar modules.
- Passive mounting and racking.
- Other relevant components with sufficiently strong evidence.

Where available, use:

- Production concentration.
- Refining concentration.
- Import dependence.
- Indirect upstream exposure.
- Substitutability.
- Qualification time.
- Reconstitution time.
- Severity and timing of consequences.
- Existing trusted alternative capacity.

Use color or shape to indicate provisional yard placement.

Where feasible, add a secondary indication of how long it would take to qualify alternative supply.

The purpose is to demonstrate that:

1. High concentration alone is insufficient to justify small-yard treatment.
2. Criticality alone is insufficient to establish coercive vulnerability.
3. The intersection of severe consequences, credible coercive leverage and limited substitutes creates the strongest small-yard rationale.

**Important methodological requirements:**

- Do not fabricate a continuous severity score from qualitative assessments.
- If consequence categories are ordinal, plot them as ordinal categories.
- Do not compare incompatible production and trade concentration measures without clearly identifying the distinction.
- Do not treat unknown values as zero.
- Do not place digitally active software and control layers on a merchandise-trade concentration axis.
- Include a separate inset or callout for operational control risks, such as inverter firmware and battery-management software.

Produce an alternative categorical matrix if the available evidence does not justify a scatterplot.

---

### Figure 3 — Cooperation versus new productive capacity

**Proposed headline:** Allied cooperation can mitigate some supply-chain vulnerabilities, but others require new capacity.

**Report placement:** Small yard, following the discussion of vulnerability remediation.

Use existing AIB disruption-scenario modelling to create stacked horizontal bars for selected supply-chain nodes.

Each bar should distinguish:

1. Supply or demand coverage retained following a specified disruption under existing arrangements.
2. Additional coverage recoverable through coordination and trade reallocation among trusted partners.
3. Remaining uncovered demand or residual supply gap.

Select approximately six to ten analytically meaningful examples, potentially including:

- Rare-earth separation.
- Permanent magnets.
- Battery anode materials.
- Battery cathode materials.
- Battery cells.
- Solar wafers.
- Solar modules.
- Grid equipment.
- Nuclear fuel-cycle products, where supported by the methodology.

The examples should represent different outcomes rather than selecting only the most severe vulnerabilities:

- Cases where existing supply is relatively resilient.
- Cases where coordination produces a substantial improvement.
- Cases where coordination cannot resolve the majority of the gap.

Inspect the existing AIB methodology and identify whether the relevant outputs represent trade-based, production-constrained or other scenarios.

Use the most defensible consistent methodology across the selected examples.

Where both trade-based and production-constrained scenarios exist, consider a two-panel comparison.

Explicitly identify:

- The coalition being modelled.
- The disrupted supplier or supplier group.
- The disruption assumption.
- The demand denominator.
- The time horizon, if defined.
- The data vintage.

Do not combine incompatible scenarios in the same chart without explanation.

Do not interpret observed exports as spare production capacity. Do not present modelled residual gaps as forecasts of actual shortages.

The main analytical message is that the appropriate policy response differs depending on whether the binding constraint is trade coordination or insufficient productive capacity.

---

### Figure 4 — Strategic industrial value versus US competitive position

**Proposed headline:** Industrial priorities depend on both the value of the capability and the ability to compete.

**Report placement:** Medium yard.

Create a bubble scatterplot using the existing OSI strategic position methodology.

Suggested variables:

- X-axis: US competitive position.
- Y-axis: Strategic industrial value, or the Prize metric.
- Bubble size: Relevant global market size.
- Color: Strategic choice.
- Labels: Technology and supply-chain stage.

Use existing strategic position outputs and actual decision thresholds.

Potential strategic choices include:

- Preserve.
- Catch up.
- Partner.
- Leap ahead, if separately classified and supported by the data.
- Deploy or watch.
- Secure, displayed separately or excluded from the main competitiveness analysis.

Inspect current definitions before determining the final categories.

The chart should illustrate that:

- A strong competitive position does not automatically establish strategic value.
- A large global market does not necessarily justify protection.
- High strategic value combined with strong US capability presents a different policy challenge from high strategic value combined with weak US capability.
- Partnership may be preferable to attempting to replicate an entire industrial capability domestically.

Exclude deployment-stage observations from the main chart where they would confuse the manufacturing competitiveness interpretation.

Handle small-yard security overrides explicitly.

Produce two versions:

**Version A:** A comprehensive plot of eligible US technology-stage observations, with selective labels and minimal clutter.

**Version B:** A curated publication version highlighting approximately 12–18 strategically interesting observations.

Also produce a companion chart, if supported by current methodology, decomposing strategic industrial value into its constituent dimensions, such as:

- Market value.
- Industrial commons value.
- Future option value.

The companion chart should illustrate how the three medium-yard rationales differ: preserving an existing position, maintaining industrial learning capabilities, and developing next-generation opportunities.

Do not present proxy measures of industrial commons or future option value as directly measured knowledge spillovers.

If the strategic choice algorithm relies on additional conditions beyond the two plotted axes, do not draw misleading quadrant boundaries.

---

### Figure 5 — One technology, multiple yards

**Proposed headline:** Strategic priorities differ within technologies, not just between them.

**Report placement:** Technology scope section or large-yard solar discussion.

Create a component-level visualization showing how individual components of the same technology can warrant different strategic treatment.

Use the existing component-level Yards & Fences assessments and sensitive-layer analysis.

Include a selection of:

- Battery energy storage.
- Electric vehicles.
- Solar PV.
- Wind.
- Grid equipment.
- Nuclear power.

Potential examples:

**Battery energy storage**

- Battery-management firmware and remote-access systems.
- Battery cells and materials.
- Passive enclosures and structures.

**Solar**

- Inverter firmware.
- Next-generation PV manufacturing.
- Conventional modules.
- Passive racking and mounting.

**Electric vehicles**

- Connected vehicle control systems.
- Electric drive systems.
- Battery cells.
- Passive or readily substitutable components.

**Nuclear**

- Sensitive fuel-cycle and control capabilities.
- Advanced reactor manufacturing.
- Conventional components, where evidence supports placement.

Produce two versions:

**Version A:** A concise conceptual illustration using three or four technologies, designed for a broad policy audience.

**Version B:** A more detailed component-level supply-chain matrix showing extraction, processing, components, assembly and deployment.

Show digitally active control layers separately where they cut across conventional supply-chain stages.

Use the latest component-specific assessments, not simply the aggregate technology-stage yard classification.

Where the paper and the Explorer disagree, identify the discrepancy rather than silently changing either assessment.

Use a neutral or hatched treatment for unassessed, borderline or insufficient-evidence components.

Do not force every technology to have examples in all three yards.

The purpose is to demonstrate why industrial and trade policy must distinguish between components, capabilities, functions and end uses.

---

### Figure 6 — Tariff exposure among trusted and coercive suppliers

**Proposed headline:** US trade barriers also fall on the partners needed for supply-chain diversification.

**Report placement:** Section 4 — How far is this from what the United States already does?

Create a paired dot plot or dumbbell chart comparing tariff restrictiveness faced by trusted suppliers and potentially coercive suppliers.

Use the latest validated version of the Yards & Fences tariff audit.

Potential fields include:

- `tri_trusted`
- `tri_coercive`
- `tri_china`
- `tri_nonaligned`
- `tri_all`
- `strategic_choice`
- `strategic_posture`
- `verdict4`
- `verdict_reason`

Inspect the current schema and methodology before using these fields.

Candidate supply-chain stages include:

- Battery refining.
- Battery components.
- Battery assembly.
- Solar components.
- Solar assembly.
- Wind components.
- Wind assembly.
- Grid refining.
- Grid assembly.
- Nuclear components.

Select approximately eight to twelve observations for the main publication chart.

Prioritize observations where the strategic rationale emphasizes partnership, diversification or affordable access.

Produce:

**Version A:** Trusted suppliers versus coercive suppliers.

**Version B:** Trusted suppliers versus China versus non-aligned suppliers, if sufficient data exist.

Use direct percentage labels where legible.

Verify the latest applicable tariff vintage, including any December 2026 measures already incorporated into the repository.

Do not mix tariff vintages.

Clearly distinguish tariff restrictiveness from:

- Statutory tariff rates.
- Actual collected duties.
- Consumer price increases.
- Effective rates of protection.
- Tariff pass-through.

The central argument is not that all tariffs on trusted suppliers are unjustified. It is that the current structure of protection may conflict with the strategic objective of developing diversified allied industrial capacity.

---

### Figure 7 — Strategic priorities versus actual tariff policy

**Proposed headline:** US tariff policy is not consistently aligned with its industrial strategic objectives.

**Report placement:** Section 4, as an alternative or complement to Figure 6.

Produce aligned heatmaps using identical technology rows and supply-chain-stage columns.

**Panel A: Strategic posture**

Show the existing strategic assessment for each technology-stage observation.

Distinguish:

- Small yard.
- Medium yard.
- Large yard.
- Not assessed.

Where legible, incorporate strategic choice labels.

**Panel B: Observed tariff restrictiveness**

Show the actual tariff restrictiveness measure, preferably separately for trusted and coercive suppliers if the layout permits.

**Panel C: Tariff alignment**

Use the existing tariff audit's alignment categories, potentially including:

- Aligned.
- Taxes trusted partners.
- Fence above recommended level.
- Fence below recommended level or missing tariff fence.
- Not assessed.

Inspect the existing classification logic and document it precisely.

Produce:

- A two-panel publication version.
- A comprehensive analytical appendix version.
- A compact standalone tariff-alignment heatmap.

Calculate summary statistics where defensible, including the number and share of assessed observations in each alignment category.

Avoid double-counting repeated trade baskets across assembly and deployment stages when calculating trade-value-weighted totals.

**Critical caveat:** The existing audit may derive default fence heights directly from yard placement. The report now distinguishes yard placement from actual intervention intensity.

Do not silently rewrite the audit to resolve this conceptual tension.

Instead:

- Identify the assumption.
- Label any normative classification as provisional.
- Produce a descriptive alternative based on actual tariff exposure and strategic objectives if appropriate.

Also acknowledge that tariffs represent only one type of fence. A missing tariff fence may be appropriate where cybersecurity requirements, investment screening, procurement restrictions or other tools address the underlying problem.

Title this a tariff alignment audit, not an overall industrial policy alignment assessment.

---

### Figure 8 — The affordability cost of protection

**Proposed headline:** The strategic benefits of manufacturing protection must be weighed against its deployment costs.

**Report placement:** Large yard, subject to sufficient evidence.

Treat this as an exploratory exhibit rather than a guaranteed publication deliverable.

Investigate whether the repository contains sufficient data to model the relationship between:

- Domestic manufacturing objectives.
- Equipment price premiums.
- Equipment share of project costs.
- Total installed project costs.
- Electricity generation costs.
- Deployment outcomes.

Focus initially on conventional solar PV.

Consider three stylized scenarios:

1. Open and diversified sourcing.
2. Limited domestic manufacturing capability floor.
3. Extensive domestic supply-chain localization.

If defensible empirical inputs exist, compare the cost implications across these scenarios.

Otherwise, create a transparent sensitivity chart showing the relationship between assumed equipment price premiums and total project capital costs.

Possible visualizations:

- Line chart with alternative equipment cost shares.
- Two-dimensional sensitivity heatmap.
- Stacked project-cost bars.

Clearly distinguish assumptions from measured data.

Do not infer tariff pass-through directly from tariff rates.

Do not estimate deployment losses without a defensible elasticity or deployment model.

Do not introduce speculative point estimates merely to complete the chart.

If additional research is necessary, document the missing inputs and produce a research-ready prototype rather than an unsupported empirical result.

## 6. Additional candidate exhibits

After completing the core charts, assess the feasibility of two additional exhibits.

### Figure 9 — Industrial capabilities evolve over time

**Proposed headline:** Today's industrial leaders were not always competitive.

Use historical trade, production and revealed comparative advantage data to illustrate changes in industrial competitiveness.

Select technologies or components with sufficiently consistent historical classifications, potentially including:

- Battery cells.
- Solar cells and modules.
- Power electronics.
- Wind equipment.
- Grid components.

Compare the United States with relevant major producers and trusted partners.

Potential metrics:

- Share of global exports.
- Revealed comparative advantage.
- Share of global production.
- Real export values.

Prefer small multiples rather than an overloaded multi-country line chart.

Address changes in HS classifications, re-exports, nominal price changes and product coverage.

The chart should illustrate why strategic assessments and industrial policy priorities must be revisited over time.

Do not imply that export performance directly measures engineering capability or industrial learning.

### Figure 10 — Complementary allied industrial capabilities

**Proposed headline:** The industrial base available to the United States extends beyond its borders.

Use existing AIB Explorer country-stage competitive position, production and trade data to illustrate the distribution of complementary capabilities across trusted partners.

Select one or two compelling sectors, preferably batteries, rare earths, nuclear or grid equipment.

Potential visualization formats:

- Country-by-supply-chain-stage heatmap.
- Annotated supply-chain diagram.
- Comparative country capability profiles.

Prefer a clear heatmap or supply-chain visualization over a decorative network diagram.

Show where:

- The United States has an existing competitive position.
- Trusted partners possess complementary strengths.
- The coalition lacks sufficient capability.
- Dependence on potentially coercive suppliers remains substantial.

Distinguish existing production from announced investment and potential future capacity.

The analytical objective is to illustrate why allied industrial capabilities can shape US strategic priorities, rather than simply provide alternative sources of imports.

## 7. Analytical integrity and quality control

The paper is at an advanced stage. These charts should strengthen its credibility, not introduce avoidable methodological disputes.

For every chart:

1. Verify the underlying data source, version and methodology.
2. Verify units, denominators and aggregation procedures.
3. Identify the relevant data vintage.
4. Distinguish production concentration from trade concentration.
5. Distinguish current capacity from announced projects.
6. Distinguish observed data from assumptions and expert judgments.
7. Preserve missing values and confidence flags.
8. Check consistency of country classifications.
9. Avoid double-counting overlapping product baskets.
10. Verify that chart headlines accurately reflect the evidence.
11. Check all numerical labels against the underlying source table.
12. Confirm that graphics remain legible at publication size.

Pay particular attention to the fact that OSI has multiple analytical layers:

- Technology-level assessments.
- Supply-chain-stage assessments.
- Component-level security assessments.
- Strategic posture and choice assessments.
- Bilateral and coalition-level trade analysis.
- Tariff exposure and alignment analysis.

These layers should not be treated as interchangeable.

Where the paper and OSI reach different conclusions, record the discrepancy explicitly.

Potential examples to investigate include:

- Conventional solar modules versus aggregate solar assembly.
- LEU versus HALEU enrichment.
- Passive grid hardware versus security-sensitive grid controls.
- Large power transformers as a capacity constraint rather than necessarily a coercive vulnerability.
- Battery components versus battery deployment.
- Specialized wind manufacturing versus conventional passive components.

Do not automatically resolve these discrepancies in favor of the paper or the Explorer.

## 8. Findings and editorial recommendations

Create `findings.md` containing a concise analytical review of the completed charts.

For each figure, include:

- The key empirical finding.
- Why it matters for the paper's argument.
- Whether it reinforces, qualifies or challenges the current framework.
- The strongest example illustrated by the data.
- Relevant limitations.
- Suggested report placement.
- Recommended publication status.

Use three publication-status categories:

- Publication-ready.
- Requires targeted validation.
- Exploratory or follow-up research.

Conclude with a recommended final package of no more than six exhibits.

The preferred initial candidates are:

1. Three yards, variable fences.
2. Concentration versus vulnerability.
3. Cooperation versus new capacity.
4. Strategic industrial value versus competitive position.
5. One technology, multiple yards.
6. Trusted-partner tariff exposure or tariff alignment.

However, recommend the final package based on actual findings, evidentiary strength and visual clarity rather than mechanically following this shortlist.

If the data challenge the paper's assumptions, surface that result. Do not selectively curate examples to make the framework appear more successful.

## 9. Final review package

Create a standalone HTML gallery or contact sheet displaying all completed charts and their alternative versions.

For each chart, show:

- Figure number and title.
- Chart image.
- Proposed publication caption.
- Main takeaway.
- Data vintage.
- Publication status.
- Links to the underlying data and methodology.

The gallery should allow the NEIS team to compare alternative charts and select the strongest exhibits without navigating the repository.

Also provide a concise final project summary covering:

- Charts successfully generated.
- Key empirical findings.
- Existing OSI pipelines reused.
- Any new analytical calculations introduced.
- Data or methodology limitations.
- Recommended final publication package.
- Outstanding validation questions.

## 10. Execution instructions

Begin by inspecting the repository and documenting a short implementation plan.

Then proceed with implementation.

Prioritize Figures 3, 4, 5, 6 and 7, as these offer the greatest opportunity to leverage existing OSI analysis and produce distinctive empirical insights.

Generate Figure 1 using the established conceptual framework and visual identity.

Generate Figure 2 using the strongest available component-level evidence.

Treat Figures 8–10 as secondary or exploratory where additional data or methodological work is required.

Use existing cached and validated outputs wherever possible. If outputs are stale, regenerate only the necessary upstream dependencies using established scripts.

Do not overwrite existing analytical datasets or modify production dashboard behavior without explicit justification.

Do not invent data, metrics, classifications or findings.

Render and visually inspect every completed chart. Iterate on labels, spacing, colors and layout before finalizing.

The desired outcome is a coherent set of genuinely publication-quality NEIS exhibits, grounded in the analytical infrastructure we have already developed through OSI and the Allied Industrial Base Explorer.