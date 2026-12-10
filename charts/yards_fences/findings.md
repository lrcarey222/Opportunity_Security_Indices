# Yards & Fences charts: findings and editorial recommendations

Analytical review of the completed exhibits (December 9, 2026). Numbers come from each figure's plotted-data CSV
(`figures/data/`) and notes (`notes/figNN.md`). Data vintage: the canonical OSI posture run of 2026-12-05 (main
c1bbb369), AIB 64-economy trusted network, and August 2026 observed US tariffs plus AD/CVD. Captions and source notes
are in `captions.md`; methods in `methodology.md`; checks in `qc_report.md`.

Status categories: **Publication-ready**, **Requires targeted validation**, **Exploratory or follow-up research**.

## The headline result across figures

The data support the paper's two core claims. Concentration is not the same as vulnerability, and priorities differ
within technologies, not only between them. The data also surface one conceptual tension the paper should address
head-on. OSI's engine still derives fence height from yard placement (`ppd_read_check()`), and its security test reads
US import exposure. As a result, the engine disagrees with many of the paper's small-yard placements. Most of these
disagreements involve control layers and nuclear fuel, where the paper relies on judgement rather than trade data.
These are recorded, not resolved, in Figures 2, 4, 5 and 7.

## Figure by figure

### Figure 1. Three yards, variable fences (1A metaphor, 1B objectives + intensity continuum)
- **Finding.** This is a framework exhibit, so it makes no empirical claim. It separates the yard (the objective) from
  fence height (the intensity of intervention) and shows gates, promotion tools and the affordability constraint.
- **Effect.** *Qualifies OSI as built.* OSI ties fence height to the yard by rule (Secure high, Compete/Accelerate
  moderate, Watch low). The paper treats that as a default, not a requirement.
- **Status.** Publication-ready. 1B is recommended for the report and slides; 1A suits presentation openers.
- **Editorial call.** 1A draws OSI's default heights as the solid fence. Consider drawing all heights as equally
  possible if the paper's refinement stands.
- **Placement.** Introduction.

### Figure 2. Concentration is not vulnerability (2A scatter, 2B categorical matrix)
- **Finding.** In 6 of 14 physical components, a potentially coercive supplier holds 50% or more of world supply:
  rare-earth separation, NdFeB magnets, HALEU, graphite anode, conventional PV modules and battery cells.
- Only three of those six also carry high or severe consequences: rare-earth separation (China 84% of refining),
  magnets and HALEU (90%, a curated assessment). Modules and cells are highly concentrated but have moderate
  consequences.
- Control layers (inverter firmware, BMS) appear in a separate callout, off the trade axis, as the spec requires.
- **Effect.** *Reinforces and qualifies.* Concentration alone and criticality alone do not establish a small-yard
  case. However, for the United States the OSI engine places rare-earth separation, HALEU, LEU and wind magnets in the
  medium yard, because the coercive share of *US imports* is low even where world leverage is high.
- **Strongest example.** Conventional PV modules (80% China capacity, moderate consequence) next to rare-earth
  separation (84%, severe consequence).
- **Limits.** Consequence, substitutability and qualification times are curated ordinal judgements (confidence low
  to moderate). LEU and battery cells rely on export proxies. Indonesia counts as potentially coercive under the OSI
  UN-voting rule.
- **Status.** Requires targeted validation. 2B (matrix) is the safer publication version.
- **Placement.** Small yard.

### Figure 3. Cooperation versus new productive capacity (3A main, 3B trade-only vs production-constrained)
- **Finding.** Under the AIB scenario where China's exports stop (and China keeps buying), the model optimizes 74
  nodes for the 64-economy trusted network:
  - 24 have little exposure to China.
  - In 8, reallocating trade closes the gap or brings it below 10%.
  - 42 keep a gap of 10% or more.
- For magnets, anode graphite, Li-ion cells and PV modules, coordination recovers about 1 point against 53-65 points
  lost: capacity is the binding constraint.
- For overhead conductors (+20 points), wind towers (+17) and transformers (+11, 6% left), coordination closes most
  of the gap.
- **Effect.** *Reinforces, with qualifications.* The remedy differs by node. But nodes with a capacity gap far
  outnumber those coordination closes (42 vs 8). The grid "coordination" cases keep 15-19% gaps in the Explorer's
  current-trade run.
- **Strongest example.** Permanent magnets: 65% exposure, +1 point from coordination, a 64% gap under every variant.
- **Limits.**
  - Recovered supply is observed exports diverted from buyers outside the network, not spare capacity.
  - The model is a single-year snapshot with no time path, so gaps are not shortage forecasts.
  - Domestic production consumed at home is outside the model.
- **Spot check.** Static coverage reproduces `allied_trade_stress_test.csv` exactly.
- **Status.** Requires targeted validation: state the vintage in the caption, or confirm the grid nodes against the
  current-trade run.
- **Placement.** Small yard, after the discussion of remediation.

### Figure 4. Strategic industrial value versus US competitive position (4A all, 4B curated, 4C value decomposition)
- **Finding.** 11 of the 12 assessed US clean-energy component and assembly nodes are Preserve: the US ranks in the
  top quarter of contenders, above the 0.60 prize bar. The exceptions:
  - Solar components is Watch, because its value is capped at market-only.
  - Choices other than Preserve sit upstream: Secure for battery and EV refining (security overrides), Catch Up for
    nuclear refining and battery recycling, Partner for battery, EV and wind upstream nodes.
- **Effect.** *Qualifies.* Value and capability are separate questions, and partnership fits upstream. But choices
  cannot be read off a value-by-position grid, so the chart draws thresholds, not quadrants. The US medium yard is
  mostly about preserving existing positions rather than leaping ahead.
- **Discrepancy.** OSI's US Solar Assembly is Preserve (95th percentile, value 0.65, borderline on the large-yard
  case). The paper puts conventional modules in the large yard. Solar Components is Watch only because three
  "commons" attributes are Unknown and count as 0.
- **Status.** Requires targeted validation. The authors need to say whether the stage or the layer is the intended
  unit for solar before 4B is used.
- **Placement.** Medium yard.

### Figure 5. One technology, multiple yards (5A concept, 5B matrix, appendix width)
- **Finding.** Both the paper and the OSI engine put components of every technology in at least two yards. However,
  on 5A's four technologies the US engine yard differs from the paper's placement on 8 of 16 placed components; across
  the 5B matrix they agree on 9 of 19.
- The main gaps:
  - Control layers (utility inverter firmware, grid SCADA/EMS, reactor I&C): paper small yard, engine large yard
    via Watch.
  - HALEU and LEU: paper small, engine medium.
  - Conventional modules and BESS enclosures: paper large, engine medium.
- **Effect.** *Qualifies.* The case for distinguishing components is strong. Which components are security-critical
  depends on judgement and on the country: Japan and India's engine rows agree with the paper on control layers.
- **Status.** Requires targeted validation (several paper placements are low confidence).
- **Placement.** Technology-scope section.

### Figure 6. Tariff exposure among trusted and coercive suppliers (6A trusted vs coercive, 6B + China + non-aligned)
- **Finding.** In all 11 producing steps where the current US posture wants trusted supply open, trusted partners
  face 7-41% tariff restrictiveness. That is above the audit's 5% "open gate" line in every step.
- Coercive suppliers pay more in 10 of 11 steps (median ratio 2.5x); solar assembly shows the widest gap (18% vs 64%).
- Exceptions: grid refining (41 vs 42%) and wind refining, where trusted partners pay more (20% vs 16%).
- Trusted partners pay more than non-aligned suppliers in 3 steps.
- **Effect.** *Reinforces* the paper's Section 4 argument: the current structure of protection falls on the
  partners needed for diversification.
- **Status.** Requires targeted validation. The Section 232 attribution per row and the Dec 4 sensitivity should be
  confirmed. The Dec 4 2026 snapshot raises trusted TRI further in solar, wind and grid assembly.
- **Placement.** Section 4.

### Figure 7. Tariff alignment audit (7A two-panel, 7B appendix, 7C compact, 7D descriptive)
- **Finding (provisional).** Of 46 assessed US tech-stage steps, 12 are aligned with the tariff fence the posture
  implies. 17 tax trusted partners, 15 exceed the large yard's low fence and 2 have a fence below the recommendation
  or no tariff fence.
- **Descriptive alternative (7D, no verdict).** Large-yard steps are more open to trusted partners than medium-yard
  steps (median TRI 1% vs 12%).
- **Effect.** *Qualifies.* US tariffs are not set by strategic objective. But the verdicts rest on OSI's
  fence-follows-yard rule and its 5%/15% thresholds, which the paper now relaxes.
- **Sensitivity.** Moving the threshold from 5% to 15% shifts the counts from 12/17/15/2 to 25/8/11/2.
- **Vintage note.** Battery refining is Secure in the 2026-12-05 posture but was Catch Up in the explainer's audit
  build. The current posture is used, and the change is footnoted.
- **Status.** Requires targeted validation. Use 7D as the main-text exhibit if the paper wants to avoid a normative
  verdict, with 7A/7C labelled "provisional tariff alignment audit".
- **Placement.** Section 4, as an alternative or complement to Figure 6. 7B is for the appendix.

### Figure 8. The affordability cost of protection (exploratory sensitivity)
- **Finding.** The repository lacks the measured inputs needed for the three stylised scenarios, so the figure is a
  labelled sensitivity: capex change = module share × module price premium.
- At the one measured anchor (world module spot price ÷ BNEF US utility capex, a share of about 10%), each 10% module
  premium adds about 1% to capex.
- **Effect.** *Qualifies.* Module protection alone looks modest relative to capex. The affordability case depends on
  quantities the repository does not hold: the US delivered module premium, the US module share and the deployment
  response.
- **Limits.**
  - Whether BNEF capex is quoted per kW AC or DC is not stated; this could move the share by 20-35%.
  - There is no pass-through or deployment elasticity.
- **Status.** Exploratory. The missing inputs are listed in `notes/fig08.md`.

### Figure 9. Capabilities evolve over time (exploratory)
- **Finding.** In Atlas HS92 data, Japan's share of world exports peaked at 39% for solar cells and modules (2003)
  and 62% for rechargeable batteries (1997). By 2024 it was about 4% for both. China rose to 47% and 55%.
- Japan led all four products in 1995 (solar, batteries, large transformers, static converters); China leads all
  four in 2024.
- **Effect.** *Reinforces* that assessments must be revisited. But the movement mostly went one way, and the US was
  a top-three exporter that fell back, not a late riser.
- **Limits.**
  - HS92 codes are broad: 8541.40 includes LEDs; 8507.80 includes NiMH.
  - There is no consistent wind code.
  - Export location is not firm nationality.
- **Status.** Exploratory.

### Figure 10. Complementary allied capabilities: batteries (exploratory)
- **Finding.** Trusted partners mine most lithium (60%) and cobalt (82%), and Korea, Japan, Taiwan and Malaysia carry
  mid-chain strengths. But China refines most of both and holds 84% of cell capacity. China's built and planned cell
  capacity is 2.4 times the allied total.
- **Effect.** *Qualifies* the proposed headline. The allied base extends beyond US borders upstream and mid-chain, but
  the coalition has a hole at refining, anodes and cell scale.
- **Limits.**
  - Measures are mixed: production, capacity and export shares.
  - The trusted shares depend on how DR Congo and Indonesia are classified.
- **Status.** Exploratory: 10A is close to publication quality once the classification is confirmed.

## Recommended final package (six exhibits)

| # | Exhibit | Why | Status |
|---|---|---|---|
| 1 | **1B** Objectives and intervention intensity | Establishes yard ≠ fence; clean and reusable | Publication-ready |
| 2 | **2B** Concentration vs consequence matrix | Strongest small-yard argument; ordinal and honest | Validate placements |
| 3 | **3A** Coordination vs capacity | Distinctive AIB evidence; clear policy split | Validate vintage |
| 4 | **5A** One technology, multiple yards | Most intuitive exhibit; shows the paper-vs-engine gaps openly | Validate placements |
| 5 | **6A** Trusted vs coercive tariff exposure | Clear Section 4 message, direct labels | Validate 232 attribution |
| 6 | **7D** (or 7C labelled provisional) Tariff exposure by yard | Descriptive, avoids the fence-follows-yard dispute | Validate thresholds |

**Figure 4 is not in the six.** It is analytically valuable, but it mostly shows Preserve, and its solar reading
depends on an unresolved unit question. Use 4B in the medium-yard section once that question is settled, or keep it
for the appendix. Figures 8-10 stay exploratory.

## Outstanding validation questions for NEIS

1. Fence follows yard: is OSI's default (`ppd_read_check()`) a requirement or a default? This decides how 1A and the
   7A/7C verdicts are framed.
2. Small-yard placements: should the paper or the engine govern for control layers, HALEU/LEU, rare-earth separation
   and wind magnets? The engine reads US import exposure; the paper reads world leverage and operational control.
3. Solar unit: should the solar example use the stage (Preserve) or the layer (modules large yard)?
4. Classifications: Indonesia and Vietnam are coercive or China-leaning under the OSI UN-vote rule. Taiwan is outside
   the trusted network. How should DR Congo and Indonesia be treated for battery minerals?
5. Tariff vintage: should the paper cite August 2026 observed tariffs or the Dec 4 2026 snapshot? Who signs off on the
   5%/15% thresholds?
6. AIB vintage: are 2024-trade (posture) or current-trade (Explorer) gaps the reference for Figure 3?
7. Battery refining: it is Secure in the current posture, while the paper places cathode and anode materials in the
   medium yard.
