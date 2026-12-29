# Industrial Policy Strength 0.10.0: methodology review against the Evidence Base

*Draft for NEIS review, 2026-12-13. The code merged on 2026-12-23 (#420). On 2026-12-28 the project lead chose to move all 19
published sets to 0.10.0 (`docs/industrial_policy_strength_0_10_0_switch.md`). The questions in this note are still open.*

This note records three things: an audit of the 0.9.0 methodology, what the NEIS Industrial Policy Evidence Base
(commit `14e8f039`, 235 studies, 965 findings, all AI-provisional) says about each element, and every 0.10.0 decision
with its basis. Section 6 compares the two methodologies on all 19 country sets. The methodology itself is in
`docs/industrial-policy-strength-methodology.md`.

**Basis labels used throughout.**

- **Evidence-informed.** At least one Evidence Base record bears directly on the choice; the record's own grade is
  given.
- **Theory.** The choice follows from the definition of a concept or a mechanism; no empirical test exists.
- **Expert judgement.** An analytical prior from the Jain handbook, the GABRIEL playbook, or the module author.
- **Convention.** A structural choice with no substantive content, for example reusing an existing factor.

## 1. Audit of methodology 0.9.0

### 1.1 What the score is made of

| Element | 0.9.0 content | Status before this review |
|---|---|---|
| Policy score | 13 sub-scores in Fit 60 / Force 20 / Delivery 20; observed points over observed maximum; five hard caps (30-60) | Expert judgement; never calibrated |
| Cell strength | Need-weighted coverage: within a constraint, max per mechanism, then noisy-OR across mechanisms; gateway cap 50 below 25% coverage | Design principle (tests G and H); weights expert |
| Context fit in aggregation | Mean of maturity fit and stage fit; 0 if either is clearly wrong | Expert judgement |
| Need profiles | 65 profiles, 382 constraint weights summing to 1 per cell | 111 weights accepted by NEIS (US pilot), 271 draft; 302 low confidence |
| Instrument x constraint fit | 106 of 832 pairs rated (0-3); unrated = unknown | 6 accepted, 96 draft, 4 proposed |
| Instrument x maturity, x position, x stage fit | 32 x 6, 32 x 5, 32 x 6, complete | Maturity 3 accepted / 29 draft; position all proposed; stage 1 accepted |
| Sequencing | 5 before/after rules (handbook B.2; GABRIEL "prove before scale"); flags only | Expert priors |
| Delivery evidence actually observed | Of 709 records: bundle design 7, monitoring 12, additionality 4, durability 57, conditionality 70, implementation capacity 74, exit logic 96, reversal risk 100 | Most Delivery sub-scores are unknown, so they drop out of the observed maximum |
| Support intensity, policy gap, competitiveness gap | Reported beside strength | Expert judgement (normative levels) |

Two audit findings matter for everything that follows:

1. **Delivery scores rest on very little evidence.** Bundle design is observed on 7 of 709 records and monitoring on
   12. Restructuring Delivery therefore changes what the module can say once the evidence is collected. It moves
   current scores only where those fields are observed.
2. **Maturity enters the score three times.** In 0.9.0 an instrument's maturity (or position) fit is a Fit sub-score
   (15 points); it scales every contribution through context fit; and a fit of 0 caps the policy at 50. The
   instrument x maturity table is a prescription ("production credits are wrong at pilot stage") applied mechanically,
   which is what the review brief asks to remove.

### 1.2 What the Evidence Base says about each element

| 0.9.0 element | Evidence Base reading | Source |
|---|---|---|
| Fit = instrument matches the binding constraint | C05 "supported with qualifications; ex-ante matching untested", confidence moderate (the highest of the 14 claims) | NCA C05 |
| Instrument x maturity fit table | "mostly untested by this corpus"; maturity is confounded with country, period and instrument; label it "untested design guidance" | IER section 6; NCA C06 (low) |
| Leader / laggard distinction | Not discussed in those words; additionality is higher for small, young, constrained firms and support to mature industries is "increasingly inframarginal" | IER 2.2, 5.8; claims.yml C06 |
| Noisy-OR across mechanisms on one constraint | Stacking on the same margin lowered returns (structural); no positive policy-policy complementarity is empirically established; "do not assume positive complementarity by default" | INT-003, INT-007, INT-027, INT-039; P-interaction_effects; NCA C07 (low) |
| Bundle sub-score | Packages beating isolated instruments is "unsupported as a comparison" | NCA C07 |
| Sequencing rules | All five are untested as stated; one (learning before protection) is contradicted literally; two (credit before demand, network before deployment) have no corpus evidence | POLICY_SEQUENCING_REVIEW section 1 |
| Conditionality | Payment for measured performance has causal support; sourcing and need conditions do not; conditions bind only when enforced and durable | NCA C11 (low); IER section 3 |
| Implementation capacity | C12 "supported with qualifications", confidence moderate; political durability is "a separate constraint" | NCA C12; INST-019 |
| Exit, review, evaluation | "QL/DS + argument; no test" | IER section 3 |
| Additionality | Thinnest part of the corpus; P-public_finance_additionality is a data gap | IER 2.1; parameters.yml |
| International spillovers | Uncoordinated subsidies and localisation cost partners (structural, two sectors); coordination cheaper than independence is untested; export controls bind only with allies (one causal study) | INTEROPERABILITY review; NCA C13, C14 (low) |
| Effect sizes as weights | None of 31 parameters is model-ready (all `not_reviewed`); the proposed IPS layer is "beside (never multiplied into) the strength score" | parameters.yml; ARCH section 8 |

The evidence snapshot built for 0.10.0 (`data/reference/industrial_policy/evidence/`) confirms how little the corpus
discriminates between instruments. At the instrument level 27 of 28 mapped archetypes are "mixed" (strategic stockpile is
"adverse" on one audit). Counting only single-instrument policy cases, the findings that can be attributed to an
instrument, 147 of 167 instrument x constraint pairs are evidence gaps. The Evidence Base cannot yet say that one
instrument works better than another for a given barrier. 0.10.0 therefore introduces no effectiveness coefficient.

## 2. Decisions

| # | Decision | Basis | What it replaces |
|---|---|---|---|
| D1 | Keep the strategic framework: AIB need, Yards & Fences, the policy and competitiveness gaps, the need profiles and demand base are unchanged | Brief | - |
| D2 | **Maturity and position inform the diagnosis.** Diagnostic rules make a constraint less binding (weight x 0.25, gateway removed) in a cell at a given maturity or position, e.g. learning-curve cost and import price competition do not bind before a technology is commercial; technology performance risk does not bind for a mature technology; a leader has no learning-curve or import-price gap (`diagnostic_conditions.csv`, 15 active rules) | Theory (8 rules), expert judgement (7); evidence-informed only in direction (C06) | The maturity sub-score, maturity in context fit, the wrong-maturity cap |
| D2a | **Early-stage rules key on the technology's frontier maturity** (the most advanced maturity any assessed economy has reached), not the country's own. Context maturity is the maturity of the capability *in the country*: 315 cells are "research" and 193 "FOAK" at home, mostly for globally mature technologies the country does not yet make. Keyed to the domestic call, the first comparison run removed import competition from US polysilicon (FOAK at home, mature globally) and dropped the cell from 48 to 31. Catch-up into a mature technology is exactly where import competition binds hardest | Theory; IER section 6 ("the catch-up evidence is about globally mature technology new to a country") | Domestic maturity in those six rules |
| D3 | The instrument x maturity and x position tables stay as **reported** theoretical guidance: the maturity sub-score is shown with its value and a mismatch flag, status not applicable | Evidence-informed (IER 6, NCA C06: "untested design guidance") | Scoring use of those tables |
| D4 | Factor 0.25 reused from the demand-base rule (0.7.0) | Convention (no new number) | - |
| D5 | Industrial geography gets a context field (`geography`) and three candidate rules, **inactive**: no geography calls exist yet | Expert judgement; IER section 4 (cluster benefits are not evidence for cluster policy) | - |
| D6 | **Within a constraint, coverage = the best contribution**, whatever the mechanism; complementarity is credited only across constraints (the need-weighted sum) | Evidence-informed: INT-003 (structural), INT-007 (causal), INT-027 (associational); P-interaction_effects | Noisy-OR across mechanisms on one constraint |
| D7 | The record-level bundle sub-score is dropped; **coherence is assessed at cell level** from documented interactions (`interaction_rules.csv`, 8 rules): conflicts (upstream protection vs downstream support; content rules in auctions), substitutes (upstream and output support on one margin), overlaps (credits on a binding mandate). Positive complementarity is never credited | Evidence-informed: INT-001, INT-005, INT-006 (empirical); INT-010, INT-034 (hypotheses, labelled) | `bundle` sub-score (observed on 7 records) |
| D8 | **Gateway requirements replace sequencing rules** (`gateway_requirements.csv`, 7 requirements): protection needs present demand and steep, capturable learning; restrictions need domestic capacity; deployment support needs grid access; public credit needs verifiable revenue; volume support needs a proven technology; stockpiles need release rules, demand data and funding | Evidence-informed with the Evidence Base's own grades (SEQ records); every requirement carries its basis | The five sequencing rules (kept in the config for reference) |
| D9 | **Delivery & discipline split into six dimensions**: administrative capacity, political durability (durability + reversal risk), performance conditionality, additionality (moved from Force), evaluation and exit (monitoring + exit logic), enforcement (new field) | Evidence-informed: C11 (performance vs eligibility; enforcement), C12 (capacity; durability separate), IER section 3 (review untested, reported not weighted up) | implementation, bundle, conditionality, monitoring, durability_exit; additionality in Force; reversal risk in certainty |
| D10 | Reversal risk counted once (political durability); its half-scale is 1 minus the old penalty (low 1.0, medium 0.85, high 0.65) | Convention | Reversal penalty inside certainty |
| D11 | New sub-scores keep the sibling maximum of 4 | Convention | - |
| D12 | **Interoperability** assessed for the 17 trusted-network G20 sets (`interop_rules.csv`, 5 rules): content rules that exclude strong partners, subsidy races against strong partners, open demand support that reaches partner suppliers, export controls that need alignment, protection whose target is unknown. Reported, never scored; no rule assumes coordination improves outcomes | Evidence-informed: IOP-003, IOP-004, IOP-005, IOP-016, IOP-018 (grades in the table); NCA C13, C14 (low) | - (new) |
| D13 | **Evidence layer** per record and cell: the Evidence Base category for the instrument x constraint (all findings and attributable findings), studies, causal findings, and whether evidence was observed at the cell's maturity; coverage shares by evidence group. Never multiplied in; a gap never lowers a score | Evidence-informed: ARCH section 8 (the Evidence Base's own proposal) | - (new) |
| D14 | No Evidence Base parameter is used anywhere | Evidence-informed: 0 of 31 parameters model-ready | - |
| D15 | `revision` switches in `methodology.yml` reproduce the 0.9.0 rule for maturity and within-constraint combination one at a time, so each change's effect can be measured (scripts/61) | Convention | - |

## 3. What 0.10.0 does not change

Need profiles (weights and gateways), the constraint and instrument taxonomies, the instrument x constraint fit
matrix, the stage matrix, materiality and coverage rules, the announcement and no-objective caps, the gateway cap,
the policy gap, the competitiveness gap, support intensity, records and contexts. Records need no new fields: the new
evidence fields (`enforcement`, `partner_treatment`, stockpile prerequisites, `geography` in contexts) are optional
and unknown until recorded.

## 4. Uncertainties

- **Diagnostic rules are priors.** Their direction follows the GABRIEL stage table and definitions; their size (x 0.25)
  is a convention. Section 6 shows how much results move when the rule set changes.
- **Max within a constraint may understate** genuinely partial instruments that together close one gap (a guarantee
  and a grant each covering half the capital-cost gap). Materiality evidence on gap coverage would settle such cases;
  it is observed on 21 records.
- **Interaction rules match on archetype and stage**, not on the actual products. An upstream tariff on one Grid
  material is matched to all Grid support downstream. Findings say "may" and list the records.
- **Interoperability uses positions of the 19 assessed economies only**; strong partners outside the G20 (Netherlands,
  Taiwan for some cells) are not seen. `partner_treatment` is unrecorded, so most protection findings read
  "depends on target".
- **The evidence layer inherits the Evidence Base's artefacts**: package-level attribution (189 of 280 policy cases
  are multi-instrument) and barrier tags that record intent, not tests. Both categories are shown.
- **Everything in the Evidence Base is AI-provisional.** No finding is researcher-verified.

## 5. Outstanding research questions

1. Do diagnostic rules by maturity match NEIS's own reading of which barriers bind? (A short review sheet of the 15
   rules, as for earlier versions.)
2. Which geography calls are worth making (supplier base, grid or port remoteness, resource endowment), from which
   data (the AIZ sub-national module)?
3. Can the Evidence Base attribute package findings to instruments (the `instrument_attribution` field is empty on
   all 965 findings)?
4. Gateway requirements with no evidence (network before deployment; credit backed by revenue in the stated
   direction) are the obvious next search targets, as the sequencing review says.
5. Enforcement, partner treatment and stockpile prerequisites need record-level evidence before their dimensions
   move scores.
6. Should a documented conflict ever reduce strength? 0.10.0 says no until an interaction effect is measured
   (P-interaction_effects is a data gap).

## 6. Results: 0.9.0 against 0.10.0 on 19 sets

Run on 2026-12-13/14 with `scripts/61_compare_ips_methodologies.R`: the 0.9.0 baseline is a fresh scripts/44 run of
main (dea51163) on all 19 sets; the 0.10.0 runs use the same records, contexts and AIB need table. 1,254 cells, 663 with
policy records. Variants switch the 0.10.0 elements on one at a time, so each change is measured on its own.

Re-run on 2026-12-21 after merging main (21f2b7b6, GTA NIPO January 2027 extract, #439) against a fresh 0.9.0 run on
the same records: every cell score, country mean and rank below is unchanged. The one new record (EU-HYBRID-SAFEGUARD,
in the DEU, FRA and ITA sets) shares the trade-remedy mechanism with EU-BEV-CVD on EV Assembly, so it adds evidence but
no coverage. It adds three records with observed exit logic (section 1.1) and moves the evidence-layer shares in
section 6.3 by less than 0.1 points.

### 6.1 Country means

| Economy | 0.9.0 | 0.10.0 | Delivery split | Maturity term removed | Diagnostic reweighting | No stacking within a constraint | Rank 0.9.0 -> 0.10.0 |
|---|---|---|---|---|---|---|---|
| United States | 30.8 | 29.4 | +0.71 | +0.45 | -0.20 | -2.32 | 1 -> 1 |
| France | 18.6 | 18.3 | +0.05 | +0.47 | -0.06 | -0.75 | 2 -> 2 |
| India | 16.8 | 17.0 | 0.00 | +0.86 | -0.08 | -0.53 | 3 -> 3 |
| Canada | 16.0 | 16.3 | +0.07 | +0.98 | +0.02 | -0.77 | 4 -> 4 |
| Japan | 15.0 | 16.3 | +0.15 | +1.67 | +0.06 | -0.61 | 6 -> 5 |
| Germany | 15.8 | 16.2 | +0.03 | +1.09 | +0.14 | -0.90 | 5 -> 6 |
| Italy | 13.4 | 14.6 | +0.05 | +1.75 | +0.03 | -0.62 | 8 -> 7 |
| Korea | 13.5 | 13.6 | +0.19 | +0.59 | +0.18 | -0.83 | 7 -> 8 |
| Brazil | 12.1 | 12.8 | 0.00 | +0.90 | +0.02 | -0.25 | 9 -> 9 |
| China | 10.8 | 12.2 | +0.04 | +1.71 | +0.73 | -1.05 | 11 -> 10 |
| United Kingdom | 11.0 | 10.8 | +0.04 | +0.49 | +0.03 | -0.68 | 10 -> 11 |
| Australia | 10.0 | 9.6 | +0.10 | +0.55 | 0.00 | -1.02 | 12 -> 12 |
| Türkiye | 8.3 | 9.0 | 0.00 | +0.68 | +0.19 | -0.17 | 13 -> 13 |
| Russia | 7.5 | 7.6 | 0.00 | +0.42 | -0.19 | -0.15 | 14 -> 14 |
| Mexico | 6.3 | 7.2 | 0.00 | +0.65 | +0.29 | 0.00 | 15 -> 15 |
| South Africa | 5.2 | 6.4 | 0.00 | +1.10 | +0.02 | 0.00 | 16 -> 16 |
| Indonesia | 4.6 | 5.4 | 0.00 | +0.64 | +0.30 | -0.07 | 18 -> 17 |
| Saudi Arabia | 5.0 | 5.1 | 0.00 | +0.44 | 0.00 | -0.28 | 17 -> 18 |
| Argentina | 3.5 | 4.2 | +0.04 | +0.95 | -0.18 | -0.06 | 19 -> 19 |

The ordering is stable: no economy moves more than one place. Means move little because most cells have no or few
records; the change is concentrated in cells.

### 6.2 Cells

Of 663 cells with records, 151 move by 5 points or more (122 by 5-10, 20 by 10-20, 9 by 20 or more); 269 rise, 190 fall,
204 stay within a point. By element, over cells with records:

| Element | Mean change | Cells up >= 5 | Cells down >= 5 |
|---|---|---|---|
| Delivery & discipline split (D9-D11) | +0.15 | 0 | 0 |
| Maturity term removed (sub-score, context fit, cap; D2-D3) | +1.63 | 117 | 25 |
| Diagnostic reweighting (D2, D2a) | +0.13 | 11 | 5 |
| No stacking within a constraint (D6) | -1.10 | 0 | 45 |

**Why they move.**

1. **The delivery split barely moves scores** because the delivery evidence is so sparse (section 1.1). Its value is in
   what it asks reviewers to record.
2. **Removing the maturity term is the largest effect, both ways.**
   - *Up:* cells where 0.9.0 marked support as the wrong maturity for a capability the country does not yet have.
     Electric Grid Extraction in Germany, France and Italy ("research" at home) rises from 0 to 24: its only record, the EU
     Critical Raw Materials Act's permitting provisions, covers the cell's gateway constraint (land, permits and consent),
     but 0.9.0 rated permitting reform at research maturity 0/3 and zeroed it. Argentine nuclear Components and Assembly rise from 0 to 17. The instrument x maturity table had
     zeroed support for building industries that are new to a country. The Evidence Base says this table is untested,
     and that the catch-up evidence concerns exactly such industries.
   - *Down:* cells where a strong maturity fit averaged up a weak stage fit. Gas Recovery in Germany, France and Italy
     falls from 41 to 18; it is covered only by the EU ETS (stage fit 0.17 at Recovery) and the methane regulation
     (0.33). Without the averaging, the instrument x stage table carries its full weight, so its draft Recovery
     judgements now matter more (question 7 below).
3. **Diagnostic reweighting is small on today's sets.** With the frontier fix (D2a), no early-stage rule fires: every
   technology x stage has at least one assessed economy at scale-up or beyond. The rules that fire are technology
   performance risk at mature maturity (63 cells) and the leader rules on learning-curve and import-price gaps (22 and
   21 cells). China gains most (+0.73): Batteries Refining (leader) rises from 22 to 38 (+4.8 from the maturity term, +10.6 from
   reweighting). Its battery and metals capital grants cover capital cost, and its critical-mineral export controls
   cover import dependence and external constraints; these now carry the weight that the leader rules took from the
   learning-curve and import-price gaps. The 0.9.0 method marked leaders
   down twice (position fit 1/3 and windfall additionality); 0.10.0 does it once, through the diagnosis, plus the
   windfall default.
4. **No stacking reward lowers every economy with several instruments on one constraint**, most of all the United States
   (-2.3): Wind Components (66 to 52) and EV Refining (68 to 59) were credited for production credits, grants and
   loans together on the same capital-cost or learning-curve gap.

**Sensitivity.** Setting the diagnostic factor to 0.5 or 0 changes no country mean by more than 0.4, because few rules
fire. Competitiveness classes change in 20 cells: 5 needed but missing -> partly met, 5 not needed -> beyond need,
3 partly met -> needed but missing, 3 not needed -> security-led, 4 others.

### 6.3 The new assessments (cells with records)

| Assessment | Result |
|---|---|
| Coherence | 126 cells have a documented conflict (mostly upstream protection against a supported downstream stage; United States 23, Germany and Italy 12, Canada and France 11, India 10); 23 a hypothesised conflict; 93 overlapping or substitute support; 166 no documented interaction; 255 one record |
| Gateway requirements | 176 cells have at least one unmet requirement: protection without learning potential (68 cells, mostly protection of mature industries), credit without revenue backing (63), deployment support without grid access (33), restriction without capacity (17), protection without demand (14), volume support before proven technology (10) |
| Interoperability | 129 cells may undermine a strong partner (content rules, subsidy races), 88 reinforce partners (open demand support), 67 conditional (controls, tariffs with unknown target), 306 no partner interaction, 73 not assessed (China, Russia) |
| Evidence layer | No coverage rests on an instrument whose evidence is favourable only. On average 71% of a cell's coverage rests on instruments with contested or negative evidence and 28% on instruments with no empirical evidence (gap or theory only) |

The evidence-layer result is the clearest statement of section 1.2: the Evidence Base cannot yet separate instruments
by effectiveness, so no weight could defensibly be built from it.

### 6.4 Questions this comparison adds for NEIS

7. **Should the instrument x stage table follow the maturity table?** The brief asks that supply-chain position inform
   the diagnosis, not prescribe instruments. 0.10.0 keeps stage fit in scoring because the same constraint means
   different things at different stages (a tariff's "demand creation" is demand for domestic producers, not deployment
   demand) and because reach (direct or indirect) is a fact. Since the maturity average no longer dilutes it, the draft
   stage judgements now carry full weight (gas Recovery above). Reviewing its Recovery and Deployment columns comes
   before deciding.
8. **Should context maturity be split?** Many cells record "research" or "FOAK" for a capability that is new at home but
   mature globally. 0.10.0 derives the frontier from the assessed economies; an explicit `technology_maturity` field
   beside the domestic call would be cleaner and would cover technologies whose frontier lies outside the G20.
