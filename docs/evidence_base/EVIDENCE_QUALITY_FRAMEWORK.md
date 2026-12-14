# Evidence quality framework

Adapted from risk-of-bias practice (Cochrane RoB 2 and ROBINS-I), the GRADE distinction between certainty and
indirectness, and causal-inference practice in applied economics. Adapted for industrial policy, where most credible
evidence is quasi-experimental or structural, interventions are rarely replicated, and transferability across
countries, technologies and periods is usually the binding question.

**All quality assessments in version 0.1.0 are AI-provisional** (`assessed_by: ai_provisional`) until a named
researcher reviews them.

## 1. Three things kept apart

1. **Research design** (what kind of evidence): `research_designs.csv`, at study level (all designs used) and
   `causal_designation` at finding level.
2. **Methodological credibility** (how far to trust it): 11 dimensions + 11 bias risks per study.
3. **Policy applicability** (how far it transfers to contemporary US industrial policy): `us_applicability`, rated
   separately. A study can be internally credible and poorly transferable; Juhász (2018) on the Napoleonic blockade is
   the canonical example.

No total or composite quality score is computed anywhere in the code.

## 2. Designs and what they establish

| Evidence class | Designs | Establishes | Does not establish |
|---|---|---|---|
| experimental | RCT | Observed causal effect in the trial population | Effects at scale or in other populations |
| quasi_experimental | RD, DiD, event study, IV, synthetic control, natural experiment | A local causal effect under the design's assumptions | Transfer to other industries, countries, periods or policy intensities |
| structural | Estimated structural model | Counterfactuals (welfare, alternative policies) conditional on the model | Anything outside the model's functional forms; identification still matters |
| model | Calibrated, general equilibrium, engineering-economic, project-finance | Quantitative implications of a mechanism | An observed effect |
| observational | Observational regression, descriptive statistics | Conditional associations and magnitudes | Causation, unless a second design identifies it |
| qualitative | Institutional case study, historical comparative, qualitative | Mechanisms, implementation detail, sequencing in practice | Average effects |
| theory | Theory | A mechanism under stated assumptions | That the mechanism operates or matters in practice |
| synthesis | Literature review, meta-analysis | The state of a literature | Independent evidence (reviews are never counted as extra studies) |
| evaluation | Government audit or programme evaluation | Delivery, cost and stated outcomes | Causal effects, unless it uses a quasi-experimental design (recorded as a second design) |

The validator enforces: `causal_experimental` requires an RCT; `causal_quasi_experimental` requires one of the
quasi-experimental designs; `causal_structural` requires a structural model; theory/review-only studies cannot carry
empirical designations; effect-estimate types must match the finding's designation (an observed causal estimate cannot
hang off a modelled finding).

## 3. Credibility dimensions (rating: high / moderate / low / very_low / not_applicable / unclear)

internal_validity, identification_strategy, measurement_quality, counterfactual_credibility, sample_coverage,
statistical_uncertainty, robustness, external_validity, transparency_reproducibility, conflicts_of_interest
(high = no concern identified), neis_relevance. Each rating carries a one-line reason.

## 4. Bias risks (level: low / some_concerns / high / unclear / not_applicable)

selection_bias, policy_endogeneity, reverse_causality, omitted_variables, pre_trend_violation, anticipation_effects,
treatment_heterogeneity, spillovers_to_controls (SUTVA), survivorship_bias, publication_bias, model_dependence.

Industrial-policy specifics reviewers should check:
* **Policy endogeneity**: targeted sectors and regions are chosen because of their prospects or their distress.
* **Spillovers to controls**: displacement across firms or regions makes DiD estimates overstate national effects
  (local multipliers are not national gains: Kline and Moretti 2014; Slattery and Zidar 2020).
* **Survivorship**: success stories (Korean HCI, Chinese solar) are observed; failed programmes are less studied.
* **Publication bias**: favourable findings on programmes the authors helped design; agency self-evaluations.
* **Model dependence**: welfare conclusions from structural models hinge on elasticities and returns-to-scale
  assumptions (Bartelme et al.; Barwick et al.).

## 5. From findings to synthesis categories (rules in `R/evidence_base/eb_synthesis.R`)

Findings are grouped by instrument x barrier (evidence map) and instrument x outcome category. Within a group:

| Category | Rule |
|---|---|
| evidence_gap | No findings |
| theoretical_only | Findings exist but none empirical (theory, modelled, synthesis only) |
| adverse | All empirical findings adverse to the policy objective |
| null | All empirical findings null |
| mixed | Empirical findings disagree (favourable with null or adverse, or any finding assessed mixed) |
| supported | Favourable only, from at least two independent studies with causal or structural identification |
| conditional | Favourable only, but from one study or without causal identification |

The category is a description of the corpus, not a verdict on the instrument. Every row carries its study and finding
ids, counts by direction, and the number of source-checked findings.

### Instrument attribution (since 2026-12-12)

Most evaluated programmes combine several instruments. A finding is credited to an individual instrument only when its
`instrument_attribution` is `single` (one instrument, or the study isolates it) or `primary` (credited to the policy
case's `primary_instrument`; the other instruments are context). `package` findings describe the bundle. They are
reported in each evidence-map cell (`n_package_findings`, `package_finding_ids`) but never decide an instrument's
category. Cells with only package evidence are categorised `package_evidence_only`. When the field is missing, a
finding on a one-instrument case counts as `single`, and one on a multi-instrument case counts as `package`.

### Contradiction versus qualification

A claim link with stance `contradicts` also records `strength`. `genuine_contradiction` means the finding shows the
tested formulation of the claim to be false in the setting studied. `qualification` means it only narrows the scope.
Qualifications are better recorded with stance `qualifies`.

## 6. Policy applicability

`us_applicability` asks: would this result plausibly hold for contemporary US policy at the scale and in the market
structure NEIS is analysing? It considers period, country income and institutions, firm types, technology maturity and
the policy's intensity. Applicability is reported beside, never inside, the credibility assessment.

## 7. Verification

See the status ladder in `EVIDENCE_BASE_ARCHITECTURE.md` section 6. For quantitative estimates, the second pass checks
sign, magnitude, units, population, treatment definition, time horizon, statistical uncertainty, causal versus
descriptive versus modelled status, and that the authors actually make the interpretation assigned to them.
