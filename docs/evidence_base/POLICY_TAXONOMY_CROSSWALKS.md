# Policy taxonomy crosswalks

The Evidence Base reuses the Industrial Policy Strength ontology (`config/industrial_policy/`, methodology 0.9.0) and
adds granularity without changing it. Every crosswalk is a CSV in `config/evidence_base/`; the test suite checks that
every IPS id they cite exists, so a rename in the IPS ontology breaks the build rather than silently orphaning evidence.

## 1. Instruments (`instrument_crosswalk.csv`)

79 Evidence Base subtypes in 8 families map to the 30 IPS archetypes. `mapping_quality`:

* `exact`: the same instrument (e.g. `loan_guarantee`).
* `narrower`: the subtype is a variant of the archetype (`accelerated_depreciation` -> `investment_tax_credit`;
  `price_floor` and `contract_for_difference` -> `price_floor_cfd`). Economically meaningful design differences are
  kept: a government-backed price floor is not a guaranteed purchase agreement (`long_term_offtake`), even though
  both reduce revenue uncertainty.
* `approximate`: the closest archetype, with a note (`consumer_subsidy` -> `investment_tax_credit`).
* `none`: no IPS archetype. The `proposed_ips_extension` column names the proposal.

### Proposed IPS extensions (backward compatible: new ids only, nothing renamed)

| Proposed archetype | Why | Evidence that motivates it |
|---|---|---|
| `consumer_purchase_subsidy` | IPS files consumer and deployment credits under `investment_tax_credit`; the evidence on them (pass-through to buyers, network effects with charging, induced upstream cost declines) is distinct from factory investment credits | Muehlegger and Rapson 2022; Li et al. 2017; Gerarden 2023 |
| `rd_tax_incentive` | Tax-side R&D support behaves differently from grants (no selection by the agency) | Literature backlog (not yet in corpus) |
| `international_coordination` (family) | No IPS archetype covers joint procurement, joint stockpiles, mutual recognition, coordinated finance or plurilateral agreements; NEIS's interoperability strategy needs them scored | Bagwell and Staiger 1999; Chen and Mattoo 2008; European Court of Auditors 2022 |

Two cross-cutting codes do not map: `sectoral_policy_package` (studies that evaluate a bundle, e.g. Korean HCI, and
cannot separate instruments) and `horizontal_policy_reference` (comparator for targeted versus horizontal findings).

## 2. Investment barriers (`barrier_crosswalk.csv`)

The 21 barriers in the brief map to IPS constraints (and subconstraints where one exists). Several barriers share an
IPS constraint (`high_upfront_capital`, `high_cost_of_capital`, `construction_risk` and `limited_access_to_finance` all
map to `high_capital_cost`), so the Evidence Base can say which part of a constraint an instrument addressed.

IPS constraints with no barrier counterpart are **rationales or design attributes**, not private barriers:
`rd_underinvestment` (knowledge spillovers), `pricing_externalities` (environmental externality), `split_incentives`,
`behavioural_inertia`, `public_data_gaps`, `fiscal_sustainability`, `incumbent_resistance`, `just_transition`,
`market_design`, `counterparty_credit_risk`, `insurance_risk_transfer`, `end_of_life_circularity`,
`external_constraints`. Studies can still be indexed to them through the rationale crosswalk.

## 3. Public-policy rationales (`rationales.csv`)

12 rationales plus `none_identified`, each classed `market_failure`, `strategic` or `distributional`, mapped to the
IPS constraint that expresses it. **A barrier is not a rationale.** Each policy case records both, and
`rationale_evidence` says whether the study establishes the rationale or merely assumes it. A study showing that a
subsidy induced investment against `limited_access_to_finance` without evidence of credit rationing is recorded with
`rationales: [none_identified]`.

## 4. Maturity (`maturity_phases.csv`)

The brief's eight phases map onto the six IPS/GABRIEL maturity stages:

| Evidence Base phase | IPS maturity |
|---|---|
| discovery, prototype | research |
| demonstration | pilot_demo |
| first_commercial, early_replication | foak |
| industrial_scaling | scale_up |
| mature_competition | mature |
| transition_retooling | transition |

Three dimensions are recorded separately for every policy case: `technical_maturity`, `commercial_maturity`,
`industrial_maturity`, plus TRL/MRL where reported and `global_vs_domestic_maturity` (a technology mature globally can
be first-of-a-kind in the US). IPS's competitive-position axis (leader / contender / lagging / absent / declining) is
recorded in that free-text field for now.

## 5. Technologies and stages

`technologies.csv` maps Evidence Base technology ids to the 11 NEIS technologies (`neis_tech`); studies of
semiconductors, shipbuilding, steel or economy-wide policy carry no NEIS technology and are used for transferability
analysis. Supply-chain nodes use the six NEIS stages plus `cross_stage`.

## 6. Strategic choices

Findings carry the Y&F / AIB strategic choices they inform (`secure`, `preserve`, `catch_up`, `partner`, `accelerate`,
`watch`). This is a relevance tag, not an endorsement of the choice.

## 7. Outcomes

`outcomes.csv` (65 outcomes in 8 categories) is a superset of IPS `effectiveness_metrics.csv`. `activity_measure =
TRUE` marks outcomes (announced investment, capacity, production, employment, exports, deployment) from which
productivity, competitiveness or welfare must never be inferred.
