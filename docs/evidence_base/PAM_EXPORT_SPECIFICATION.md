# Portfolio Allocation Model export specification

Schema `neis-evidence-base-pam/0.1.0`. Producer: `scripts/50_build_evidence_base.R` ->
`outputs/evidence_base/pam_export.json` (and `pam_parameter_status.csv` for humans). Consumer: the Portfolio
Allocation Model (not yet in the repository).

## 1. Rule

**A number reaches the model only if a named researcher approved it, and every effect estimate it rests on is at
`approved_for_model_calibration`.** Everything else is exported as a flag without its value. Where evidence is
insufficient the export carries a `data_gap` flag, never an invented coefficient.

## 2. Structure

```json
{
  "schema": "neis-evidence-base-pam/0.1.0",
  "model_ready": [
    {"parameter_id": "P-...", "mechanism": "...", "central_estimate": 0.0, "lower_bound": 0.0, "upper_bound": 0.0,
     "model_units": "...", "original_units": "...", "calibration_status": "observed_estimate",
     "source_estimate_ids": ["study-e1"], "context": "...", "transferability_limitations": "...",
     "permitted_applications": "...", "approved_by": "Name"}
  ],
  "blocked": [
    {"parameter_id": "P-...", "mechanism": "...", "export_status": "blocked_pending_review",
     "calibration_status": "observed_estimate", "source_estimate_ids": ["..."], "model_units": "...",
     "reason": "Value withheld: not approved for model calibration by a named reviewer."}
  ],
  "data_gaps": [
    {"parameter_id": "P-...", "mechanism": "...", "export_status": "data_gap", "model_units": "...", "note": "..."}
  ]
}
```

`export_status` values: `model_ready`, `blocked_pending_review` (not approved), `blocked_unverified_sources`
(approved but a source estimate is below `approved_for_model_calibration`), `blocked_illustrative` (illustrative
values never export), `data_gap`.

## 3. Parameter registry fields (`data/evidence_base/curated/parameters.yml`)

| Field | Meaning |
|---|---|
| `parameter_id` | `P-<mechanism>` |
| `mechanism` | The economic mechanism (e.g. investment response to the tax price of capital) |
| `central_estimate`, `lower_bound`, `upper_bound` | Model-ready value and uncertainty interval or defensible scenario range |
| `original_units` / `model_units` | As reported / as the model uses them; the conversion is described in `conversion` |
| `source_estimate_ids` | Effect estimates the value rests on |
| `estimation_methodology` | How the value was derived from the sources (single estimate, range across studies, meta-analysis) |
| `context` | Original empirical context (country, period, technology, firms) |
| `transferability_limitations` | Why the value may not hold for contemporary US policy |
| `applicable_technologies`, `applicable_geographies` | Scope |
| `permitted_applications` / `usage_restrictions` | What the model may and may not use it for |
| `calibration_status` | `observed_estimate`, `calibrated_assumption`, `illustrative`, `data_gap` |
| `human_approval_status`, `approved_by` | `not_reviewed` / `under_review` / `approved` / `rejected`, and the approver |

## 4. Candidate parameters (version 0.1.0)

The registry lists the mechanisms the brief names (capital investment elasticity, production subsidy response,
investment additionality, demand elasticity, learning rates, cost trajectories, tariff pass-through, input substitution,
disruption effects, knowledge spillovers, agglomeration, infrastructure effects, public-finance additionality, project
completion probability, interaction effects, administrative costs, cross-border spillovers). For each, it either cites
corpus estimates (status `observed_estimate`, approval `not_reviewed`, so **blocked**) or records a `data_gap`.

In version 0.1.0 **no parameter is model-ready**: no estimate has been researcher-verified. The PAM should treat
blocked parameters as unknown and run its scenarios across ranges set by its own documented assumptions, labelled as
such.

## 5. Meta-analysis

Pooling is attempted only when estimates share an estimand, treatment definition and comparable intensity measure. In
the 0.1.0 corpus no mechanism has three or more comparable estimates, so no pooled estimate is produced; narrative
synthesis is used instead. When pooling becomes possible: random-effects or multilevel models (estimates nested in
studies), heterogeneity reported (tau-squared, I-squared), dependence among estimates from one study handled by the
multilevel structure, and small-study/publication bias checked (funnel asymmetry, PET-PEESE) before any pooled value is
proposed for approval.

## 6. Consumer obligations

* Treat absence from `model_ready` as "unknown", not zero.
* Carry `source_estimate_ids` into model outputs so results trace back to evidence.
* Do not apply a parameter outside `applicable_technologies` / `applicable_geographies` without recording the
  extrapolation as an assumption.
