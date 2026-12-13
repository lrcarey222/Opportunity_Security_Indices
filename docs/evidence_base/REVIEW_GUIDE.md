# Researcher review guide

Everything in the Evidence Base was extracted by AI. Researcher review is what moves a record from AI-provisional to
citable, and it is the only route by which a number can reach the Portfolio Allocation Model.

## 1. Build the workbook

```
Rscript scripts/60_evidence_review_pack.R --tag 2026-12-11
```

This writes `outputs/evidence_base/review_pack/evidence_review_pack_<tag>.xlsx`. It needs python with `openpyxl`; set
`OPSI_PYTHON` to choose the interpreter. The workbook has six sheets:

| Sheet | One row per | Priority 1 |
|---|---|---|
| **Queue** (start here) | about 100 ranked estimates and findings | the top of the ranking (see below) |
| Estimates | effect estimate | used by a Portfolio Allocation Model parameter |
| Findings | finding | causal or structural finding linked to a NEIS claim |
| Claims | NEIS claim (C01-C14) | — |
| Parameters | model parameter | — |
| Guide | instructions | — |

Priority 2 is linked to a claim; priority 3 is the rest.

**The Queue sheet** ranks records by their importance to NEIS recommendations and the Portfolio Allocation Model. The
same list is in `docs/evidence_base/REVIEW_QUEUE.md`. The score adds:

| Component | Points |
|---|---|
| Estimate feeds a model parameter | 6 |
| Cited in DESIGN_GUIDANCE, POLICY_IMPLICATIONS_REPORT or NEIS_CLAIM_ASSESSMENT | 3 |
| Genuine contradiction of a NEIS claim | 4 |
| Each other claim link (up to 3) | 1 |
| Causal or structural identification | 2 |
| Single or primary instrument attribution | 1 |
| Already AI source-checked (quick to confirm) | 1 |
| Abstract-only study | -3 |

Each Queue row gives the source location, the recorded value or direction, and what to check. Queue decisions are
imported like any other sheet. Records already reviewed in earlier ledgers appear in their
reviewed state.

## 2. Review

Reviewers fill only the yellow columns. Each reviewed row needs `decision`, `reviewer` (a named person) and
`review_date`.

| Sheet | Decisions | Optional corrections |
|---|---|---|
| Estimates | verified, corrected, rejected, cannot_check | corrected_estimate, corrected_unit, corrected_estimate_type, corrected_source_location; approve_for_model (yes/no) |
| Findings | verified, corrected, rejected, cannot_check | corrected_assessment, corrected_effect_sign, corrected_causal_designation, corrected_principal_result |
| Claims | agree, partly_agree, disagree | proposed_confidence, proposed_formulation |
| Parameters | approve, reject, needs_more_evidence | — |

What to check for an estimate: sign, magnitude, units, population, treatment definition, time horizon, statistical
uncertainty, whether it is causal, descriptive or modelled, and whether the authors actually make the interpretation
recorded. A correction to an estimate does not change its CI or SE; reject the row and flag it in the note if those
are also wrong.

## 3. Import and apply

```
Rscript scripts/60_evidence_review_pack.R --import <filled.xlsx> --label <initials>
Rscript scripts/50_build_evidence_base.R
```

The import validates the decisions (named reviewer, known ids, valid values) and writes a ledger to
`data/evidence_base/reviews/review_<date>_<label>.csv`. Nothing is written if any row fails validation. `scripts/50`
applies all ledgers in date order and logs every change in `outputs/evidence_base/review_log.csv`. The study YAML files
are never rewritten, so the original AI extraction stays on file.

| Decision | Effect |
|---|---|
| verified / corrected | status `researcher_verified`, `verified_by` = reviewer |
| verified / corrected with approve_for_model = yes (estimates) | status `approved_for_model_calibration` |
| rejected | status `screened`: the record leaves synthesis, claims counts and model exports |
| cannot_check | note only |
| Claims | review status `researcher_reviewed`; proposed confidence and formulation replace the AI ones; history line added |
| Parameters | `human_approval_status` approved, rejected or under_review |

An approved parameter is exported only if every source estimate is at `approved_for_model_calibration`; otherwise the
build stops with an error. A later ledger supersedes an earlier decision on the same record.
