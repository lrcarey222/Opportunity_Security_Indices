# NEIS Industrial Policy Evidence Base

A structured, extensible evidence base on which industrial-policy instruments work, against which investment barriers,
under which conditions, in which combinations, and with what consequences. It is built to test NEIS's own claims and
can conclude that they are unsupported.

**Status (v0.1.0, 2026-12-09):** minimum viable corpus of foundational studies extracted by AI agents with an
independent AI second-pass check of estimates and headline findings. **Nothing is researcher-verified yet.** Treat all
categories, quality ratings and claim confidences as provisional.

## Documents

| Document | Contents |
|---|---|
| [NEIS_DECISION_SHEET_2026-12.md](NEIS_DECISION_SHEET_2026-12.md) | 17 decisions for NEIS on product changes proposed by the Evidence Base (answer sheet: https://claude.ai/artifact/KNvUrkhRM8RL4iycUetBDf) |
| [POLICY_IMPLICATIONS_REPORT.md](POLICY_IMPLICATIONS_REPORT.md) | Where the evidence changes NEIS recommendations, reinforces methodology, and remains uncertain (start here) |
| [REVIEW_QUEUE.md](REVIEW_QUEUE.md) | Ranked researcher-review queue (100 records) with source locations |
| [EVIDENCE_BASE_ARCHITECTURE.md](EVIDENCE_BASE_ARCHITECTURE.md) | Purpose, repository audit, place among NEIS products, data model, code layout, verification, integration contracts |
| [LITERATURE_REVIEW_PROTOCOL.md](LITERATURE_REVIEW_PROTOCOL.md) | Sources, search protocol, screening, citation tracing, update workflow |
| [EVIDENCE_QUALITY_FRAMEWORK.md](EVIDENCE_QUALITY_FRAMEWORK.md) | Designs, credibility dimensions, bias risks, applicability, synthesis categories |
| [POLICY_TAXONOMY_CROSSWALKS.md](POLICY_TAXONOMY_CROSSWALKS.md) | Instruments, barriers, rationales, maturity, outcomes mapped to the IPS ontology; proposed extensions |
| [DATA_DICTIONARY.md](DATA_DICTIONARY.md) | Every table and column |
| [REVIEW_GUIDE.md](REVIEW_GUIDE.md) | Researcher review workbook: build, review, import, apply |
| [PAM_EXPORT_SPECIFICATION.md](PAM_EXPORT_SPECIFICATION.md) | Portfolio Allocation Model contract and the verification gate |
| [INSTRUMENT_EFFECTIVENESS_REVIEW.md](INSTRUMENT_EFFECTIVENESS_REVIEW.md) | Instrument-by-barrier synthesis, additionality, design features |
| [DESIGN_GUIDANCE.md](DESIGN_GUIDANCE.md) | Conditional design guidance: instrument x constraint x condition x complement x cost, prerequisites vs complementarities, design rules (single/primary-attributed evidence only) |
| [POLICY_COMPLEMENTARITIES_AND_CONFLICTS.md](POLICY_COMPLEMENTARITIES_AND_CONFLICTS.md) | Interaction module |
| [POLICY_SEQUENCING_REVIEW.md](POLICY_SEQUENCING_REVIEW.md) | Sequencing module and gateway conditions |
| [INSTITUTIONAL_EVIDENCE_REVIEW.md](INSTITUTIONAL_EVIDENCE_REVIEW.md) | State capacity and political economy |
| [INTEROPERABILITY_EVIDENCE_REVIEW.md](INTEROPERABILITY_EVIDENCE_REVIEW.md) | International consequences and coordination |
| [US_POLICY_EVIDENCE_REVIEW.md](US_POLICY_EVIDENCE_REVIEW.md) | What the corpus shows on the 2021-26 US programmes (IRA, IIJA, CHIPS, ARP) and the 2025 OBBBA reversal, by law and evidence tier |
| [NEIS_CLAIM_ASSESSMENT.md](NEIS_CLAIM_ASSESSMENT.md) | The 14 NEIS propositions against the evidence |
| [sectors/](sectors/) | Sector evidence reviews |
| [RESEARCH_GAPS_AND_PRIORITIES.md](RESEARCH_GAPS_AND_PRIORITIES.md) | What is missing and what to do next |
| `data/evidence_base/discovery/newsroom_request_list_3.csv` | Round-3 targeted discovery (35 items, NR3 ids; 24 free not yet extracted) |
| [NEWSROOM_REQUEST_LIST.md](NEWSROOM_REQUEST_LIST.md) | 190 studies to add next (incl. 65 on ARP, IRA, IIJA and CHIPS), with full-text request status (CSV in `data/evidence_base/discovery/`) |
| [NEWSROOM_REQUEST_LIST_2.md](NEWSROOM_REQUEST_LIST_2.md) | Round-2 request list: 63 screened citation leads (NR2 ids), 22 to request |
| [IMPLEMENTATION_REPORT.md](IMPLEMENTATION_REPORT.md) | What was built in v0.1.0 |

## Running it

R only needs `yaml`, `jsonlite` and `curl` (Rscript path on the NEIS Windows machines:
`C:/Users/<you>/AppData/Local/Programs/R/R-4.4.1/bin/Rscript.exe`).

```
Rscript scripts/50_build_evidence_base.R --check                 # validate everything, write nothing
Rscript scripts/50_build_evidence_base.R --files zwick2017tax.yml # validate one record while editing
Rscript scripts/50_build_evidence_base.R                         # compile, validate, synthesise, export
Rscript scripts/52_build_evidence_explorer.R                     # outputs/evidence_base/explorer.html
Rscript scripts/53_query_evidence.R --preset all                 # the nine example policy questions
Rscript scripts/53_query_evidence.R --barrier demand_uncertainty --maturity first_commercial
Rscript scripts/51_discover_literature.R                         # run the search protocol (appends the log)
Rscript scripts/60_evidence_review_pack.R                       # researcher review workbook (--import to read one back)
```

Tests: `testthat::test_file("tests/testthat/test-evidence-base.R")`.

## Research workflow

1. **Discover**: `scripts/51` (OpenAlex) and citation leads (`data/evidence_base/discovery/`). Check
   `possible_version_of` before adding anything: a published version updates the existing record.
2. **Extract**: copy `data/evidence_base/STUDY_TEMPLATE.yml` to `studies/<study_id>.yml`. Separate findings for what
   a policy achieved and what it did not. Estimates only with a precise source location. Write `"null"` in quotes.
3. **Validate**: `scripts/50 --files <file>` until there are no errors.
4. **Second-pass check**: someone other than the extractor checks every estimate (sign, magnitude, units, population,
   treatment, horizon, uncertainty, design, the authors' own interpretation) and sets `source_checked`.
5. **Researcher verification**: through the review workbook (`REVIEW_GUIDE.md`); decisions are stored as ledgers in
   `data/evidence_base/reviews/` and applied by `scripts/50`.
6. **Curate**: add or update interactions, sequencing, institutional, interoperability cases and claim links in
   `data/evidence_base/curated/`; update the claim's `last_review_date` and add a `history` line.
7. **Parameters**: a researcher may approve a parameter only after its source estimates reach
   `approved_for_model_calibration`.
8. **Rebuild** (`scripts/50`, `scripts/52`) and commit. Git history keeps earlier assessments.
