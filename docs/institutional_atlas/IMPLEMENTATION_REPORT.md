# Institutional Atlas: implementation report (2026-12-13)

Worktree `osi-worktrees/atlas`, branch `feat/institutional-atlas` = origin/main dea51163 + the Industrial Policy Evidence
Base branch (730d6162, unmerged on main; the Atlas links its finding ids, so it must land first or together).

## 1. What was built (deliverables 1-24 of the brief)

| # | Deliverable | Where |
|---|---|---|
| 1-4 | Architecture, methodology, data dictionary, repository audit | `docs/institutional_atlas/` |
| 5 | Institutional registry (82) | `data/institutional_atlas/institutions.yml` |
| 6 | Statutory authority registry (86) | `authorities.yml` |
| 7 | Integrated program and instrument dataset (151 programs) | `programs.yml`, `crosswalks/program_instrument.csv` |
| 8 | Institutions × Tools × Sectors crosswalks | `crosswalks/institution_program_role.csv`, `program_sector_node.csv`, views in `outputs/.../tables/view_*.csv` |
| 9 | Congressional jurisdiction registry (91, 119th) | `committees.yml`, `authority_committee.csv`, `committee_institution.csv` |
| 10 | Legislative provision and authority crosswalks (38 bills, 259 provisions) | `legislation.yml`, `provision_authority.csv`, `legislation_committee.csv` |
| 11 | Appropriations and oversight mapping (98 accounts, 112 appropriation rows) | `appropriations_accounts.yml`, `program_appropriations.csv`, `program_budget_account.csv` |
| 12 | Evidence Base integration (415 links) | `program_evidence.csv`, `institution_evidence.csv` |
| 13-15 | Institution (82), sector (6) and congressional (55) profiles | `outputs/institutional_atlas/*_profiles/` |
| 16 | Machine-readable outputs | `outputs/institutional_atlas/tables/`, `queries/`, `atlas_bundle.json` |
| 17 | Handbook exhibits 1-10 (15 PNGs + data CSVs) | `outputs/institutional_atlas/figures/` |
| 18 | Draft Handbook Part III (chapters 7-10) | `outputs/institutional_atlas/HANDBOOK_PART_III_DRAFT.md` |
| 19 | Interactive Atlas demonstrator (offline) | `outputs/institutional_atlas/explorer.html` |
| 20 | PAM and Sector Roadmap exports + spec | `outputs/.../exports/`, `EXPORT_SPECIFICATIONS.md` |
| 21 | Automated tests (17 tests, 53 expectations) | `tests/testthat/test-institutional-atlas.R` |
| 22 | Human verification queue (313 items, 49 priority 1) | `data/institutional_atlas/review_queue/` |
| 23-24 | Coverage and limitations; this report | `docs/institutional_atlas/` |

International arrangements (44) are an additional registry (`international_arrangements.yml`).

## 2. How it was populated

1. Repository audit (five readers) → reuse map (REPOSITORY_AUDIT_AND_DATA_READINESS.md).
2. Schema, vocabularies and a master id list fixed before research.
3. Congressional source layer pulled programmatically: GovInfo BILLSTATUS for 40 bills (no key) and the Congress.gov
   committee list for the 119th Congress.
4. 18 research batches with an independent checker each (35 agents); staging merged by `ia_merge_staging.py`.
5. Reconciliation: IPS technology slices folded into packages; the DPA status harmonised across batches;
   authorization-of-appropriation periods separated from sunsets; `signed_awaiting_public_law` added for H.R. 1520.
6. Second verification round (four reviewers: two on the ten benchmarks, one cross-record consistency, one language)
   → 44 corrections, 36 applied as data changes, 14 manual review items. It found that two batches had entered ~22
   appropriation lines twice (would have doubled CHIPS and loan-authority totals); the validator now rejects normalised
   duplicates. A final check of the Handbook's benchmark money table then showed the same lines counted twice across
   `programs.yml` funding summaries and the appropriations crosswalk (CHIPS $78bn instead of $39bn); the funding merge now
   counts crosswalk lines only where they exist, with a regression test. Language review: the Atlas narrative was clean; five evidence notes that stated audit judgements in the
   Atlas's voice were reattributed.

## 3. Results of validation and tests

`scripts/71 --check`: 0 errors, 80 warnings (missing account symbols on some appropriation rows, programs without a
linked authority, inferred jurisdiction). `test-institutional-atlas.R`: 53 expectations pass, covering every section-16
rule on a fixture with injected faults, the funding de-duplication, fiscal attribution, view reproducibility, query presets, profiles, exports, and
an integrity test on the real dataset. Explorer checked in a browser (search, detail, matrix drill-down; no console
errors).

## 4. What can go into the January Handbook

* **Ready, with the AI-provisional caveat:** chapter 8 tables (institutions, authorities, legal status), exhibits 1-3,
  the benchmark authority records after legal sign-off, chapter 10 formal jurisdiction (formal-rule rows) and the
  appropriations subcommittee mapping, the legislative activity table, chapter 7 evidence tables (they quote Evidence
  Base findings with their extraction status).
* **Usable with explicit labels:** exhibits 4-6 and the sector profiles (IPS mappings and tracker attribution are
  labelled), exhibits 7-8 (inferred links included; consider showing formal-rule links only).
* **Re-check immediately before publication:** DPA, EXIM, FY2027 appropriations, the 120th Congress committee
  rosters and rules, DOE office structure.

## 5. Highest-priority remaining research and verification

1. Legal review of the ten benchmark records and the 49 priority-1 items (DPA lapse question; EXIM after
   2026-12-31; 45X material-assistance rules; 48C consultation; Title XVII remaining authority by section; OSC
   ceilings; DFC high-income eligibility).
2. Congressional review of the 78 inferred authority-committee links and contested jurisdictions; refresh for the
   120th Congress after 2027-01-03 (`scripts/70 --congress 120`, new committee records).
3. Status of the 46 programs recorded `unknown` (DOE awards after the 2025 terminations, hydrogen hubs, state measures).
4. Formal-eligibility research for IPS-derived programs, replacing reliance on IPS mappings in the six sector maps.
5. Workforce, Manufacturing USA, national laboratory and NSF programs; staffing data.
6. Extend the federal spending tracker to DFC, NSF, TVA and ARC so observed use covers international and innovation
   finance.
7. Evidence gaps: DFC, USTDA, CFIUS, MEP, Manufacturing USA, NRC.
8. Name reviewers and move benchmark records to `researcher_verified`; only then map Atlas records to the PAM
   `authority_status` enum.
