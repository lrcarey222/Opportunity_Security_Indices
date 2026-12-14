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

---

# v0.2: Handbook readiness pass (2026-12-14)

A targeted data-quality pass for the January 6 Handbook. No new architecture beyond what the pass needed: five coverage
bases, an IPS comparison table, policy snapshots, structured financial positions and a congressional function map.

## 1. Sector and supply-chain matching

**Method.** Six research batches re-mapped all 151 programs from statute, implementing regulations, agency program
documents, solicitations and award data, replacing every earlier Atlas sector row. Inherited IPS analyst mappings are now
a comparison layer only (`ips_sector_rows`, `v02_ips_comparison.csv`), never counted as coverage. See METHODOLOGY section 6.

**Result.** 618 sector rows (391 source-checked, 227 extracted by AI): 282 formal eligibility, 151 explicit targeting,
157 observed use, 22 indirect enabling, 6 potential applicability. 223 rows name an AIB chain node; every row records
eligibility conditions and, where relevant, validity dates. 29 programs are recorded as horizontal (one row, not spread
across sectors).

**Before and after, priority sectors** (programs; v0.1 counted IPS mappings as coverage):

| Sector | v0.1, any basis | v0.1, independently sourced | v0.2 formal eligibility or targeting | v0.2 observed use | v0.2 indirect or potential |
|---|---|---|---|---|---|
| Critical minerals and rare earths | 47 | 7 | 29 | 15 | 0 |
| Batteries and energy storage | 32 | 4 | 30 | 15 | 4 |
| Electric vehicles | 39 | 5 | 24 | 16 | 6 |
| Grid equipment and electrical infrastructure | 31 | 3 | 25 | 14 | 1 |
| Nuclear energy | 15 | 2 | 18 | 7 | 2 |
| Solar | 27 | 4 | 29 | 8 | 2 |
| Wind | 24 | 2 | 19 | 8 | 3 |

The full table (all 18 sectors) is `outputs/institutional_atlas/tables/v02_coverage_before_after.csv`.

**IPS comparison.** 324 inherited mappings reviewed: 224 confirmed, 34 reclassified (indirect rather than direct), 18 too
broad, 2 outdated, 36 unsupported, 10 not reviewed. Against the independent rows, 235 cells are independently supported, 16
have only indirect or potential support and 73 have no independent evidence. At cell level, 92 v0.1 program-cells have no
v0.2 evidence and 184 cells are newly evidenced (`v02_cell_changes.csv`). Recommended corrections to the IPS inventory (92
items) are in `IPS_CORRECTIONS_RECOMMENDED.md`; the IPS files and scoring method are unchanged.

Examples of corrections: DPA Title III battery awards are mine-stage, not refining; the black-mass rule is a DPA Title I
allocation order, not an export control; the Hemlock CHIPS award is semiconductor-grade polysilicon, not solar; methane
rules cover extraction, refining and equipment, not recovery; Project Vault and the Supply Chain Resiliency Initiative name no
specific minerals.

**Matrices and exhibits.** Three coverage matrices (views `coverage_formal_targeting_*`, `coverage_observed_*`,
`coverage_indirect_potential_*`; Exhibits 5a-c). Sector maps (Exhibit 6) use independently sourced direct coverage.

## 2. Program status and policy evolution

21 of the 46 programs previously recorded as unknown now have a documented status (14 active, 7 administering past awards
only); four others changed status (for example 48C allocations: funding exhausted). 25 remain unknown, mostly DOE research
offices after the 2025-26 reorganisation, individual DOE grant programs after the 2025 award terminations (DOE published no
list), state bundles, USDA New ERA (pages blocked) and the FY2026 NDAA battery-sourcing rule (enacted, applies from 2028).

Every program carries snapshots for 1 January 2021, 1 January 2024 and 13 December 2026. December 2026 relative to January
2024: 39 new, 21 expanded, 25 restricted, 7 discontinued, 36 unchanged, 23 unknown (`v02_snapshots.csv`; Handbook 9.2).

## 3. Institutional resources and delivery capacity

Structured financial positions for the Office of Energy Dominance Financing (Title XVII, ATVM), the DPA Title III program,
EXIM, DFC, the Office of Strategic Capital and CHIPS for America (45 entries; measures never added): statutory ceilings,
available funding and credit subsidy, outstanding commitments, remaining authority, historical deployment, annual
appropriations, budget requests and staffing (Budget Appendix FTE for four). Six FY2027 budget proposals that research
recorded as appropriations or ceilings were recoded as `budget_request`; a validation rule now prevents this.

Spending tracker extension (DFC, NSF, TVA, ARC and others) is assessed in `SPENDING_TRACKER_EXTENSION.md`; no tracker files
were changed.

## 4. Congressional mapping

All 78 inferred authority-committee links reviewed and 10 missing links added: 30 upgraded to stronger evidence (reported or
marked-up bills, rule interpretation, formal rule), 23 contested (both readings recorded), the rest kept as inferred for
review. Links by basis: formal rule 98, rule interpretation 56, reported or marked up 28, appropriations allocation 25,
inferred 47. New function map: committee x policy function x layer (formal jurisdiction, inferred jurisdiction,
appropriations, oversight, legislative activity) and committee x sector x layer (`v02_congress_*`). The 119th Congress
baseline is unchanged; `CONGRESS_120_UPDATE.md` gives the reproducible update procedure.

## 5. Verification and reconciliation

The ten benchmark records were re-read against primary sources and corrected where needed (DPA: a second lapse interval,
P.L. 119-37 sec. 130; BUILD Act lapse 2025-10-05 to 2025-11-12; 2025 Section 232 proclamations; 45X phase-out wording; CHIPS
funding category left open). Handbook claims and their verification state: `review_queue/batch_notes/v02_verify_handbook_claims.md`.

Fixed in the build: the benchmark money table no longer sums unlike statutory lines (they are listed line by line in
Appendix F); sectors without a stage list (hydrogen, geothermal, oil gas and coal) now match their technologies (a v0.1 bug).
New validation: coverage bases, validity dates, blanket potential-applicability mapping, observed use without a source,
IPS review verdicts, snapshot dates and changes, financial-position measures and sources, budget proposals recorded as
enacted amounts, active programs whose authorities have all lapsed. Source-checked (an AI agent fetched the source) is never
shown as researcher verification.

## 6. Handbook

Part III is rewritten as concise synthesis with labelled statement types (documented facts, empirical findings, analyst
classifications, unresolved questions) and exhibits; exhaustive tables moved to Appendices A-F. Profiles, sector maps,
congressional matrices, exhibits and the explorer are regenerated.

## 7. Priorities

**Human verification, in exhibit order:** Exhibit 4 / Handbook 8.3 financial positions (budget documents); Exhibits 5-6
sector coverage for the seven priority sectors (227 rows extracted by AI); the benchmark table and Appendix F; Exhibits 7-8
contested and inferred committee links; the 25 programs still unknown.

**Evidence gaps:** DOE award terminations since 2025; EXIM after 2026-12-31; DPA authority during the lapse intervals; DFC
and other institutions with no Evidence Base findings; current staffing for DPA Title III and the Office of Strategic Capital.

**Required upstream changes (recommendations):**
- IPS inventory: the 92 items in `IPS_CORRECTIONS_RECOMMENDED.md` (mappings, status, archetypes); needs NEIS sign-off because
  scores change.
- Federal spending tracker: re-check attribution flagged by research (Georgia Power / Southern loans attributed to the LPO
  nuclear record; transmission loans tagged to IRA sec. 50151; BLM operating accounts counted under two programs) and consider
  the extensions in `SPENDING_TRACKER_EXTENSION.md`.
