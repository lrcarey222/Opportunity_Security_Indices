# US Industrial Policy Institutional Atlas: architecture

Status: v0.1.0, 2026-12-13. AI-provisional: no record is researcher-verified. Descriptive only.

## 1. Purpose

The Atlas is the institutional foundation for Part III of the US Industrial Policy Handbook 2027 (January 6, 2027
workshop) and, later, for the Portfolio Allocation Model (PAM), Sector Roadmaps, reform-option work, the HSF trade
project and sectoral compacts. In this phase it documents how US industrial policy is organized, authorized, funded,
administered and overseen across the electro-industrial economy. It does not recommend reforms, assess the adequacy of
agencies or prescribe interventions.

## 2. Relational model

```
Congressional committee ──(authority_committee: formal rule / interpretation / inferred)──┐
        │ (legislation_committee: BILLSTATUS referral & activity)                           │
Legislation ──(provisions)──(provision_authority: establishes / amends / appropriates …)──► Statutory authority
                                                                                            │ (institution_authority: decision maker / delegate …)
                                                                                            ▼
Appropriations account ◄──(program_budget_account / program_appropriations)── PROGRAM ◄──(program_authority)
        │ (house/senate subcommittee)                                            │
        ▼                                                                         ├─(institution_program_role: 11 roles)──► Institution
Appropriations subcommittee                                                       ├─(program_instrument)──► IPS instrument
                                                                                  ├─(program_sector_node + IPS mappings + observed use)──► tech × stage / sector / AIB node
                                                                                  ├─(fiscal attribution)──► federal spending tracker ledgers
                                                                                  └─(program_evidence)──► Evidence Base finding / study / case
Institution ──(institution_evidence)──► Evidence Base;  International arrangement ──(arrangement_institution)──► Institution
```

All relationships are many-to-many. The **program** (program, intervention or standing statutory measure) is the unit
of analysis. Matrices, profiles and exports are generated from the registries and crosswalks; none is typed by hand.

## 3. Reuse of existing repository infrastructure

| Need | Reused | Atlas addition |
|---|---|---|
| Policy instruments | `config/industrial_policy/instruments.csv` (32 IPS instrument ids) | `financial_forms` vocabulary (grant, tax credit, loan principal, guarantee, equity, procurement …) recorded beside, never instead of, the instrument |
| Supply-chain stages | `config/supply_chain_stages.yml` / `SUPPLY_CHAIN_STAGES` | `All` for cross-stage rows (fedspend convention) |
| Technologies | the 11 headline technologies (IPS contexts) | `config/institutional_atlas/technologies.csv` mirror, tested equal to the IPS contexts |
| Sectors | `config/partnership_agreements.yml` sector ids | six cross-cutting ids with no prior equivalent (advanced_manufacturing, industrial_infrastructure, workforce, research_testing, clusters, capital_mobilization) in `config/institutional_atlas/sectors.csv` |
| Chain nodes | `config/aib_strategic_compacts.yml` node ids | none |
| Program universe | 127 US IPS records (`policy_id`, `package_id`) | 31 Atlas-minted `US-` program ids for programs IPS does not cover (EXIM, DFC, NDS, CHIPS, MEP, Tech Hubs …); a test forbids collisions |
| Fiscal data | `outputs/federal_spending` (File B lines, awards, Treasury tax expenditures) joined on `map_id`, `ips_records`, tax provision labels | none: no second fiscal database |
| Evidence | Evidence Base `finding_id`, `study_id`, `policy_case_id`, `INST-###` | link tables only |
| Committees | Congress.gov `systemCode` | versioned by Congress |

## 4. Code layout (follows AGENTS.md: pure functions in `R/`, IO in `scripts/`)

| File | Role |
|---|---|
| `R/institutional_atlas/ia_schema.R` | crosswalk columns, required fields, benchmarks, measure classes |
| `ia_compile.R` | registries → tables; IPS mappings → sector rows |
| `ia_fiscal.R` | attribution of tracker rows to programs (shared flags, measure separation) |
| `ia_validate.R` | the section-16 tests as data checks |
| `ia_views.R` | long views with program/authority/source ids per cell; wide matrices |
| `ia_query.R` | eight preset queries |
| `ia_profiles.R`, `ia_handbook.R`, `ia_charts.R` | profiles, Part III draft, exhibits |
| `ia_export.R`, `ia_review.R` | PAM / roadmap / explorer exports; review queue and coverage |
| `ia_congress_parse.R` | BILLSTATUS and Congress.gov parsers |
| `scripts/utils/institutional_atlas_io.R` | all file reading |
| `scripts/70_pull_atlas_congress.R` | GovInfo BILLSTATUS + Congress.gov committee lists → `sources/congress/`, `legislation_committee.csv` |
| `scripts/71_build_institutional_atlas.R` | compile, validate, views, queries, profiles, exports, review queue |
| `scripts/72_build_atlas_explorer.R` | offline single-file explorer |
| `scripts/73_atlas_handbook_exhibits.R` | ten exhibits + `HANDBOOK_PART_III_DRAFT.md` |
| `scripts/74_query_institutional_atlas.R` | query CLI |
| `scripts/utils/ia_merge_staging.py` | merges research batches into the canonical files (population waves only) |
| `tests/testthat/test-institutional-atlas.R` | fixture tests for every validation rule + real-data integrity |

The brief's suggested `R/institutional_atlas/compile.R` etc. are realised as the `ia_*.R` engine plus `scripts/71-74`,
because the repository rule keeps IO out of `R/`. The production AIB scoring engine is untouched.

## 5. Run order

```
Rscript scripts/70_pull_atlas_congress.R          # optional refresh of congressional source tables
Rscript scripts/71_build_institutional_atlas.R    # --check to validate only
Rscript scripts/73_atlas_handbook_exhibits.R
Rscript scripts/72_build_atlas_explorer.R
Rscript scripts/74_query_institutional_atlas.R --preset all
```

`outputs/institutional_atlas/` is versioned (like `outputs/federal_spending`) so the Handbook exhibits can be cited.

## 6. Versioning

Registry records carry `valid_from`, `valid_to`, `as_of` and a `history` list; committees are keyed by
`(committee_id, congress)`. The 119th Congress baseline stays when the 120th Congress records are added. The vocabulary
file carries `as_of` and `baseline_congress`; validation compares expiry dates with `as_of`.
