# US Industrial Policy Institutional Atlas: methodology

Status: v0.1.0, 2026-12-13. AI-provisional.

## 1. Research protocol

Records were drafted by 18 research agents, one per registry batch (four institution batches, three authority batches,
four program batches, House and Senate committees, two legislation batches, appropriations accounts, evidence links,
international arrangements), each followed by an independent checker that re-fetched primary sources for the
10-23 highest-risk claims and corrected the batch in place. A second pass checked the ten benchmark records,
cross-record consistency and descriptive language (see IMPLEMENTATION_REPORT.md).

Sources, in order of authority: U.S. Code (GovInfo editions; the LII mirror where uscode.house.gov refused automated
access), enrolled public laws on GovInfo, eCFR and the Federal Register API, executive orders and proclamations,
House Rule X (119th) and Senate Rule XXV (S. Doc. 117-9, the latest revised print), GovInfo BILLSTATUS bulk data,
the Congress.gov API, the OMB Budget Appendix (FY2027) and Public Budget Database, agency organisation charts and
program pages, GAO / IG / CRS reports. Secondary press was used only as a lead and is marked `secondary` (13 of 561
sources).

## 2. Verification ladder

| Status | Meaning |
|---|---|
| `ai_extracted` | drafted by an agent; not confirmed against a fetched primary source in this pass |
| `source_checked` | an agent fetched the cited primary source and it confirmed the recorded values |
| `researcher_verified` | a named NEIS reviewer confirmed it (none yet) |

`conflict: conflict_flagged` marks records where sources disagree; both values are kept in the record and the item is
priority 1 in the review queue. Nothing is silently reconciled.

## 3. Institutions

Statutory mandate and current operational functions are separate fields. Operational status records the 2025-26
reorganisations as found (e.g. DOE's Office of Critical Minerals and Energy Innovation replacing EERE, the Office of
Energy Dominance Financing replacing LPO, Grid Deployment Office programs moving to the Office of Electricity). Master
ids were fixed before research; where an office was renamed the id is kept and the change is in `history`.

## 4. Statutory authorities

Authority is recorded only from statute, regulation or executive instruments, never inferred from activity or strategy
documents. `legal_status` distinguishes in force, amended, phasing out (statutory end date in the future), expired,
repealed, terminated, litigated and proposed. `expiration` is reserved for sunsets of the authority itself; the end of
an authorization-of-appropriations period is recorded separately (`authorization_of_appropriations_through`).
Open legal questions are listed in `interpretation_flags` and copied to the review queue.

## 5. Programs, roles and money

* **Program universe.** The 127 US IPS records plus 31 Atlas-minted programs. IPS technology slices of one credit
  (45X, 48E/45Y) are folded into package programs (`US-IRC-45X`, `US-IRC-48E`) with the slices listed in
  `ips_policy_ids`; their crosswalk rows were remapped.
* **Roles.** Eleven roles (authorizer, appropriator, policymaker, administrator, allocator, financier, purchaser,
  regulator, coordinator, evaluator, oversight body). Authorizer/appropriator roles belong to committees, not agencies;
  GAO, CBO, JCT, CRS and IGs may only evaluate or oversee. Several institutions on one program are distinct roles, not
  duplication.
* **Fiscal measures** are never added across types: authorized, appropriated, rescinded, obligated, outlaid, tax
  expenditure (revenue loss / outlays), score estimate, loan authority, loan principal, loan subsidy cost, guarantee and
  equity exposure. Loan principal is exposure, not spending.
* **Fiscal attribution.** Obligations and outlays come from the NEIS federal spending tracker: File B lines linked by the
  tracker's `map_id` or `ips_records`, award-level loan face value and subsidy cost (superseded records dropped), and
  Treasury tax expenditures by provision (each edition's first year, plus the latest edition for later years). A tracker
  row linked to more than one program carries `shared = TRUE` and must not be summed across programs. Exhibit 4
  attributes each program once (financier, else administrator, else allocator).

## 6. Sector and supply-chain coverage (v0.2)

Every program was re-mapped from independent evidence (statute, implementing regulations, agency program documents,
solicitations and award data) to the AIB technology x stage taxonomy, with AIB chain node ids where the evidence names a
node. Five bases are recorded separately and reported as three matrices:

| Matrix | Bases |
|---|---|
| Formal eligibility and explicit targeting | `formal_eligibility` (the law or rules make it eligible), `explicit_targeting` (named as a purpose or priority) |
| Observed program activity and investment | `observed_use` (awards, loans, obligations or claims documented in the sector) |
| Indirect enabling support and potential applicability | `indirect_enabling` (supports an input the sector depends on), `potential_applicability` (broad instrument that could apply on its terms; only for the seven priority areas and only where terms clearly allow it) |

Horizontal programs are recorded once as horizontal (tech `All`) and are not spread across sectors. Eligibility that varies by
product, stage, recipient, geography or date is recorded in `conditions` and `valid_from` / `valid_to`. Inherited IPS
analyst mappings are compared cell by cell with the independent evidence (verdicts confirmed, reclassified, too broad,
outdated, unsupported) and are not counted. Recommended corrections to the IPS inventory are reported separately; the IPS
scoring method is not changed.

## 7. Congressional layer

Three layers, never merged: formal jurisdiction (Rule X / Rule XXV text, cited by clause; `rule_interpretation` where
an oversight plan or jurisdiction statement is the basis; `inferred` otherwise, always queued for review); actual
activity (BILLSTATUS committee referrals, reports, markups, 40 bills since 2018); appropriations (account → House and
Senate subcommittee, from the Appropriations Committees' jurisdiction documents and the acts). Bills are classified
enacted / signed awaiting public law / passed / introduced; proposals never create authority.

## 8. Evidence Base integration

Program and institution links point to existing finding, study, policy-case and institutional-case ids, with an
evidence class (statutory fact, administrative record, descriptive audit, causal research, modelled result,
qualitative institutional) and a theme. Audit findings are descriptive and are presented as such; the Atlas does not
produce performance rankings or counterfactual claims about institutional architecture.

## 9. Validation

`ia_validate()` implements: referential integrity, duplicates, invalid taxonomy ids, missing legal citations, missing
provenance, inconsistent dates, expired authorities recorded as active, proposed legislation recorded as enacted
(including against BILLSTATUS), authorization vs appropriation, double counting, loan principal vs subsidy, role
consistency, unsupported sector coverage, invalid congressional mappings and benchmark presence. View reproducibility is
tested by fingerprinting. The build fails on any error; warnings go to the review queue.
