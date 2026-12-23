# Australian Industrial Policy Institutional Atlas: methodology and data dictionary differences

The Australian Atlas applies the US Atlas brief (`docs/institutional_atlas/`) to the Commonwealth of Australia. It uses
the same engine (`R/institutional_atlas/`), the same relational model, the same taxonomies (IPS instruments, the six
supply-chain stages, the 11 technologies, AIB chain nodes, Evidence Base ids) and the same research rules. This note
records only what differs. Where it is silent, `docs/institutional_atlas/METHODOLOGY.md` and `DATA_DICTIONARY.md`
apply unchanged.

The Atlas stays descriptive. It records what institutions are legally permitted to do, what Parliament has legislated
and appropriated, what has been committed and paid, and what implementation evidence exists. It does not score, rank,
recommend or judge adequacy, and it does not compare Australia with the United States.

## 1. Country layer (engine v0.3)

| Item | US Atlas | Australian Atlas |
|---|---|---|
| Config | `config/institutional_atlas/` | `config/institutional_atlas/aus/` (vocab with a `country:` block; sectors and technologies are exact copies, enforced by a test) |
| Data | `data/institutional_atlas/` | `data/institutional_atlas/aus/` |
| Outputs | `outputs/institutional_atlas/` | `outputs/institutional_atlas/aus/` |
| Program universe | IPS US pilot records | IPS Australia records, `data/reference/industrial_policy/aus/records.yml` (46), plus Atlas-minted `AUS-` ids |
| Fiscal source | NEIS federal spending tracker (`outputs/federal_spending`) | NEIS Commonwealth subsidy-value ledger (`scripts/51_build_aus_subsidies.R`, `data/processed/aus_subsidies/aus_subsidy_records.csv`) |
| Currency | USD (`amount_usd`) | AUD (`amount_aud`); the engine reads either into one `amount` column |
| Legislature | Congress (119th baseline) | Parliament of Australia (48th baseline, with 47th Parliament records for 2022-2025 legislation) |
| Benchmarks | 10 US records | 10 Australian records in `vocab.yml country.benchmarks` |
| Wording | none | `country.l10n` (charts, profiles, chapters) and `country.l10n_ui` (explorer): literal replacements, reviewed by hand |

Scripts take `--country aus`: `Rscript scripts/71_build_institutional_atlas.R --country aus`, then 73 and 72 with the
same flag. Set `OPSI_AUS_OUT_DIR` (or `OPSI_IA_LEDGER`) to the folder or file of a built subsidy ledger; without it
the fiscal views are empty and the build still runs. `scripts/70` (Congress.gov / GovInfo) has no Australian
counterpart: Australian legislative records were researched from the Federal Register of Legislation and
parliamentary sources and are held in `legislation.yml`.

## 2. Australian concepts mapped onto the schema

The field names of the US schema are kept so the engine, tests and exports stay common. Their Australian meaning:

| Field | Australian meaning |
|---|---|
| `institution_type` | PGPA Act categories and roles: Department of State (`executive_department`), non-corporate Commonwealth entity (`independent_agency`), corporate Commonwealth entity (`government_corporation`), Commonwealth company, statutory office holder, independent regulator, intergovernmental body (National Cabinet, Energy and Climate Change Ministerial Council, AEMC, AEMO), parliamentary office (`legislative_branch_agency`) and audit or review office (`inspector_general`) |
| `authorities.citation` | Act and section as on the Federal Register of Legislation, e.g. `Clean Energy Finance Corporation Act 2012 (Cth) s 9` (replaces `usc_citation`) |
| `enacting_law` | `{act, act_number ("No. 104, 2012"), section, date (Royal Assent)}` |
| `implementing_regulations` | legislative instruments (regulations, rules, determinations, program guidelines made as instruments), with FRL ids where known |
| grant authority | many grant programs rest on the Financial Framework (Supplementary Powers) Act 1997 s 32B and an item in Schedule 1AB of the FF(SP) Regulations, or on Industry Research and Development Act 1986 instruments; the item is recorded where found, never "executive power" by default |
| `jurisdiction_level: federal` | Commonwealth |
| `committees.congress` | Parliament number (47, 48) |
| `committees.chamber` | Senate, House of Representatives or Joint |
| `committee_kind` | adds `senate_legislation`, `senate_references`, `house_standing`, `joint_standing`, `joint_statutory`, `scrutiny` |
| jurisdiction basis `formal_rule` | Senate standing order 25 with the resolution allocating departments and agencies to committees; House standing order 215 with its resolution; or the Act establishing a statutory committee |
| jurisdiction basis `appropriations_allocation` | the Senate legislation committee that examines the portfolio's estimates |
| `committee_institution.relationship` | `subject_allocation` (read as formal jurisdiction), `estimates_allocation` (read as the appropriations-scrutiny layer), `statutory_oversight`, `inquiry` |
| `program_appropriations.senate_subcommittee_id` | the Senate legislation committee that examines the portfolio at estimates; `house_subcommittee_id` stays blank (the House has no appropriations committee) |
| `accounts` | Portfolio Budget Statements programs (`AU-<ENTITY>-<outcome.program>`), special accounts (`AU-SA-*`) and special appropriations (`AU-SPAPP-*`) |
| `funding_type` | `annual_appropriation` (Appropriation Acts No. 1/3/5 and No. 2/4/6), `special_appropriation`, `special_account`, `own_source`, `national_interest_account` (EFIC Act Part 5), `tax_expenditure`, `mixed`, `none`, `unknown` |
| `fiscal_year` | Australian financial year, `2025-26` (1 July to 30 June); ledger rows carry the award year |
| `legislation.public_law` | Act number, e.g. `No. 116, 2024`; `enactment_date` = Royal Assent |
| `legislative_status` | `enacted` (assent), `passed_both_chambers` (awaiting assent), `lapsed` (prorogation or dissolution), `failed` (negatived or withdrawn), `proposed_draft` (exposure draft or announcement) |
| `arrangements.institution_ids` | Australian institutions (replaces `us_institution_ids`); arrangement ids shared with the US Atlas are reused (USAU-M2, USAU-M3, QUAD-M7, CCRM-M1 ...) |

## 3. Money

The rules are the US rules. Measures are never added across types. Loan principal, equity and guarantees are
exposure, not spending. Two Australian additions:

* `budget_estimate` (Portfolio Budget Statements current-year estimate) and `forward_estimate` (a Budget or MYEFO
  forward-year amount or announced measure). A forward estimate is not an appropriation and is never summed with one.
* Corporate Commonwealth entities (CEFC, NRFC, EFA, NAIF) lend and invest from their own balance sheets or special
  appropriations; their commitments are recorded at face value as exposure, and the concessional charge they report
  (where the ledger holds it) as `loan_subsidy_cost`.

The subsidy ledger is attributed by instrument: grants and funding agreements are commitments (`obligated`), loans
and convertible notes are `loan_principal` (plus `loan_subsidy_cost` from the ledger's concessional cost), equity is
`equity_exposure`, guarantees `guarantee_exposure`, and paid production or underwriting payments `outlaid`. Only
ledger rows that carry an IPS `policy_id` are attributed; nothing is matched by name. Most GrantConnect rows carry no
policy id, so observed use from the ledger is a floor, not a census.

## 4. Parliament

Australian committees do not hold exclusive legislative jurisdiction in the way US committees do. Bills are referred
case by case (in the Senate on the Selection of Bills Committee's recommendation), and the Senate allocates
departments and agencies to its legislation committees, which examine their estimates. The Atlas therefore records
four layers and keeps them apart: subject and portfolio allocation (formal), estimates scrutiny (the appropriations
layer), oversight and inquiry, and actual bill referrals and reports (legislative activity). A referral never
establishes jurisdiction. Money is appropriated by Appropriation Acts and by special appropriations in program Acts,
not by a committee; the `appropriator` role is recorded against the Senate legislation committee that examines the
estimates, as the closest parliamentary actor, and is described as such.

The baseline is the 48th Parliament, which opened on 22 July 2025. Legislation passed in the 47th Parliament
(2022-2025) is linked to 47th Parliament committee records. Committee names and allocations are versioned by
Parliament number and change only when a new Parliament or the Senate changes them.

## 5. Scope

* Commonwealth institutions in depth; state and territory institutions at a general level (three category records).
  State programs already in the IPS Australia set are kept, marked `jurisdiction_level: state`.
* Australia's arrangements with partners are recorded from the Australian side. Where the US Atlas records the same
  arrangement, the id is shared so the two datasets can be joined.
* The Evidence Base has few Australia-specific studies. Australian National Audit Office performance audits are not in
  the Evidence Base and are therefore not linked as evidence; candidate reports are listed in the review notes for
  later extraction into the Evidence Base.
