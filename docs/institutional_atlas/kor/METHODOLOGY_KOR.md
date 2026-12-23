# Korean Industrial Policy Institutional Atlas: methodology and data dictionary differences

The Korean Atlas applies the US Atlas brief (`docs/institutional_atlas/`) to the national government of Korea. It uses
the same engine (`R/institutional_atlas/`), relational model, taxonomies (IPS instruments, the six supply-chain stages,
the 11 technologies, AIB chain nodes, Evidence Base ids) and research rules. This note records only what differs. Where
it is silent, `docs/institutional_atlas/METHODOLOGY.md` and `DATA_DICTIONARY.md` apply unchanged.

The Atlas stays descriptive. It records what institutions are legally permitted to do, what the National Assembly has
legislated and budgeted, what has been committed and paid, and what implementation evidence exists. It does not score,
rank, recommend or judge adequacy, and it does not compare Korea with other countries.

## 1. Country layer

| Item | US Atlas | Korean Atlas |
|---|---|---|
| Config | `config/institutional_atlas/` | `config/institutional_atlas/kor/` (vocab with a `country:` block; sectors and technologies are exact copies, enforced by a test) |
| Data / outputs | `data/institutional_atlas/`, `outputs/institutional_atlas/` | the `kor/` folder under each |
| Program universe | IPS US pilot records | IPS Korea records, `data/reference/industrial_policy/kor/records.yml` (37), plus Atlas-minted `KOR-` ids |
| Fiscal source | NEIS federal spending tracker | NEIS Korea subsidy ledger (`kor_subsidy_records.csv`), read from `OPSI_IA_LEDGER` |
| Currency | USD (`amount_usd`) | won (`amount_krw`); amounts of a trillion won or more are shown in trillions |
| Legislature | Congress (119th baseline) | National Assembly (22nd, term from 30 May 2024), one chamber |
| Benchmarks | 10 US records | 10 Korean records in `vocab.yml country.benchmarks` |
| Wording | none | `country.l10n` (charts, profiles, chapters) and `country.l10n_ui` (explorer) |

Without a ledger the fiscal views are empty and the build still runs. `scripts/70` (Congress.gov / GovInfo) has no
Korean counterpart: legislative records come from the Assembly's open data service and the Korean Law Information Center.

## 2. Korean concepts mapped onto the schema

| Field | Korean meaning |
|---|---|
| `name_ko`, `title_ko` | the Korean name or title. English names are official where one exists, otherwise translations made here |
| `authorities.citation` | Act, Act number and article as on law.go.kr. `enacting_law` gives the original enactment; later changes are in `amendments` |
| `implementing_regulations` | Enforcement Decrees, Enforcement Rules and ministerial notices |
| `committees.congress`, `legislation.congress` | National Assembly number (21 = May 2020 to May 2024, 22 = from May 2024), not a session number |
| `committees.chamber` | always National Assembly |
| jurisdiction basis `formal_rule` | National Assembly Act art. 37(1), which lists the ministries and matters under each standing committee |
| jurisdiction basis `appropriations_allocation` | preliminary budget review by the standing committee (art. 84) and examination by the Special Committee on Budget and Accounts (art. 45) |
| `legislation.bill_type` | `government_bill`, `member_bill`, `committee_bill` (a committee alternative that merges several bills) or `budget` |
| `legislative_status` | `enacted` (promulgated), `passed_both_chambers` (passed the plenary, awaiting promulgation), `passed_one_chamber` (passed the committee only), `budget_approved` (budget approved, in force, not an Act), `lapsed` (expired with the Assembly term) |
| `accounts` | general account (`KR-GA-*`), special accounts (`KR-SA-*`), public funds (`KR-FUND-*`) and policy-bank funds outside the budget (`KR-PBF-*`) |
| `fiscal_year` | calendar year |
| `senate_subcommittee_id` | always empty; `house_subcommittee_id` holds the Special Committee on Budget and Accounts |

Ministry names follow the date of the fact. Act No. 21065 of 1 October 2025 renamed the trade and industry ministry and
moved electricity, renewables, hydrogen, domestic nuclear power and energy efficiency to the new climate and energy
ministry. The finance ministry split into the Ministry of Finance and Economy and the Ministry of Planning and Budget on
2 January 2026. The law database sometimes displays a version that is not yet in force; the Atlas records what applies
on the as-of date and notes later changes.

Program snapshots are taken at 1 January 2021, 1 January 2024 and 22 December 2026. A program that rests on an Act passed
later is `proposed` at a snapshot only if the bill that became the Act was before the Assembly that day; otherwise it is
`not_yet_in_force`. Bills of the 21st National Assembly that lapsed do not count as the same proposal.

An Act that is promulgated but whose main provisions start later has the legal status `enacted_not_in_force`. A program in
the same position is `funded_not_launched`, which also covers programs legislated to start on a future date.

## 3. Money

Measures are never added across types. Loans, guarantees and equity are exposure, not spending.

* `program_appropriations` holds enacted main or supplementary budget lines and enacted public fund plan lines only.
  Government budget proposals, announced envelopes (for example the 150 trillion won National Growth Fund), policy-bank
  targets and cost estimates are in each program's `funding` list.
* Budget lines that are loans are `loan_authority`, not `appropriated`.
* A supplementary row holds the change made by that supplementary budget, not the revised total.
* Policy-bank funds financed by government-guaranteed bonds (the Advanced Strategic Industry Fund at KDB and the Supply
  Chain Stabilization Fund at KEXIM) are outside the budget. Their size is a ceiling or target.
* The ledger splits the investment tax credit by battery share using a NEIS estimate. The Atlas does not attribute those
  rows to the program; it records the published whole-program tax expenditure in the program's `funding` list.
* Ledger money is attributed only for awards carrying an IPS policy id. Exhibit 4 shows an award under the body the ledger
  names where one program has several (KEXIM and K-SURE for battery finance, "Eight banks" for the nuclear supplier
  loans, which are budget money the banks pass on; the ledger does not say which bank).

## 4. The National Assembly

Bills are referred to one responsible standing committee, reviewed for legal form by the Legislation and Judiciary
Committee and voted on in the plenary. The Atlas keeps apart formal jurisdiction, budget review, oversight, and actual
referrals and reports. A referral never establishes jurisdiction. Formal jurisdiction is taken only from the
authority-committee links. Money is approved by the plenary: the `appropriator` role is recorded against the Special
Committee on Budget and Accounts as the closest committee-level actor.

## 5. Scope

* National institutions in depth; provinces and municipalities as two general categories.
* Arrangements with partners are recorded from the Korean side.
* Findings that pool several countries including Korea are labelled as cross-country, and historical findings state their
  period. Evidence about a comparable instrument elsewhere is labelled as such and is not evidence about the Korean
  program. Board of Audit and Inspection reports and National Assembly Budget Office evaluations are not yet in the
  Evidence Base; candidates are listed in the batch notes.
