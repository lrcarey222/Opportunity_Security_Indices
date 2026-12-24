# Japanese Industrial Policy Institutional Atlas: methodology and data dictionary differences

The Japanese Atlas applies the US Atlas brief (`docs/institutional_atlas/`) to the national government of Japan. It
uses the same engine (`R/institutional_atlas/`), relational model, taxonomies (IPS instruments, the six supply-chain
stages, the 11 technologies, AIB chain nodes, Evidence Base ids) and research rules. This note records only what
differs. Where it is silent, `docs/institutional_atlas/METHODOLOGY.md` and `DATA_DICTIONARY.md` apply unchanged.

The Atlas stays descriptive. It records what institutions are legally permitted to do, what the Diet has legislated
and budgeted, what has been committed and paid, and what implementation evidence exists. It does not score, rank,
recommend or judge adequacy, and it does not compare Japan with the United States or Australia.

## 1. Country layer

| Item | US Atlas | Japanese Atlas |
|---|---|---|
| Config | `config/institutional_atlas/` | `config/institutional_atlas/jpn/` (vocab with a `country:` block; sectors and technologies are exact copies, enforced by a test) |
| Data / outputs | `data/institutional_atlas/`, `outputs/institutional_atlas/` | the `jpn/` folder under each |
| Program universe | IPS US pilot records | IPS Japan records, `data/reference/industrial_policy/jpn/records.yml` (41), plus 15 Atlas-minted `JPN-` ids |
| Fiscal source | NEIS federal spending tracker | NEIS Japan subsidy ledger (`jpn_subsidy_records.csv`), read from `OPSI_IA_LEDGER` |
| Currency | USD (`amount_usd`) | yen (`amount_jpy`); the engine reads either into one `amount` column |
| Legislature | Congress (119th baseline) | National Diet (222nd session baseline) |
| Benchmarks | 10 US records | 10 Japanese records in `vocab.yml country.benchmarks` |
| Wording | none | `country.l10n` (charts, profiles, chapters) and `country.l10n_ui` (explorer) |

Without a ledger the fiscal views are empty and the build still runs. `scripts/70` (Congress.gov / GovInfo) has no
Japanese counterpart: legislative records were researched from e-Gov Laws and the Diet websites.

## 2. Japanese concepts mapped onto the schema

| Field | Japanese meaning |
|---|---|
| `name_ja`, `title_ja` | the Japanese name or title. English names are official translations where one exists, otherwise translations made here |
| `authorities.citation` | Act, Act number and article as on e-Gov Laws, e.g. `Act No. 32 of 2023, art. 7` |
| `enacting_law` | `{act, act_number ("Act No. 32 of 2023"), section, date (promulgation)}` |
| `implementing_regulations` | Cabinet Orders, ministerial ordinances and basic policies made under the Act |
| `jurisdiction_level: federal` | the national government |
| `committees.congress` | Diet session number. Committees are recorded once, for the 222nd session; bills from earlier sessions link to those records |
| `committees.chamber` | House of Representatives (HR) or House of Councillors (HC) |
| jurisdiction basis `formal_rule` | the House rules' allocation of a ministry's affairs to a standing committee (Diet Act art. 41 with the Rules of each House) |
| jurisdiction basis `appropriations_allocation` | the Budget Committee of each House |
| `legislation.bill_type` | `cabinet_bill`, `member_bill_hr`, `member_bill_hc` or `budget` |
| `legislative_status` | `enacted` (promulgated Act), `budget_approved` (budget approved by the Diet: in force, but not an Act, so it has no Act number), `lapsed` (not carried over), `failed` (rejected or withdrawn), `introduced` (pending) |
| `accounts` | general account items (`JP-GA-*`), special account items (`JP-SA-*`), Fiscal Investment and Loan Program lines (`JP-FILP-*`) and multi-year funds (`JP-FUND-*`) |
| `fiscal_year` | Japanese fiscal year by its starting year: `2025` = April 2025 to March 2026 |
| `arrangements.institution_ids` | Japanese institutions; ids shared with the US and Australian Atlases are reused |

## 3. Money

Measures are never added across types. Loans, guarantees and equity are exposure, not spending.

* `program_appropriations` holds enacted budget lines only. Budget requests, announced envelopes (for example the
  20 trillion yen GX figure), cost estimates and multi-year ceilings are in each program's `funding` list. A budget
  request is recorded as `score_estimate`, with a note saying it is a request.
* FILP industrial investment is spent from the FILP Special Account and is recorded as `appropriated`. FILP fiscal
  loans and government guarantees are `loan_authority`.
* Supplementary rows hold the change made by that supplementary budget, not the revised total.
* A fund is counted in the year money is paid into it, never again when the fund spends.
* Some budget items finance several programs (the GX item, agency operating grants, agency-wide FILP lines). They
  are recorded once, marked in `limitations`, and must not be added to the project lines they contain.
* Institution resources use three extra measures: `paid_in_capital` (contributed to the institution, not deployed),
  `paid_in_to_funds` and `guarantee_ceiling` (a total frame that includes guarantees outstanding).
* The ledger is attributed by instrument, as in the Australian Atlas, and only for awards carrying an IPS policy id.
* `data/institutional_atlas/jpn/ledger_overrides.csv` re-files 73 ledger records for the Atlas only; the ledger is not
  changed. Each row gives its reason. The three groups are JBIC and NEXI financings filed under JOGMEC policy ids, FY2021
  battery grants filed under the later Economic Security Promotion Act fund, and Green Innovation Fund project ceilings,
  which are shown as `authorized` and not as awards.

## 4. The Diet

Bills are usually submitted by the Cabinet and referred to one standing committee in each House. The House Rules
allocate ministries' affairs to standing committees, so formal jurisdiction can be read directly. The Atlas keeps
apart formal jurisdiction, budget examination, oversight and inquiry, and actual referrals and reports. A referral
never establishes jurisdiction. Formal jurisdiction over a policy function is taken only from the authority-committee
links (`country.formal_jurisdiction_source` in the vocabulary), not from every Act an allocated institution touches. Money is approved by budgets, not by committees: the `appropriator` role is recorded
against the two Budget Committees as the closest parliamentary actors.

## 5. Scope

* National institutions in depth; prefectures and municipalities as two general categories.
* Arrangements with partners are recorded from the Japanese side.
* Findings from studies without a causal design are classed `associational_research`, not `administrative_record`.
  Findings that pool several countries including Japan are labelled as cross-country.
* Evidence about a comparable instrument in another country is labelled as such and is not evidence about the
  Japanese program. Board of Audit reports are not yet in the Evidence Base; candidates are listed in the batch notes.
