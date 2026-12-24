# French Industrial Policy Institutional Atlas: methodology and data dictionary differences

The French Atlas uses the same engine (`R/institutional_atlas/`), relational model, taxonomies and research rules as the
others. This note records only what differs. Where it is silent, `docs/institutional_atlas/METHODOLOGY.md` and
`DATA_DICTIONARY.md` apply unchanged. The Atlas is descriptive. It does not score, rank, recommend or judge adequacy, and it does not
compare France with other jurisdictions.

## 1. Country layer

| Item | French Atlas |
|---|---|
| Config | `config/institutional_atlas/fra/`; sectors and technologies are identical to the EU files (enforced by a test) |
| Program universe | IPS records with ids `FRA-*`, plus Atlas-minted `FRA-` ids. The `EU-*` records in the same IPS set belong to the EU Atlas and are left out |
| Fiscal source | NEIS French subsidy ledger, read from `OPSI_IA_LEDGER`, with the technology tags corrected on 23 December 2026 |
| Currency | euro (`amount_eur`), current prices unless a note says otherwise |
| Legislature | National Assembly (17th legislature, from July 2024) and Senate |

The ledger carries no IPS policy ids, so `data/institutional_atlas/fra/ledger_overrides.csv` links awards to programs
record by record. Without a ledger the fiscal views are empty and the build still runs.

## 2. French concepts mapped onto the schema

| Field | French meaning |
|---|---|
| `authorities.citation` | the code articles or the law number. Code articles are cited through adopted laws and other official papers, because the official law portal refuses automated access |
| `committees.congress`, `legislation.congress` | legislature of the National Assembly (15 to 17). The Senate is renewed by halves; its records carry the current number |
| jurisdiction basis `formal_rule` | article 36 of the Standing Orders of the National Assembly names the subject. Referral of one bill is `inferred`, never a standing remit |
| `legislation.public_law` | law number; empty until promulgation |
| `passed_both_chambers` | also used for a bill the National Assembly adopted on its final reading and that is before the Constitutional Council |
| `jurisdiction_level` | `federal` = the State; `federal_state` = shared with regions and municipalities |
| `accounts` | budget programmes of the finance law (`FR-BUD-P*`) |
| `house_subcommittee_id`, `senate_subcommittee_id` | Finance Committees of the National Assembly and the Senate |

The Government or members of Parliament propose laws. The National Assembly has the last word if the two chambers disagree. The Constitutional Council can strike out articles before a law is promulgated; struck-out articles are not recorded as law. State aid needs approval by the European Commission.

## 3. Boundary with the EU Atlas

* EU acts and bodies that French records refer to are copied from the EU Atlas under the same id, with their sources. Money of
  the EU bodies is not copied.
* `crosswalks/eu_program_link.csv` links a French program to a program of the EU Atlas. Relations: `implements`,
  `state_aid_approval`, `co_financed_by_eu`, `participates_in`, `affected_by`. The explorer shows the links on each program page.
* EU and French amounts are never added. Money from the EU recovery fund that pays for national programs appears in both.

## 4. Money

Measures are never added across types. Loans, guarantees and equity are exposure, not spending.

* Budget rows are payment appropriations (credits de paiement) of the initial finance law. The commitment authorisation is in the note; the two are never added. The one exception is industrial decarbonisation in 2026, where only the commitment authorisation was found.
* The finance law for 2027 was before the Constitutional Council on 24 December 2026. Its amounts are recorded as estimates and there are no 2027 budget rows.
* France 2030 is recorded by budget programme. Projects paid by the plan appear in the project programs through awards, not through budget rows.
* Tax credits are revenue forgone. A tax credit that is approved but not yet used is `authorized`.
* Ledger record FRA-144 is left out: it is the sum of two 2024 budget lines already recorded.
* Where the ledger names the State and Bpifrance together, Exhibit 4 shows a joint label, because the body that signed is not known.

## 5. Evidence

Audit reports of the national audit court that are not in the Evidence Base are recorded as `audit_report` findings, in the auditors' own terms.
Findings about other countries or several countries are labelled. Only findings about the program itself are evidence about it.
