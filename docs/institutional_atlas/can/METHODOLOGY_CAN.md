# Canadian Industrial Policy Institutional Atlas: methodology and data dictionary differences

The Canadian Atlas uses the same engine (`R/institutional_atlas/`), relational model, taxonomies and research rules as the
others. This note records only what differs. Where it is silent, `docs/institutional_atlas/METHODOLOGY.md` and
`DATA_DICTIONARY.md` apply unchanged. The Atlas is descriptive. It does not score, rank, recommend or judge adequacy, and it does not
compare Canada with other jurisdictions.

## 1. Country layer

| Item | Canadian Atlas |
|---|---|
| Config | `config/institutional_atlas/can/`; sectors and technologies are identical to the EU files (enforced by a test) |
| Program universe | IPS records with ids `CAN-*` (IPS set `can`), plus Atlas-minted `CAN-` ids (`program_origin: atlas`) |
| Fiscal source | NEIS Canadian subsidy ledgers, federal and provincial in one file, read from `OPSI_IA_LEDGER` |
| Currency | Canadian dollars (`amount_cad`), current prices unless a note says otherwise |
| Fiscal year | April to March. Budget rows carry the year in which it ends (2026-27 is 2027). The ledger uses the year of the award, or the year in which a provincial fiscal year ends |
| Legislature | House of Commons (45th Parliament, from May 2025), Senate and joint committees |

The ledgers carry no IPS policy ids, so `data/institutional_atlas/can/ledger_overrides.csv` links awards to programs record by
record and says which measure each amount is. Without a ledger the fiscal views are empty and the build still runs.

## 2. Canadian concepts mapped onto the schema

| Field | Canadian meaning |
|---|---|
| `authorities.citation` | the statute (S.C., R.S.C. or the provincial series) or the regulation (SOR number) and its sections |
| `committees.congress`, `legislation.congress` | number of the Parliament. For seven Acts known only from the Revised Statutes of 1985 it is the Parliament that sat in 1985 |
| jurisdiction basis `formal_rule` | the Standing Orders, the Rules of the Senate or a statute names the subject |
| jurisdiction basis `rule_interpretation` | the Estimates of a department were referred to the committee, or its mandate names the department |
| jurisdiction basis `inferred` | the link follows from the department responsible or from the study of one bill. The bill stage itself is in the record of the law |
| `jurisdiction_level` | `federal`; `federal_state` = federal and provincial money or rules together; `state` = a province |
| `accounts` | Estimates votes (`CA-EST-*`), spending with standing authority in a statute (`CA-STAT-*`), legal limits (`CA-LIM-*`) |
| `house_subcommittee_id` | `ca_hc_supply`: the House of Commons in Supply proceedings. Estimates are also referred to standing committees |
| `senate_subcommittee_id` | `ca_sen_nffn`: the Senate finance committee, which studies the Estimates |

**Provinces.** Provinces own most natural resources and regulate electricity. Their institutions, laws and programs are recorded where a NEIS
policy record or the provincial ledger covers them. Provincial legislatures are not in the committee registry, so provincial programs have no
parliamentary role. The geography field names the province.

**Passed but not started.** Large parts of the two Acts of 16 December 2026 on major projects and on defence start on dates set by order. They are recorded as passed, not as in force.

## 3. Money

Measures are never added across types. Loans, repayable contributions, guarantees and equity are exposure, not spending.

* Budget rows are amounts in the federal Main or Supplementary Estimates. 2026-27 may still change through later Supplementary Estimates. A federal Budget announces money; it does not provide it.
* Provincial budgets are not in the budget rows.
* Conditionally repayable contributions are shown as commitments; repayable contributions are shown as loan principal.
* Production support for battery plants is counted at the amounts paid, not at the maximum. The published maximum covers federal and Ontario money together.
* Refundable tax credits and other tax relief are estimates of tax cost. They are kept apart from grants.
* The same project can have federal and provincial money. The two shares are separate records.
* Trans Mountain dominates the loan and equity panels of Exhibit 4.

## 4. Evidence

Reports of the Auditor General and the Parliamentary Budget Officer that are not in the Evidence Base are recorded as `audit_report` findings, in the words of the reports.
Estimates of the Budget Officer are modelled results. Findings about other countries or several countries are labelled. Only findings about the program itself are evidence about it.
