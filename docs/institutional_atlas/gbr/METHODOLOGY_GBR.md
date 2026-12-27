# UK Industrial Policy Institutional Atlas: methodology and data dictionary differences

The UK Atlas uses the same engine (`R/institutional_atlas/`), relational model, taxonomies and research rules as the
others. This note records only what differs. Where it is silent, `docs/institutional_atlas/METHODOLOGY.md` and
`DATA_DICTIONARY.md` apply unchanged. The Atlas is descriptive. It does not score, rank, recommend or judge adequacy, and it does not
compare the United Kingdom with other jurisdictions.

## 1. Country layer

| Item | UK Atlas |
|---|---|
| Config | `config/institutional_atlas/gbr/`; sectors and technologies are identical to the EU files (enforced by a test) |
| Program universe | IPS records with ids `UK-*` (IPS set `gbr`), plus Atlas-minted `UK-` ids |
| Fiscal source | NEIS UK subsidy ledger, read from `OPSI_IA_LEDGER` |
| Currency | pound sterling (`amount_gbp`), current prices unless a note says otherwise |
| Fiscal year | April to March. Budget rows carry the year in which it ends (2026-27 is 2027); the note names the full year. Ledger rows keep the year of the ledger: the year of the award, or the first year for yearly payments. The two do not line up |
| Legislature | House of Commons (59th Parliament, from July 2024), House of Lords and joint committees |

The ledger carries no IPS policy ids, so `data/institutional_atlas/gbr/ledger_overrides.csv` links awards to programs
record by record. Without a ledger the fiscal views are empty and the build still runs.

## 2. UK concepts mapped onto the schema

| Field | UK meaning |
|---|---|
| `authorities.citation` | the Act or statutory instrument and its sections |
| `committees.congress`, `legislation.congress` | number of the Parliament. The House of Lords is not elected; its records carry the current number |
| jurisdiction basis `inferred` | Commons select committees examine departments, not laws. A link from a law to a committee follows from the department responsible and is marked `inferred` |
| `legislation.public_law` | chapter number of an Act or number of a statutory instrument; empty until Royal Assent or making |
| `jurisdiction_level` | `federal` = the UK Government; `federal_state` = shared with the devolved governments or local government |
| `accounts` | lines of the Supply Estimates (`UK-EST-*`), payments collected through energy bills (`UK-LEVY-*`), legal limits (`UK-LIM-*`) |
| `house_subcommittee_id` | `uk_hc_supply`: the House of Commons in Supply proceedings. The House of Lords has no part in the Estimates, so `senate_subcommittee_id` is empty |

The Government proposes most bills. Both Houses consider them. Money bills and Supply belong to the House of Commons. A power that is in an
Act but has not been started by regulations is recorded as not yet in force.

Energy is mostly reserved in Great Britain and devolved in Northern Ireland; planning, economic development and the environment are devolved. The
geography field therefore separates United Kingdom, Great Britain and England where the source does.

## 3. Money

Measures are never added across types. Loans, guarantees and equity are exposure, not spending.

* Budget rows are voted provision in the Main or Supplementary Estimates. 2026-27 comes from the Main Estimates only.
* Some Estimates lines are wider than the program under which they are filed, such as affordable energy and sustainable travel. The whole line is shown and
  the note says so. It is not money for that program alone.
* Levies on energy bills are not voted spending. They are separate accounts and are not added to Estimates lines.
* The limits in section 8 of the Industrial Development Act 1982 and on UK Export Finance are ceilings, not money given.
* Awards are shown at full value. The ledger's own estimate of the subsidy inside a grant is not used, so the open correction of UK council grants in the ledger (pull request 453) does not change them.
* The Sizewell C loan (£36.6 billion) is a commitment limit in the ledger, not drawn money. It dominates the loan panel of Exhibit 4.

## 4. Evidence

National Audit Office reports that are not in the Evidence Base are recorded as `audit_report` findings, in the auditors' own terms.
Findings about other countries or several countries are labelled. Only findings about the program itself are evidence about it.
