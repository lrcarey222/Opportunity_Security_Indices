# German Industrial Policy Institutional Atlas: methodology and data dictionary differences

The German Atlas uses the same engine (`R/institutional_atlas/`), relational model, taxonomies and research rules as the
others. This note records only what differs. Where it is silent, `docs/institutional_atlas/METHODOLOGY.md` and
`DATA_DICTIONARY.md` apply unchanged. The Atlas is descriptive. It does not score, rank, recommend or judge adequacy, and it does not
compare Germany with other jurisdictions.

## 1. Country layer

| Item | German Atlas |
|---|---|
| Config | `config/institutional_atlas/deu/`; sectors and technologies are identical to the EU files (enforced by a test) |
| Program universe | IPS records with ids `DEU-*`, plus Atlas-minted `DEU-` ids. The `EU-*` records in the same IPS set belong to the EU Atlas and are left out |
| Fiscal source | NEIS German subsidy ledger, read from `OPSI_IA_LEDGER`, with the technology tags corrected on 23 December 2026 |
| Currency | euro (`amount_eur`), current prices unless a note says otherwise |
| Legislature | Bundestag (21st legislative period, from March 2025) and Bundesrat |

The ledger carries no IPS policy ids, so `data/institutional_atlas/deu/ledger_overrides.csv` links awards to programs
record by record. Without a ledger the fiscal views are empty and the build still runs.

## 2. German concepts mapped onto the schema

| Field | German meaning |
|---|---|
| `authorities.citation` | the federal act and its sections. `amendments` holds later acts with their Federal Law Gazette number |
| `committees.congress`, `legislation.congress` | legislative period of the Bundestag (19 to 21). The Bundesrat is a permanent body; its records carry the current number |
| jurisdiction basis `formal_rule` | the Basic Law or the Rules of Procedure of the Bundestag name the subject. Everything else is `inferred` |
| `legislation.public_law` | Federal Law Gazette number; empty until publication |
| `passed_both_chambers` | the Bundestag has adopted the act and the Bundesrat has not objected, but it is not yet in the Gazette. It is not counted as law |
| `jurisdiction_level` | `federal` = the Federation; `federal_state` = shared with the Länder |
| `accounts` | federal budget titles (`DE-BUD-*`), the Climate and Transformation Fund (`DE-KTF-*`), the Special Fund for Infrastructure and Climate Neutrality (`DE-SVIK-*`), guarantee ceilings (`DE-GUA-*`) |
| `house_subcommittee_id`, `senate_subcommittee_id` | Budget Committee of the Bundestag and Finance Committee of the Bundesrat |

The Bundestag adopts federal acts; the Bundesrat must agree to some and can object to the others. State aid needs approval by the European Commission. An act can be in force while its support rules wait for that approval, and the record says so.

## 3. Boundary with the EU Atlas

* EU acts and bodies that German records refer to are copied from the EU Atlas under the same id, with their sources. Money of
  the EU bodies is not copied.
* `crosswalks/eu_program_link.csv` links a German program to a program of the EU Atlas. Relations: `implements`,
  `state_aid_approval`, `co_financed_by_eu`, `participates_in`, `affected_by`. The explorer shows the links on each program page.
* EU and German amounts are never added. Money from the EU recovery fund that pays for national programs appears in both.

## 4. Money

Measures are never added across types. Loans, guarantees and equity are exposure, not spending.

* Budget rows are expenditure appropriations of the adopted budgets. Commitment authorisations are named in the note only.
* 2023, 2024 and 2026 amounts are the adopted figures as printed in the following draft budget. 2025 and 2027 amounts are the draft plus the changes of the Budget Committee; unchanged lines are marked `ai_extracted`.
* The Budget Act 2027 is published and applies from 1 January 2027. Its rows are kept as a separate year.
* Title 892 02 of the Climate and Transformation Fund pays hydrogen projects of common European interest and, most likely, the steel grants. The amounts are recorded once, under DEU-IPCEI. Title 892 01 is recorded once, under DEU-CCFD.
* Guarantee ceilings of the Budget Act are legal limits, not guarantees given.
* Money of the Länder is outside the federal budget rows. Where an award total includes it, the note says so.

## 5. Evidence

Audit reports of the national audit court that are not in the Evidence Base are recorded as `audit_report` findings, in the auditors' own terms.
Findings about other countries or several countries are labelled. Only findings about the program itself are evidence about it.
