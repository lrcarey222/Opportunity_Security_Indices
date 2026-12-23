# EU Industrial Policy Institutional Atlas: methodology and data dictionary differences

The EU Atlas applies the US Atlas brief (`docs/institutional_atlas/`) to the European Union as a level of government.
It uses the same engine (`R/institutional_atlas/`), relational model, taxonomies (IPS instruments, the six supply-chain
stages, the 11 technologies, AIB chain nodes, Evidence Base ids) and research rules. This note records only what
differs. Where it is silent, `docs/institutional_atlas/METHODOLOGY.md` and `DATA_DICTIONARY.md` apply unchanged.

The Atlas stays descriptive. It records what institutions are legally permitted to do, what the Parliament and the
Council have legislated and budgeted, what has been committed and paid, and what implementation evidence exists. It does
not score, rank, recommend or judge adequacy, and it does not compare the EU with other jurisdictions.

## 1. Country layer

| Item | US Atlas | EU Atlas |
|---|---|---|
| Config | `config/institutional_atlas/` | `config/institutional_atlas/eu/` (vocab with a `country:` block; sectors and technologies match the shared taxonomies, enforced by a test; only the ledger labels joined to three sectors differ) |
| Data / outputs | `data/institutional_atlas/`, `outputs/institutional_atlas/` | the `eu/` folder under each |
| Program universe | IPS US pilot records | 33 EU-level IPS records (ids `EU-*`), plus Atlas-minted `EU-` ids |
| Fiscal source | NEIS federal spending tracker | NEIS EU subsidy ledger (`eu_subsidy_records.csv`), read from `OPSI_IA_LEDGER` |
| Currency | USD (`amount_usd`) | euro (`amount_eur`), current prices unless a note says otherwise |
| Legislature | Congress (119th baseline) | European Parliament (10th term, from July 2024) and Council of the European Union |
| Benchmarks | 10 US records | 10 EU records in `vocab.yml country.benchmarks` |
| Wording | none | `country.l10n` (charts, profiles, chapters), `country.l10n_ui` and `country.value_labels` (explorer), `country.chart_labels` (short names in charts) |

There is no EU set of IPS records. The EU-level records are held in the German, French and Italian sets, and
`country.ips_member_sets` tells the engine to merge them: one record per id, with the union of the mapped cells.

The ledger version is the one with the technology tags corrected on 23 December 2026.
The ledger carries no IPS policy ids for the EU, so `data/institutional_atlas/eu/ledger_overrides.csv` links awards to
programs record by record. Without a ledger the fiscal views are empty and the build still runs.

## 2. EU concepts mapped onto the schema

| Field | EU meaning |
|---|---|
| `authorities.citation` | the act and its articles. `enacting_law` gives the act as adopted, `amendments` the later changes, `implementing_regulations` the delegated and implementing acts and guidelines |
| `authorities` for State aid | Commission frameworks and guidelines, which bind the Commission in its own decisions. They are not legislation |
| `committees.chamber` | European Parliament or Council of the European Union. Council records are its configurations and preparatory bodies |
| `committees.congress`, `legislation.congress` | parliamentary term (9 = July 2019 to July 2024, 10 = from July 2024) |
| jurisdiction basis `formal_rule` | Annex VI of the Parliament's Rules of Procedure, or a rule that names the Council body. Everything else is `inferred` |
| `legislation.bill_number`, `public_law` | procedure reference, for example 2023/0081(COD); number of the adopted act, empty while pending |
| `passed_one_chamber` | the Parliament or the Council has adopted a position, or a provisional agreement exists. It is not law |
| `jurisdiction_level` | `federal` = EU level; `federal_state` = EU rules or money applied by member states |
| `accounts` | EU budget lines (`EU-BUD-*`), NextGenerationEU (`EU-NGEU-*`), funds fed by emission allowances (`EU-ETS-*`), EIB Group own resources (`EU-EIB-*`) |
| `house_subcommittee_id`, `senate_subcommittee_id` | the Parliament's Committee on Budgets and the Council's Budget Committee, for EU budget lines only |
| `geographic_scope`, `geography` | EU level, member states, or EU and partners |

Date of entry into force and date of application often differ. `effective_date` is the date the recorded rule applies
where the act gives one; the text states both where they matter. Consolidated texts have no legal value and can lag
behind, so amending acts of 2025 and 2026 were read separately.

Commission proposals, communications, action plans, political agreements and draft budgets are not law. Under a single
act the Commission may propose, decide, supervise and administer; each is a separate role. Where an act names only "the
Commission", the link to a directorate-general is inferred from its subject and marked `ai_extracted`.

## 3. Money

Measures are never added across types. Loans, guarantees and equity are exposure, not spending.

* **EU money and member state money.** State aid, national co-financing and the national budgets of important projects of
  common European interest are money of the member states. A State aid approval is a regulatory act. These amounts appear
  in text only, never in EU funding lists.
* `program_appropriations` holds commitment appropriations of adopted annual budgets, as first adopted. Later amending
  budgets are not netted off. Payment appropriations are in the note. The 2027 amounts come from the joint text of the
  budget agreement, because the final budget was not yet in the Official Journal.
* Programme envelopes and ceilings in an act are `authorized`; the 2028-2034 proposals are estimates.
* NextGenerationEU money is external assigned revenue, financed by common borrowing. It is not an appropriation.
* The Innovation Fund, the Modernisation Fund and the Hydrogen Bank are financed by emission allowances, so their size
  moves with the carbon price. Hydrogen Bank auctions are calls of the Innovation Fund: do not add the two.
* InvestEU budget rows are provisioning for the guarantee, not investment supported.
* **Ledger.** Recovery and Resilience Facility rows are left out because the ledger holds only an estimate of their energy
  share; published totals are in the program's `funding` list. Horizon 2020 (the predecessor) and EIB lending outside the
  EU or for oil and gas are also left out. Cohesion amounts are the EU share of expenditure declared. The splits of EIB
  lending and the Modernisation Fund by technology are indicative.
* **Exhibit 4** shows money under the body that signs the award. The Modernisation Fund and Horizon Europe are shown under
  their own labels, because several bodies share them and the ledger does not split the amounts.

## 4. The Parliament and the Council

Under the ordinary legislative procedure the Commission proposes and the Parliament and the Council adopt the act
together. Parliament committees have subjects set by Annex VI. The Council is one legal body: any configuration can
adopt any act, so an "adopted by" row is a fact about one meeting and never establishes responsibility. Trade defence
duties, State aid decisions and most implementing rules are taken by the Commission, usually after a vote of member state
representatives in a committee. The Atlas records that role in the program and authority links.

## 5. Evidence

`program_evidence` and `institution_evidence` accept one more reference type, `audit_report`: a finding of an official
audit report that is not in the Evidence Base. The note holds the finding in the auditors' own terms and the source must be an
`audit_evaluation` source. It is used for special reports of the European Court of Auditors.

Findings are labelled by what they are about: an EU-level instrument (no label), one member state's own instrument
("Member state finding"), several countries including the EU, or a comparable instrument outside the EU. Only the first
kind is evidence about the EU program.

## 6. Scope

* EU institutions, Commission directorates-general, agencies, joint undertakings and the EIB Group in depth. Member state
  governments, regulators, managing authorities and promotional banks are four general categories.
* National programs are outside this Atlas, also where they are financed under EU State aid rules.
* Arrangements with partners are recorded from the EU side and reuse the ids of the other Atlases where they exist.
