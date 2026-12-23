# US Industrial Policy Institutional Atlas: data dictionary

Status: v0.2 (2026-12-14). AI-provisional: no record is researcher-verified yet.
Vocabularies are in `config/institutional_atlas/vocab.yml`; every enumerated value below must be one of them.

The Atlas is a set of **registries** (YAML, one list per file) joined by **crosswalks** (CSV, one relationship per row).
Every matrix, profile and export is generated from these files by `scripts/71_build_institutional_atlas.R`; nothing is
typed into a matrix by hand.

## 1. Conventions

* **IDs are stable.** Never reuse an id for a different thing; retire with `valid_to` and a status instead.
* **Reused ids** (never minted here): instrument `instrument_id` (config/industrial_policy/instruments.csv); stages
  (`Extraction`…`Recovery`, plus `All` for cross-stage rows); technologies (11 labels, `config/institutional_atlas/technologies.csv`);
  AIB chain nodes (`config/aib_strategic_compacts.yml`); IPS `policy_id`/`package_id`; federal spending `map_id`,
  `federal_account_symbol` and RMI `provision_id`; Evidence Base `study_id`, `finding_id`, `policy_case_id`, `INST-###`;
  Congress.gov committee `systemCode`; bilateral mechanism ids (`data/reference/partnership_evidence/bilateral_mechanisms.csv`).
* **Minted ids:**
  * institution: lower snake case, parent prefix where natural: `doe`, `doe_lpo`, `doc_bis`, `exim`.
  * authority: lower snake case, statute prefix: `irc_45x`, `epact05_t17_1706`, `dpa_title_iii`, `tea1962_232`.
  * program not in IPS: upper kebab `US-...` like IPS (`program_origin: atlas`); a test fails if it collides with an IPS id.
  * legislation: `<billtype><number>-<congress>`, e.g. `hr5376-117`.
  * provision: `<legislation_id>:s<section>` (e.g. `hr5376-117:s13502`); add a suffix for subsections (`:s40207b`).
  * committee: Congress.gov systemCode (`hsif00`, `ssfi00`, `hsap10`), versioned by `congress`.
  * appropriations account: the federal account symbol `AAA-MMMM` (e.g. `089-0208`).
  * international arrangement: reuse the bilateral mechanism id when one exists; else `IA-<SLUG>`.
  * source: lower snake case in `data/institutional_atlas/sources/sources.csv`.
* **Unknown is not zero.** Leave a field out (YAML) or blank (CSV) rather than guess. Use the explicit `unknown` value
  where a status is required. Missing evidence never means absence of authority or activity.
* **Dates** are ISO `YYYY-MM-DD` (or `YYYY` / `YYYY-MM` when that is all the source gives).
* **Money** is nominal USD, plain numbers (no `e` notation, no commas), with `fiscal_measure` from the vocabulary.

### 1.1 Provenance block (every registry record)

```yaml
provenance:
  sources:                       # at least one
    - source_id: uscode_26_45x   # row in sources/sources.csv
      location: "26 U.S.C. 45X(a)-(c)"   # section, page, table, URL anchor
  effective_date: 2023-01-01     # date the recorded state took effect
  date_accessed: 2026-12-13
  geography: "United States (federal)"
  verification_status: ai_extracted | source_checked | researcher_verified
  verified_by: ""                # required for researcher_verified (a person)
  conflict: none | conflict_flagged
  limitations: "free text: what this record does not establish"
```

### 1.2 Provenance columns (every crosswalk row, appended after the relationship columns)

`source_id, source_location, effective_date, date_accessed, geography, verification_status, limitations`

### 1.3 Versioning

Registry records carry `valid_from` / `valid_to` (blank = open) and `as_of`. A change of status, name or
remit is recorded in a `history` list (`{date, change, source_id, location}`) rather than overwriting the past.
Committee records are keyed by `(committee_id, congress)`; a new Congress adds new records.

## 2. Registries (`data/institutional_atlas/*.yml`)

### 2.1 `institutions.yml` (key `institutions`)

| Field | Req | Meaning |
|---|---|---|
| institution_id | yes | minted id |
| name | yes | current official name |
| acronym | | |
| former_names | | list of `{name, valid_to, source_id}` |
| parent_id | | parent institution id (`null` for top level) |
| institution_type | yes | vocab `institution_types` |
| functional_group | yes | vocab `functional_groups` |
| statutory_mandate | yes | what statute requires/permits (cite authority ids in `mandate_authority_ids`) |
| mandate_authority_ids | | authority ids that establish or empower it |
| operational_functions | | list: what it currently does (distinct from mandate) |
| organizational_structure | | text |
| decision_authority | | who decides (e.g. "Board of Directors (5 members, Senate-confirmed)") |
| governance_independence | | text |
| budget_resources | | list of `{fiscal_year, fiscal_measure, amount_usd, account_id, source_id, location}`; or text `note` |
| financial_authorities | | list of text (lending limits, exposure caps, fund sizes) |
| staffing | | `{count, as_of, basis, source_id}` (basis e.g. FTE, on-board) |
| international_responsibilities | | list of text |
| international_functions | | vocab `international_functions` |
| reporting_requirements | | list of text (statutory reports, evaluations) |
| operational_status | yes | vocab `operational_statuses` |
| status_note | | |
| valid_from, valid_to, as_of | | |
| history | | change log |
| financial_position | | list of `{measure (vocab financial_position_measures), program_or_authority, amount_usd, as_of, period, basis, source_id, location, note}`; measures are never added |
| eligibility_restrictions | | list of text |
| external_ids | | `{pam_code, partnership_abbr, fedspend_toptier, usaspending_agency, ips_owner_strings: [..]}` |
| provenance | yes | 1.1 |

Programs, instruments, sectors and congressional jurisdictions of an institution are **derived** from the crosswalks
(never stored on the record).

### 2.2 `authorities.yml` (key `authorities`)

| Field | Req | Meaning |
|---|---|---|
| authority_id | yes | |
| title | yes | official or descriptive title |
| authority_type | yes | vocab `authority_types` |
| usc_citation | yes* | e.g. `26 U.S.C. 45X` (*or `citation_other` for EO/uncodified) |
| citation_other | | EO, proclamation, uncodified section, CFR |
| enacting_law | | `{public_law, section, date, legislation_id}` |
| amendments | | list of `{public_law, section, date, legislation_id, summary}` |
| statutory_purpose | | |
| permitted_instruments | yes | IPS instrument ids |
| financial_forms | | vocab `financial_forms` |
| authorized_activities | | list |
| decision_maker | | text as in statute ("the Secretary of Energy") |
| implementing_institution_ids | | also in `institution_authority.csv` (the crosswalk is authoritative) |
| eligibility | | |
| geographic_scope | | vocab `geographic_scopes` |
| geographic_restrictions | | text (domestic production, FEOC, country lists) |
| funding_requirements | | e.g. "requires appropriation of credit subsidy"; "uncapped tax expenditure" |
| authorization_limits | | amounts, ceilings, caps (text + citation) |
| expiration | | `{date, rule}`: sunset or phase-out of the authority itself (validated against `as_of`) |
| authorization_of_appropriations_through, authorization_note | | end of an authorization-of-appropriations period (not a sunset of the authority) |
| reauthorization_required | | true/false/unknown |
| implementing_regulations | | list of CFR / FR citations |
| reporting_oversight | | list |
| legal_status | yes | vocab `legal_statuses` |
| status_note | | |
| interpretation_flags | | list of open legal questions (each also goes to the review queue) |
| valid_from, valid_to, as_of, history | | |
| provenance | yes | |

### 2.3 `programs.yml` (key `programs`)

The primary analytical unit. One record per program, intervention or standing statutory measure.

| Field | Req | Meaning |
|---|---|---|
| program_id | yes | IPS `policy_id` / `package_id` where one exists, else a minted `US-` id |
| name | yes | |
| program_origin | yes | vocab `program_origins` |
| ips_policy_ids | | IPS records this program covers (slices) |
| fedspend_map_ids | | `program_map.csv` map_ids |
| rmi_provision_ids | | `legislation_provisions.csv` ids |
| tax_expenditure_provisions | | Treasury OTA provision labels (as in `tax_expenditure_map.csv`) |
| assistance_listings | | ALN/CFDA numbers |
| jurisdiction_level | yes | vocab `jurisdiction_levels` |
| objective | | stated statutory/program objective (quote or close paraphrase, cite) |
| eligibility | | formal eligibility |
| geographic_scope | | vocab `geographic_scopes` |
| financial_forms | yes | vocab `financial_forms` |
| funding_type | | vocab `funding_types` |
| funding | | list of `{fiscal_measure, amount_usd, period, law, account_id, source_id, location, note}` for authorized / appropriated / rescinded / score_estimate / loan_authority (obligations and outlays come from the federal spending tracker, not here) |
| financial_exposure | | text (loan principal ceilings, guarantee exposure) |
| implementation_status | yes | vocab `implementation_statuses` |
| status_note | | |
| effective_date, expiration_date | | |
| award_information | | text (counts, notable awards, data source) |
| snapshots | | list of three `{date (2021-01-01, 2024-01-01, 2026-12-13), status, change (vocab snapshot_changes), note, source_id, location}` |
| valid_from, valid_to, as_of, history | | |
| provenance | yes | |

### 2.4 `committees.yml` (key `committees`)

| Field | Req | Meaning |
|---|---|---|
| committee_id | yes | Congress.gov systemCode |
| congress | yes | e.g. 119 |
| chamber | yes | House / Senate / Joint |
| name | yes | |
| parent_id | | parent committee for subcommittees |
| committee_kind | yes | vocab `committee_kinds` |
| formal_jurisdiction | yes | quoted/condensed rule text |
| rule_citation | yes | e.g. "House Rule X, cl. 1(f)" / "Senate Rule XXV, para. 1(g)" |
| relevant_policy_functions | | list of text |
| effective_date | | date the rules/organisation took effect for this Congress |
| provenance | yes | |

Associated institutions, authorities and instruments are derived from `committee_institution.csv`,
`authority_committee.csv` and the program crosswalks.

### 2.5 `legislation.yml` (keys `legislation`, `provisions`)

`legislation`: `legislation_id, congress, bill_type, bill_number, title, short_title, public_law, enactment_date,
legislative_status (vocab; `signed_awaiting_public_law` = signed per the White House, no P.L. number yet, treated as enacted and flagged), category (enacted_major | ndaa | appropriations | enacted_pre2021 | proposal), summary,
provenance`. Committee activity comes from `sources/congress/bill_committees.csv` (BILLSTATUS) via
`legislation_committee.csv`.

`provisions`: `provision_id, legislation_id, division, title, subtitle, section, heading, effect (vocab provision_effects),
instruments (IPS ids), financial_forms, amount_usd, fiscal_measure, institutions_affected (ids), sectors_affected
(sector ids), techs_affected, effective_date, rmi_provision_ids, summary, provenance`.

### 2.6 `appropriations_accounts.yml` (key `accounts`)

`account_id (AAA-MMMM), title, agency_code, institution_id, budget_function, funding_type (vocab),
appropriations_bill (e.g. "Energy and Water Development"), house_subcommittee_id, senate_subcommittee_id,
in_fedspend (true/false), credit_account_type (program | financing | liquidating | none), note, provenance`.

### 2.7 `international_arrangements.yml` (key `arrangements`)

`arrangement_id, name, arrangement_type (bilateral | plurilateral | multilateral | institutional_mou), partners (ISO3 list
or group), international_functions (vocab), us_institution_ids, foreign_counterparts (text list), authority_ids, legal_form
(treaty | executive_agreement | mou | joint_statement | framework | statutory_program), status, signed_date, sectors,
bilateral_mechanism_id, provenance`. Descriptive only: no assessment of effectiveness.

## 3. Crosswalks (`data/institutional_atlas/crosswalks/*.csv`)

All end with the provenance columns of 1.2.

| File | Relationship columns |
|---|---|
| institution_authority.csv | `institution_id, authority_id, relation` (vocab `authority_institution_relations`), `delegation_citation` |
| institution_program_role.csv | `actor_id, actor_type` (institution / committee), `program_id, role` (vocab `roles`), `role_detail` |
| program_authority.csv | `program_id, authority_id, relation` (establishes / funds / governs / amends / conditions / terminates) |
| program_instrument.csv | `program_id, instrument_id, primacy` (primary / secondary), `financial_form` |
| program_sector_node.csv | `program_id, tech, stage, sector_id, node_id, coverage_type` (vocab), `basis` (one of the five v0.2 bases: formal_eligibility, explicit_targeting, observed_use, indirect_enabling, potential_applicability), `reach`, `conditions` (eligibility that varies by product, stage, recipient, geography or date), `valid_from`, `valid_to`. Horizontal programs: one row with tech `All`, coverage_type horizontal |
| ips_mapping_review.csv | `program_id, ips_policy_id, tech, stage, ips_reach, verdict` (vocab `ips_review_verdicts`), `atlas_basis, note`: one row per inherited IPS mapping reviewed against independent evidence |
| program_budget_account.csv | `program_id, account_id, map_id, relation` (funds / credit_program / financing_account / tax_refund / admin), `note` |
| authority_committee.csv | `authority_id, committee_id, congress, jurisdiction_basis` (vocab), `rule_citation` |
| committee_institution.csv | `committee_id, congress, institution_id, relationship` (authorizing / appropriations / oversight), `rule_citation` |
| legislation_committee.csv | `legislation_id, committee_id, activity, activity_date` (from BILLSTATUS) |
| provision_authority.csv | `provision_id, authority_id, effect` (vocab `provision_effects`) |
| program_appropriations.csv | `program_id, account_id, fiscal_year, legislation_id, fiscal_measure, amount_usd, funding_type, house_subcommittee_id, senate_subcommittee_id, availability, note` |
| program_evidence.csv | `program_id, evidence_ref_type` (finding / study / policy_case / institutional_case; `audit_report` cites an official audit report that is not in the Evidence Base: `note` holds the finding, `source_id` an `audit_evaluation` source, `evidence_ref` `<body>-sr-<year>-<nn>-f<n>`), `evidence_ref, evidence_class` (vocab), `theme` (vocab), `note` |
| institution_evidence.csv | `institution_id, evidence_ref_type, evidence_ref, evidence_class, theme, note` |
| arrangement_institution.csv | `arrangement_id, institution_id, role` (lead / participant / financier / counterpart_liaison) |

## 4. Sources (`data/institutional_atlas/sources/`)

* `sources.csv`: `source_id, title, publisher, source_type (vocab), url, date_published, date_accessed, licence, note`.
* `congress/`: parsed BILLSTATUS and Congress.gov tables written by `scripts/70_pull_atlas_congress.R`
  (`bill_status.csv`, `bill_committees.csv`, `bill_reports.csv`, `bill_actions.csv`, `committees_api.csv`).
* `cache/` (git-ignored): raw downloads.

## 5. Review queue (`data/institutional_atlas/review_queue/`)

`review_queue.csv` is regenerated by the build from validation warnings, `interpretation_flags`, `conflict_flagged`
records and every `ai_extracted` benchmark record: `queue_id, priority (1 high … 3), record_type, record_id, field,
issue, question_for_reviewer, suggested_reviewer (legal / congressional / fiscal / subject), status`.
`manual_items.csv` holds reviewer-authored items and answers (never overwritten by the build).

## 6. v0.2 additions

* **Coverage bases.** Only the five bases above count as Atlas sector coverage. Inherited NEIS Industrial Policy Strength
  mappings (records.yml, or crosswalk rows with basis `ips_mapping`) are kept for comparison in `ips_sector_rows` and
  `outputs/institutional_atlas/tables/v02_ips_comparison.csv`; they are never counted.
* **Baselines.** `data/institutional_atlas/baselines/` freezes v0.1 sector rows and program statuses for the before/after tables.
* **v0.2 output tables** (`outputs/institutional_atlas/tables/v02_*.csv`): `ips_comparison`, `coverage_before_after`,
  `cell_changes`, `status_changes`, `snapshots`, `financial_positions`, `congress_function_layers`
  (committee x policy function x layer: formal jurisdiction, inferred jurisdiction, appropriations, oversight, legislative
  activity) and `congress_sector_layers`. Views `coverage_<group>_cells` and `coverage_<group>_institution_sector` give the
  three coverage matrices (formal and targeting; observed; indirect and potential).
