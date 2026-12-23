# Repository audit and data readiness (2026-12-13)

Audit of the OSI/AIB repository (origin/main dea51163 + the Industrial Policy Evidence Base branch 730d6162) for the
US Industrial Policy Institutional Atlas. Five parallel readers covered IPS and the US policy inventory, the federal
spending tracker, the Evidence Base, the AIB taxonomy and conventions, and the PAM and US strategy material.

## 1. What existed and how the Atlas uses it

| Asset | Location | Readiness for the Atlas | Use |
|---|---|---|---|
| IPS instrument taxonomy | `config/industrial_policy/instruments.csv` (32 ids, fingerprint-locked) | Ready; no agency/statute columns | Program × instrument key; never edited |
| US policy inventory (IPS) | `data/reference/industrial_policy/us_pilot/records.yml` (127 records, all `pilot_unreviewed`) | Program universe ready; agency is free text (~60 strings, "Department of War" vs "Department of Defense"); statute citations mixed into `source_ids` with "(verify)" tags; 11 state/regional records; no jurisdiction-level field | Program ids, package ids, 322 tech × stage mappings (`ips_mapping` basis) |
| Policy register | `data/reference/policy_register/` (`us_tax_expenditure_map.csv`) | Ready for tax provision → IPS id | Tax expenditure attribution |
| Federal spending tracker | `config/federal_spending/`, `outputs/federal_spending/*.csv.gz` (367k File B lines, 133k award rows, Treasury TE FY2018+) | Ready at account × program-activity level; no program registry, statute fields, committee fields or bureau-level institutions; DFC, NSF, NASA, DHS, TVA, ARC not pulled | Obligations, outlays, loan principal/subsidy, tax expenditures by program (no new fiscal database) |
| RMI 2022 provisions | `config/federal_spending/legislation_provisions.csv` (129, IIJA/IRA/CHIPS) | Section-level, free-text sections, no P.L./USC | Linked from programs (`rmi_provision_ids`) and provisions |
| Evidence Base | `data/evidence_base/` (241 studies, 993 findings, 46 institutional cases; 149 US policy cases) | Study-centric; agency and legislation are free text; nothing researcher-verified; no DFC evidence | Program and institution evidence links by finding/case id |
| AIB taxonomy | `config/supply_chain_stages.yml`, `config/aib_strategic_compacts.yml`, partnership sectors | Stages and compacts ready; no config lists the 11 technologies; no workforce/advanced-manufacturing/R&D sector ids | Stages, tech labels, sector ids, node ids |
| PAM | `docs/portfolio/`, `config/portfolio/pilot_us/interventions_curated.csv` | 37 interventions with ad-hoc institution codes (DOE_LPO, DOS_DFC …) and free-text, provisional authorities; no institution table for the US | Export spec targets these fields; PAM codes are mapped in institution `external_ids` |
| Existing citations | `data/dec4_2026_policy_snapshot.csv` (trade measures), `data/reference/partnership_evidence/institutions.csv` (9 US rows), `bilateral_mechanisms.csv` | Partial | Seeds for trade authorities, institutions and international arrangements |
| Conventions | evidence explorer template, NEIS palette (`#016787`, `#1889b0`, `#f58229`), testthat root idiom, R CI package list | Ready | Explorer, exhibits, tests |

## 2. What was missing (built from primary sources)

Institution registry with ids and roles; statutory authority registry with citations and legal status; congressional
committees, jurisdictions and appropriations subcommittee mapping; a legislation/provision registry with stable ids;
program-to-authority, program-to-institution-role, program-to-account and program-to-evidence links; international
arrangements; version and verification metadata throughout.

## 3. How much came from existing data

| Atlas component | From the repository | From new research |
|---|---|---|
| Programs | 120 of 151 records start from IPS ids (118 records + 2 packages); fiscal attribution entirely from the tracker | status, authorities, roles, funding entries; 31 new programs |
| Sector coverage | 322 IPS mappings + tracker observed-use cells | 225 formal-eligibility / stated-targeting rows |
| Institutions | 9 seed rows, PAM codes | 82 records |
| Authorities, committees, legislation, accounts | public-law labels and account symbols only | 86 authorities, 91 committee records, 38 bills / 259 provisions, 98 accounts |
| Evidence links | all ids | 415 link rows |

## 4. Data-readiness flags carried into the Atlas

* IPS owners and statuses are uncontrolled; the Atlas replaces them with institution ids and vocabularies but does not
  edit IPS files.
* Tracker cell shares are often assumptions; observed-use rows say so.
* `ledger_cells` has no program key, so program-level attribution uses File B lines and awards.
* The Evidence Base's `neis_tech` is blank for semiconductors and critical minerals and maps rare earths to EVs.
