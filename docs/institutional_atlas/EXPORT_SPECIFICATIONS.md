# Institutional Atlas: PAM and Sector Roadmap export specifications

Both exports are written by `scripts/71_build_institutional_atlas.R` to `outputs/institutional_atlas/exports/`.
They are descriptive. Neither carries a feasibility score or a binding optimisation constraint.

## 1. PAM institutional export (`pam_institutional_export.json`, schema `neis-institutional-atlas-pam/0.1.0`)

Top level: `schema`, `as_of`, `usage_rules`, `pam_institution_crosswalk` (PAM institution codes such as `DOE_LPO`,
`DOD_OSC`, `DOS_DFC` → Atlas institution ids), `programs[]`.

Per program:

| Field | Content | PAM use (after NEIS review) |
|---|---|---|
| `program_id`, `name`, `implementation_status` | Atlas program | program availability |
| `existing_statutory_authority` | `yes` / `lapsed` / `no_proposed_only` / `unknown`, derived from linked authorities' `legal_status` | existing statutory authority; `unknown` is not `no` |
| `required_legislative_changes` | text only when authority lapsed or is proposed-only | required legislative changes |
| `appropriation_status` | `recorded` / `authorization_only` / `not_recorded` / `tax_expenditure_no_appropriation_required` | required appropriations |
| `eligible_instruments`, `financial_forms` | IPS instrument ids and financial forms | eligible instruments |
| `eligible_cells`, `eligible_cells_basis` | tech \| stage cells with their basis | eligible sectors |
| `implementing_institutions` | institutions with a delivery role | responsible institutions; capacity constraints key here |
| `geographic_scope`, `jurisdiction_level` | domestic / foreign eligibility | geographic restrictions |
| `authorities[]` | id, relation, citation, legal status, expiration, verification | legal and regulatory limitations |
| `verification_status`, `limitations`, `export_status` | provenance; `descriptive_unreviewed` until researcher review | gate before use |

**Not exported yet (by design):** the PAM `authority_status` enum (`existing` / `incremental` / `comprehensive`),
institutional prerequisites as constraints, and any `max_new_starts` / `max_load` capacity values. Mapping Atlas
records to these requires NEIS legal review; the review queue lists the priority questions (DPA authority after
2026-12-11, EXIM after 2026-12-31, DFC high-income eligibility, remaining Title XVII authority, OSC ceilings).

## 2. Sector Roadmap export (`sector_roadmap_export.json`, schema `neis-institutional-atlas-roadmap/0.1.0`)

One entry per tech × stage cell: programs (id, name, status, financial forms, coverage basis), institutions,
authorities, committees (via authority jurisdiction) and instruments. It identifies the institutional landscape for a
capability; it is not a roadmap.

## 3. Consumer rules

1. Absence means unknown, not zero.
2. Never add fiscal measures across types; never sum programs flagged `shared`.
3. Carry `verification_status` and `basis` through to any derived output.
4. Re-read the export after each Atlas build; ids are stable, contents are versioned by `as_of`.
