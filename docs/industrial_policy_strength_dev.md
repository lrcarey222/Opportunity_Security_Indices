# Industrial Policy Strength: developer guide

Methodology: `docs/industrial-policy-strength-methodology.md`. Review findings and design choices before the
build: `docs/industrial_policy_strength_implementation_note.md`.

## Where things live

| What | Where |
|---|---|
| Methodology parameters (pillars, sub-scores, scales, materiality bands, caps, confidence, aggregation, policy gap, version) | `config/industrial_policy/methodology.yml` |
| Constraint taxonomy | `config/industrial_policy/constraint_families.csv`, `constraints.csv`, `subconstraints.csv` |
| Instrument archetypes | `config/industrial_policy/instruments.csv` |
| GTA / NIPO intervention type -> archetype | `config/industrial_policy/nipo_instrument_map.csv` |
| Maturity stages | `config/industrial_policy/maturity_stages.csv` |
| Fit matrices | `config/industrial_policy/fit_instrument_constraint.csv` (long), `fit_instrument_maturity.csv`, `fit_instrument_stage.csv` (wide) |
| Need profiles | `config/industrial_policy/need_profiles.csv` |
| Sequencing rules | `config/industrial_policy/sequencing_rules.csv` |
| Effectiveness metrics (interface only) | `config/industrial_policy/effectiveness_metrics.csv` |
| Version lock | `config/industrial_policy/versions.csv` |
| Pure engine (no IO) | `R/industrial_policy/ips_ontology.R` (validation, lookups, review queue), `ips_records.R` (records, NIPO adapter), `ips_score.R` (the 13 sub-scores, caps, `ips_score_policy`), `ips_aggregate.R` (`ips_score_cell`, `ips_policy_gap`), `ips_pilot.R` (review sheet, comparison, effectiveness placeholder), `ips_export.R` (dashboard bundle) |
| IO helpers | `scripts/utils/industrial_policy_io.R` (`ips_read_config`, `ips_config_fingerprint`, `ips_check_version`, readers) |
| Build | `scripts/44_build_industrial_policy_strength.R` |
| Illustrative inputs | `data/reference/industrial_policy/illustrative_records.yml`, `illustrative_contexts.csv` |
| Pilot reviews (to be filled) | `data/reference/industrial_policy/pilot/` |
| Outputs | `data/processed/industrial_policy/` (gitignored), `dashboard/public/data/policy-strength/policy-strength.json` |
| Tests | `tests/testthat/test-industrial-policy-strength.R` (R), `dashboard/src/policyLab/policyLab.test.tsx` (UI) |
| Prototype view | `dashboard/src/policyLab/` at `/lab/policy-strength` |

## Run

```
Rscript scripts/44_build_industrial_policy_strength.R --check                 # ontology + version lock only
Rscript scripts/44_build_industrial_policy_strength.R --set us_pilot          # US pilot (default); writes the lab bundle
Rscript scripts/44_build_industrial_policy_strength.R --set illustrative      # the 11 illustrative records; no bundle
```

Outputs go to `data/processed/industrial_policy/<set>/`; only the `us_pilot` set writes
`dashboard/public/data/policy-strength/policy-strength.json`. The pilot's inputs and the NIPO screen are described in
`data/reference/industrial_policy/us_pilot/README.md` (scripts `scripts/utils/ips_us_pilot_nipo_extract.R` and
`ips_us_pilot_nipo_screen.py`).

Environment: `OPSI_IPS_RECORDS`, `OPSI_IPS_CONTEXTS` (override the set's inputs) and
`OPSI_IPS_NEED_TABLE` (a `strategic_position_tbl.csv` from scripts/26, to join AIB strategic need for the
policy gap; without it the gap is blank). The script needs only `yaml` and `jsonlite`.

Tests: `Rscript -e "testthat::test_file('tests/testthat/test-industrial-policy-strength.R')"`; in `dashboard/`,
`npx vitest run --project ui src/policyLab`. Prototype: `npm run dev` in `dashboard/`, then open
`/lab/policy-strength` (no tab links to it).

## Changing the methodology

1. Edit the YAML or CSV. `ips_validate_ontology()` reports every problem at once (ids, foreign keys, the 0-3
   scale, the six canonical stages, need weights summing to 1, instrument table vs matrices, sub-score maxima
   adding to 100).
2. If the change alters scores, bump `methodology_version`.
3. Run `scripts/44 --check`: it prints the new fingerprint and the line to add to `versions.csv`.
4. Rerun scripts/44 and the tests. The behaviour tests (A-J) run on the real ontology, so an edit that breaks
   one (for example rating an R&D grant strong at maturity) fails there: decide whether the test or the edit is
   wrong.

The instrument table's `primary_constraints`, `secondary_constraints`, `typical_maturity_fit` and
`typical_supply_chain_fit` must equal the matrices (3 = primary or typical, 2 = secondary); edit the matrix
and update the instrument row to match.

## Adding policy records

One record per instrument; a package is several records with one `package_id`. A record maps to many cells
through `mappings` (`direct` or `indirect`); never duplicate it per cell. Evidence items are
`{value, confidence, source, evidence}`; leave unknown fields out (or `value: unknown`); use `none` only for an
observed absence. Allowed evidence fields are `IPS_EVIDENCE_FIELDS` in `ips_records.R`; categorical values must
exist in the matching scale in `methodology.yml`. YAML trap: write large numbers as floats (`1.0e+10`), since
R's yaml reads integers above 2^31 as NA.

NIPO rows go through `ips_record_from_nipo(row, onto$nipo_map, hs6_master, as_of, iso3_of)`, which keeps the
raw GTA fields under `raw` and leaves design evidence unknown. Apply the NIPO HS-coding cautions (very broad
code lists, sector-coded trade-defence cases, stale in-force status) before trusting its cell mappings.

## Pilot data

**Expert review pack.** `Rscript scripts/45_build_us_pilot_review_pack.R` takes a deterministic sample of the review sheet
(`ips_review_sample()`: every cell score; each cell's largest contributor, every capped score and one instance of each
otherwise unsampled instrument type; for those, the Fit sub-scores, materiality and certainty) and writes
`data/processed/industrial_policy/us_pilot/review_pack_<version>.xlsx` (Guide, Cells, Policies, Sub-scores, Questions;
dropdowns for disagreement reason and status). The workbook is laid out by `scripts/utils/ips_write_review_xlsx.py`
(openpyxl): workbooks saved by openxlsx on this machine lose their `xl/drawings` parts and Excel will not open them. A filled
pack is read back with `--import <file.xlsx>`, validated, saved to `data/reference/industrial_policy/pilot/` and
summarised by item and disagreement reason.

The build writes `review_template.csv` (one row per policy x cell x sub-score, plus policy and cell totals; the
expert columns blank). Reviewers fill `expert_score`, `expert_comments`, `disagreement_reason` (a code from
`IPS_DISAGREEMENT_REASONS`), `recommended_adjustment`, `review_status` (`IPS_REVIEW_STATUSES`), `reviewer`,
`reviewed_on`. Store filled sheets under `data/reference/industrial_policy/pilot/` named by methodology version;
check them with `ips_validate_reviews()` and summarise with `ips_compare_reviews()`.
