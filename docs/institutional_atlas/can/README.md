# Canadian Industrial Policy Institutional Atlas

A descriptive, relational account of how Canadian industrial policy is organised, legislated, funded, administered and
overseen across the electro-industrial economy, federal and provincial. It applies the US Institutional Atlas brief to Canada with the
same engine, taxonomies and research rules.
Status: v0.1 (2026-12-28), AI-provisional; nothing is researcher-verified yet.

| Document | Contents |
|---|---|
| [METHODOLOGY_CAN.md](METHODOLOGY_CAN.md) | How the shared schema maps onto Canadian institutions, law, Parliament and public money |
| [COVERAGE_AND_LIMITATIONS.md](COVERAGE_AND_LIMITATIONS.md) | Coverage achieved, known gaps, how to read the data |
| [IMPLEMENTATION_REPORT.md](IMPLEMENTATION_REPORT.md) | What was built, verification results, review priorities |
| [IPS_CORRECTIONS_RECOMMENDED.md](IPS_CORRECTIONS_RECOMMENDED.md) | Differences from the Industrial Policy Strength records (partly applied) |
| `../METHODOLOGY.md`, `../DATA_DICTIONARY.md`, `../EXPORT_SPECIFICATIONS.md` | Shared rules, fields and exports (apply unless METHODOLOGY_CAN.md says otherwise) |

Data: `data/institutional_atlas/can/` (registries `*.yml`, `crosswalks/`, `sources/`, `review_queue/`).
Config: `config/institutional_atlas/can/vocab.yml` (vocabularies plus the `country:` block).
Outputs (versioned): `outputs/institutional_atlas/can/` (tables, queries, profiles, exports, figures,
`HANDBOOK_PART_III_DRAFT.md` = the Canadian companion chapters, `explorer.html`).

```
# optional: the two NEIS Canadian subsidy ledgers in one file, for fiscal and observed-use views
Rscript scripts/52_build_country_subsidies.R --country can
Rscript scripts/52_build_country_subsidies.R --country can_sub
# put the rows of can_sub_subsidy_records.csv below those of can_subsidy_records.csv (same columns), then:
$env:OPSI_IA_LEDGER = "<path to the combined file>"
Rscript scripts/71_build_institutional_atlas.R --country can    # compile + validate + views + profiles + exports (--check: validate only)
Rscript scripts/73_atlas_handbook_exhibits.R --country can      # exhibits as NEIS cards (PNG + SVG) and the companion chapters
Rscript scripts/72_build_atlas_explorer.R --country can         # offline explorer.html
Rscript scripts/74_query_institutional_atlas.R --country can --preset all
```
