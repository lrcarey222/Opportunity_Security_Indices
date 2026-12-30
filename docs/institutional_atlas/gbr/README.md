# UK Industrial Policy Institutional Atlas

A descriptive, relational account of how UK industrial policy is organised, legislated, funded, administered and
overseen across the electro-industrial economy. It applies the US Institutional Atlas brief to the United Kingdom with the same
engine, taxonomies and research rules.
Status: v0.1 (2026-12-27), AI-provisional; nothing is researcher-verified yet.

| Document | Contents |
|---|---|
| [METHODOLOGY_GBR.md](METHODOLOGY_GBR.md) | How the shared schema maps onto UK institutions, law, Parliament and public money |
| [COVERAGE_AND_LIMITATIONS.md](COVERAGE_AND_LIMITATIONS.md) | Coverage achieved, known gaps, how to read the data |
| [IMPLEMENTATION_REPORT.md](IMPLEMENTATION_REPORT.md) | What was built, verification results, review priorities |
| [IPS_CORRECTIONS_RECOMMENDED.md](IPS_CORRECTIONS_RECOMMENDED.md) | Differences from the Industrial Policy Strength records (not applied) |
| `../METHODOLOGY.md`, `../DATA_DICTIONARY.md`, `../EXPORT_SPECIFICATIONS.md` | Shared rules, fields and exports (apply unless METHODOLOGY_GBR.md says otherwise) |

Data: `data/institutional_atlas/gbr/` (registries `*.yml`, `crosswalks/`, `sources/`, `review_queue/`).
Config: `config/institutional_atlas/gbr/vocab.yml` (vocabularies plus the `country:` block).
Outputs (versioned): `outputs/institutional_atlas/gbr/` (tables, queries, profiles, exports, figures,
`HANDBOOK_PART_III_DRAFT.md` = the UK companion chapters, `explorer.html`).

```
# optional: point at a built NEIS UK subsidy ledger for fiscal and observed-use views
$env:OPSI_IA_LEDGER = "<path to>/gbr_subsidy_records.csv"
Rscript scripts/71_build_institutional_atlas.R --country gbr    # compile + validate + views + profiles + exports (--check: validate only)
Rscript scripts/73_atlas_handbook_exhibits.R --country gbr      # exhibits as NEIS cards (PNG + SVG) and the companion chapters
Rscript scripts/72_build_atlas_explorer.R --country gbr         # offline explorer.html
Rscript scripts/74_query_institutional_atlas.R --country gbr --preset all
```
