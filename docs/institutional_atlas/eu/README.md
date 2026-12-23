# EU Industrial Policy Institutional Atlas

A descriptive, relational account of how EU-level industrial policy is organised, legislated, funded,
administered and overseen across the electro-industrial economy. It applies the US Institutional Atlas brief to the European Union
with the same engine, taxonomies and research rules, as a companion to Part III of the US Industrial Policy Handbook
2027 and as groundwork for EU-related sectoral compacts and Sector Roadmaps.
Status: v0.1 (2026-12-23), AI-provisional; nothing is researcher-verified yet.

| Document | Contents |
|---|---|
| [METHODOLOGY_EU.md](METHODOLOGY_EU.md) | How the US schema maps onto EU institutions, acts, the Parliament and the Council, the budget and other EU money; the boundary with member state money |
| [COVERAGE_AND_LIMITATIONS.md](COVERAGE_AND_LIMITATIONS.md) | Coverage achieved, known gaps, how to read the data |
| [IMPLEMENTATION_REPORT.md](IMPLEMENTATION_REPORT.md) | What was built, verification results, review priorities |
| [IPS_CORRECTIONS_RECOMMENDED.md](IPS_CORRECTIONS_RECOMMENDED.md) | Differences from the EU-level Industrial Policy Strength records (not applied) |
| `../METHODOLOGY.md`, `../DATA_DICTIONARY.md`, `../EXPORT_SPECIFICATIONS.md` | Shared rules, fields and exports (apply unless METHODOLOGY_EU.md says otherwise) |

Data: `data/institutional_atlas/eu/` (registries `*.yml`, `crosswalks/`, `sources/`, `review_queue/`).
Config: `config/institutional_atlas/eu/vocab.yml` (vocabularies plus the `country:` block).
Outputs (versioned): `outputs/institutional_atlas/eu/` (tables, queries, profiles, exports, figures,
`HANDBOOK_PART_III_DRAFT.md` = the EU companion chapters, `explorer.html`).

```
# optional: point at a built NEIS EU subsidy ledger for fiscal and observed-use views
$env:OPSI_IA_LEDGER = "<path to>/eu_subsidy_records.csv"
Rscript scripts/71_build_institutional_atlas.R --country eu     # compile + validate + views + profiles + exports (--check: validate only)
Rscript scripts/73_atlas_handbook_exhibits.R --country eu       # exhibits as NEIS cards (PNG + SVG) and the companion chapters
Rscript scripts/72_build_atlas_explorer.R --country eu          # offline explorer.html
Rscript scripts/74_query_institutional_atlas.R --country eu --preset all
```
