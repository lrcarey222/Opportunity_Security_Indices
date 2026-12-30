# French Industrial Policy Institutional Atlas

A descriptive, relational account of how French industrial policy is organised, legislated, funded, administered and
overseen across the electro-industrial economy. It applies the US Institutional Atlas brief to France with the same
engine, taxonomies and research rules. EU-level rules, bodies and money are in the [EU Atlas](../eu/README.md); a link table connects the two.
Status: v0.1 (2026-12-24), AI-provisional; nothing is researcher-verified yet.

| Document | Contents |
|---|---|
| [METHODOLOGY_FRA.md](METHODOLOGY_FRA.md) | How the shared schema maps onto French institutions, law, Parliament and budget; the boundary with the EU Atlas |
| [COVERAGE_AND_LIMITATIONS.md](COVERAGE_AND_LIMITATIONS.md) | Coverage achieved, known gaps, how to read the data |
| [IMPLEMENTATION_REPORT.md](IMPLEMENTATION_REPORT.md) | What was built, verification results, review priorities |
| [IPS_CORRECTIONS_RECOMMENDED.md](IPS_CORRECTIONS_RECOMMENDED.md) | Differences from the Industrial Policy Strength records (partly applied) |
| `../METHODOLOGY.md`, `../DATA_DICTIONARY.md`, `../EXPORT_SPECIFICATIONS.md` | Shared rules, fields and exports (apply unless METHODOLOGY_FRA.md says otherwise) |

Data: `data/institutional_atlas/fra/` (registries `*.yml`, `crosswalks/`, `sources/`, `review_queue/`).
Config: `config/institutional_atlas/fra/vocab.yml` (vocabularies plus the `country:` block).
Outputs (versioned): `outputs/institutional_atlas/fra/` (tables, queries, profiles, exports, figures,
`HANDBOOK_PART_III_DRAFT.md` = the French companion chapters, `explorer.html`).

```
# optional: point at a built NEIS French subsidy ledger for fiscal and observed-use views
$env:OPSI_IA_LEDGER = "<path to>/fra_subsidy_records.csv"
Rscript scripts/71_build_institutional_atlas.R --country fra    # compile + validate + views + profiles + exports (--check: validate only)
Rscript scripts/73_atlas_handbook_exhibits.R --country fra      # exhibits as NEIS cards (PNG + SVG) and the companion chapters
Rscript scripts/72_build_atlas_explorer.R --country fra         # offline explorer.html
Rscript scripts/74_query_institutional_atlas.R --country fra --preset all
```
