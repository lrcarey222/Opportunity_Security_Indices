# Korean Industrial Policy Institutional Atlas

A descriptive, relational account of how Korean (national) industrial policy is organised, legislated, funded,
administered and overseen across the electro-industrial economy. It applies the US Institutional Atlas brief to Korea
with the same engine, taxonomies and research rules, as a companion to Part III of the US Industrial Policy Handbook
2027 and as groundwork for Korea-related sectoral compacts and Sector Roadmaps.
Status: v0.1 (2026-12-22), AI-provisional; nothing is researcher-verified yet.

| Document | Contents |
|---|---|
| [METHODOLOGY_KOR.md](METHODOLOGY_KOR.md) | How the US schema maps onto Korean institutions, Acts, the National Assembly and the budget; money and Assembly rules |
| [COVERAGE_AND_LIMITATIONS.md](COVERAGE_AND_LIMITATIONS.md) | Coverage achieved, known gaps, how to read the data |
| [IMPLEMENTATION_REPORT.md](IMPLEMENTATION_REPORT.md) | What was built, verification results, review priorities |
| [IPS_CORRECTIONS_RECOMMENDED.md](IPS_CORRECTIONS_RECOMMENDED.md) | Differences from the Industrial Policy Strength Korea records (not applied) |
| `../METHODOLOGY.md`, `../DATA_DICTIONARY.md`, `../EXPORT_SPECIFICATIONS.md` | Shared rules, fields and exports (apply unless METHODOLOGY_KOR.md says otherwise) |

Data: `data/institutional_atlas/kor/` (registries `*.yml`, `crosswalks/`, `sources/`, `review_queue/`).
Config: `config/institutional_atlas/kor/vocab.yml` (vocabularies plus the `country:` block).
Outputs (versioned): `outputs/institutional_atlas/kor/` (tables, queries, profiles, exports, figures,
`HANDBOOK_PART_III_DRAFT.md` = the Korean companion chapters, `explorer.html`).

```
# optional: point at a built NEIS Korea subsidy ledger for fiscal and observed-use views
$env:OPSI_IA_LEDGER = "<path to>/kor_subsidy_records.csv"
Rscript scripts/71_build_institutional_atlas.R --country kor     # compile + validate + views + profiles + exports (--check: validate only)
Rscript scripts/73_atlas_handbook_exhibits.R --country kor       # exhibits as NEIS cards (PNG + SVG) and the companion chapters
Rscript scripts/72_build_atlas_explorer.R --country kor          # offline explorer.html
Rscript scripts/74_query_institutional_atlas.R --country kor --preset all
```
