# Japanese Industrial Policy Institutional Atlas

A descriptive, relational account of how Japanese (national) industrial policy is organised, legislated, funded,
administered and overseen across the electro-industrial economy. It applies the US Institutional Atlas brief to Japan
with the same engine, taxonomies and research rules, as a companion to Part III of the US Industrial Policy Handbook
2027 and as groundwork for Japan-related sectoral compacts and Sector Roadmaps.
Status: v0.1 (2026-12-21), AI-provisional; nothing is researcher-verified yet.

| Document | Contents |
|---|---|
| [METHODOLOGY_JPN.md](METHODOLOGY_JPN.md) | How the US schema maps onto Japanese institutions, Acts, the Diet and the budget; money and Diet rules |
| [COVERAGE_AND_LIMITATIONS.md](COVERAGE_AND_LIMITATIONS.md) | Coverage achieved, known gaps, how to read the data |
| [IMPLEMENTATION_REPORT.md](IMPLEMENTATION_REPORT.md) | What was built, verification results, review priorities |
| [IPS_CORRECTIONS_RECOMMENDED.md](IPS_CORRECTIONS_RECOMMENDED.md) | Differences from the Industrial Policy Strength Japan records (not applied) |
| `../METHODOLOGY.md`, `../DATA_DICTIONARY.md`, `../EXPORT_SPECIFICATIONS.md` | Shared rules, fields and exports (apply unless METHODOLOGY_JPN.md says otherwise) |

Data: `data/institutional_atlas/jpn/` (registries `*.yml`, `crosswalks/`, `sources/`, `review_queue/`).
Config: `config/institutional_atlas/jpn/vocab.yml` (vocabularies plus the `country:` block).
Outputs (versioned): `outputs/institutional_atlas/jpn/` (tables, queries, profiles, exports, figures,
`HANDBOOK_PART_III_DRAFT.md` = the Japanese companion chapters, `explorer.html`).

```
# optional: point at a built NEIS Japan subsidy ledger for fiscal and observed-use views
$env:OPSI_IA_LEDGER = "<path to>/jpn_subsidy_records.csv"
Rscript scripts/71_build_institutional_atlas.R --country jpn     # compile + validate + views + profiles + exports (--check: validate only)
Rscript scripts/73_atlas_handbook_exhibits.R --country jpn       # exhibits as NEIS cards (PNG + SVG) and the companion chapters
Rscript scripts/72_build_atlas_explorer.R --country jpn          # offline explorer.html
Rscript scripts/74_query_institutional_atlas.R --country jpn --preset all
```
