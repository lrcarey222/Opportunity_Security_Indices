# Australian Industrial Policy Institutional Atlas

A descriptive, relational account of how Australian (Commonwealth) industrial policy is organised, legislated,
funded, administered and overseen across the electro-industrial economy. It applies the US Institutional Atlas brief
to Australia with the same engine, taxonomies and research rules, as a companion to Part III of the US Industrial
Policy Handbook 2027 and as groundwork for Australia-related sectoral compacts and Sector Roadmaps.
Status: v0.1 (2026-12-20), AI-provisional; nothing is researcher-verified yet.

| Document | Contents |
|---|---|
| [METHODOLOGY_AUS.md](METHODOLOGY_AUS.md) | How the US schema maps onto Australian institutions, Acts, Parliament and the Budget; money and Parliament rules |
| [COVERAGE_AND_LIMITATIONS.md](COVERAGE_AND_LIMITATIONS.md) | Coverage achieved, known gaps, how to read the data |
| [IMPLEMENTATION_REPORT.md](IMPLEMENTATION_REPORT.md) | What was built, verification results, review priorities |
| `../METHODOLOGY.md`, `../DATA_DICTIONARY.md`, `../EXPORT_SPECIFICATIONS.md` | Shared rules, fields and exports (apply unless METHODOLOGY_AUS.md says otherwise) |

Data: `data/institutional_atlas/aus/` (registries `*.yml`, `crosswalks/`, `sources/`, `review_queue/`).
Config: `config/institutional_atlas/aus/vocab.yml` (vocabularies plus the `country:` block).
Outputs (versioned): `outputs/institutional_atlas/aus/` (tables, queries, profiles, exports, figures,
`HANDBOOK_PART_III_DRAFT.md` = the Australian companion chapters, `explorer.html`).

```
# optional: point at a built NEIS Commonwealth subsidy ledger (scripts/50-51) for fiscal and observed-use views
$env:OPSI_AUS_OUT_DIR = "<repo>/data/processed/aus_subsidies"
Rscript scripts/71_build_institutional_atlas.R --country aus     # compile + validate + views + profiles + exports (--check: validate only)
Rscript scripts/73_atlas_handbook_exhibits.R --country aus       # exhibits as NEIS cards (PNG + SVG) and the companion chapters
Rscript scripts/72_build_atlas_explorer.R --country aus          # offline explorer.html
Rscript scripts/74_query_institutional_atlas.R --country aus --preset all
python -I scripts/utils/ia_merge_staging.py <repo> --country aus # merge research staging folders (data/institutional_atlas/aus/_staging)
```
