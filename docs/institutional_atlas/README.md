# US Industrial Policy Institutional Atlas

A descriptive, relational account of how US industrial policy is organized, authorized, funded, administered and
overseen across the electro-industrial economy. Built for Part III of the US Industrial Policy Handbook 2027.
Status: v0.1.0 (2026-12-13), AI-provisional; nothing is researcher-verified yet.

| Document | Contents |
|---|---|
| [INSTITUTIONAL_ATLAS_ARCHITECTURE.md](INSTITUTIONAL_ATLAS_ARCHITECTURE.md) | Relational model, reuse of existing ids, code layout, run order |
| [METHODOLOGY.md](METHODOLOGY.md) | Research protocol, verification ladder, rules for authorities, money, sectors, Congress, evidence |
| [DATA_DICTIONARY.md](DATA_DICTIONARY.md) | Every registry field and crosswalk column |
| [REPOSITORY_AUDIT_AND_DATA_READINESS.md](REPOSITORY_AUDIT_AND_DATA_READINESS.md) | What existed, what was reused, what was missing |
| [EXPORT_SPECIFICATIONS.md](EXPORT_SPECIFICATIONS.md) | PAM and Sector Roadmap exports |
| [COVERAGE_AND_LIMITATIONS.md](COVERAGE_AND_LIMITATIONS.md) | Coverage achieved, known gaps, how to read the data |
| [IMPLEMENTATION_REPORT.md](IMPLEMENTATION_REPORT.md) | What was built, verification results, priorities |
| [aus/README.md](aus/README.md) | Australian Atlas (engine v0.3 country layer: `--country aus`) |
| [jpn/README.md](jpn/README.md) | Japanese Atlas (same country layer: `--country jpn`) |
| [kor/README.md](kor/README.md) | Korean Atlas (same country layer: `--country kor`) |
| [eu/README.md](eu/README.md) | EU Atlas (same country layer: `--country eu`) |
| [deu/README.md](deu/README.md), [fra/README.md](fra/README.md) | German and French Atlases, linked to the EU Atlas (`--country deu`, `--country fra`) |
| [gbr/README.md](gbr/README.md) | UK Atlas (same country layer: `--country gbr`) |
| [can/README.md](can/README.md) | Canadian Atlas, federal and provincial (same country layer: `--country can`) |

Data: `data/institutional_atlas/` (registries `*.yml`, `crosswalks/`, `sources/`, `review_queue/`).
Outputs (versioned): `outputs/institutional_atlas/` (tables, queries, profiles, exports, figures,
`HANDBOOK_PART_III_DRAFT.md`, `explorer.html`).

```
Rscript scripts/70_pull_atlas_congress.R          # refresh congressional source tables (GovInfo, Congress.gov)
Rscript scripts/71_build_institutional_atlas.R    # compile + validate + views + profiles + exports (--check: validate only)
Rscript scripts/73_atlas_handbook_exhibits.R      # exhibits 1-10 as NEIS cards (PNG + SVG) and the Part III draft;
                                                  # set OPSI_FONT_DIR to a folder with the Roboto TTFs (else Arial)
Rscript scripts/72_build_atlas_explorer.R         # offline explorer.html
Rscript scripts/74_query_institutional_atlas.R --preset all
```
