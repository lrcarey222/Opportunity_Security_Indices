# Industrial Capability Space

A research layer for the AIB Explorer that describes the industrial capabilities behind a technology, how productive the industries using them are, and how international competition has touched them. The first pilot is US automotive and EV manufacturing, extended in December 2026 to the lithium-ion battery supply chain from mining to recycling (Output K); the second is US grid equipment (`GRID_PILOT.md`). The design is technology-agnostic and country-extensible: capabilities, activities, sources and observations are separate registries joined by ids.

**What it is:** a capability ontology, a mapping of production activities to capabilities, a long observation store with explicit status semantics (zero ≠ missing ≠ suppressed), a literature-evidence link table on top of the NEIS Evidence Base, a competition and policy event registry, and descriptive diagnostics.

**What it is not:** an index, a ranking, an optimal tariff or a policy recommendation. Relatedness methods are never merged, the preservation matrix has no scores, industry data are never assigned to capability nodes, and no coefficient is invented.

**Status (2026-12-16):** research draft. Capability mappings are AI-drafted from engineering literature and need sector-expert review before any Explorer use. Nothing in the production Explorer was changed.

## Layout

| Path | Contents |
|---|---|
| `config/capability_space/` | `module.yml` (paths, pilot industries and roles, `technologies:` auto and grid, HTTP settings), `technologies/<id>/<step>.yml` (per-technology diagnostic specs), `schema.yml` (11 tables), `vocab.yml` (controlled vocabularies), `sources/*.yml` (one registry fragment per source) |
| `data/capability_space/ontology/` | 12 capability families, 64 capabilities, 23 manifestations, 32 application domains |
| `data/capability_space/mappings/` | `pilot_activities.yml` (20 auto/EV activities, 81 requirements, `technology: auto`); `grid_activities.yml` (16 grid equipment activities, 82 requirements, `technology: grid`); `extension_battery_supply_chain.yml` (18 battery activities in five stages, 74 requirements; DRAFT); four other draft technology extensions used by J3. Extensions carry a `technology:` id but have no diagnostic spec of their own |
| `data/capability_space/concordances/` | BEA-IO↔NAICS, SIC↔NAICS, O*NET↔SOC, ACS↔NAICS/SOC, CPC scope, HS6 trade baskets (auto, grid), battery-chain HS6 stages (`battery_chain_hs6.csv`), Census country↔ISO3, relatedness sector maps |
| `data/capability_space/literature/` | `links_*.csv`: 136 links (117 + 19 on anchor exit, `links_anchor.csv`) from Evidence Base findings to relationship types and capability families |
| `data/capability_space/events/` | 33 competition and policy episodes (`EVT-*.yml`), nine of them battery-chain events and seven grid events |
| `data/capability_space/curated/` | Auto history, manufacturing performance facts, assembly-plant and battery-cell-plant ownership, US battery supply-chain facilities, grid lead times and prices, preservation-matrix overrides |
| `data/evidence_base/studies/` | 35 studies added to the NEIS Evidence Base for this module |
| `R/capability_space/` | Pure functions (no IO) |
| `scripts/capability_space/` | Fetchers (`fetch_*.R`) and diagnostics (`diag_*.R`) |
| `outputs/capability_space/` | `tables/`, `qa/`, `diagnostics/` (committed); `observations/`, `normalized/` (git-ignored, regenerated) |
| `data/raw/capability_space/` | Raw downloads, one folder per retrieval date with a sha256 `MANIFEST.csv` (git-ignored) |

## Run order

```
# 1. Acquire (each is cached by vintage; set OPSI_CS_VINTAGE to pin a date)
Rscript scripts/capability_space/fetch_bea_industry.R
Rscript scripts/capability_space/fetch_bea_io_mne.R
Rscript scripts/capability_space/fetch_productivity.R
Rscript scripts/capability_space/fetch_census_structure.R      # --only=cbp,cbp_county_totals,cbp_county_sizeclass,bds,asm,ecn
Rscript scripts/capability_space/fetch_commuting_zones.R         # county -> 2020 commuting zone crosswalk (USDA ERS)
Rscript scripts/capability_space/fetch_occupations.R
Rscript scripts/capability_space/fetch_acs_occupations.R
Rscript scripts/capability_space/fetch_patents.R               # stages download/build/all; large
Rscript scripts/capability_space/fetch_trade.R                 # --only=basket,hs,naics,atlas
Rscript scripts/capability_space/fetch_epa_trends.R
Rscript scripts/capability_space/fetch_oecd_stan.R             # 15 OECD countries; --countries=USA,KOR
Rscript scripts/capability_space/fetch_rd.R                    # NCSES BERD tables + BEA NIPA T5.6.5 R&D lines; --only=berd|bea
Rscript scripts/capability_space/fetch_capex.R                 # BEA detailed Fixed Assets, 1997 capital flow table, ACES robotics
Rscript scripts/capability_space/fetch_minerals.R --iea-file=PATH  # IEA Critical Minerals Dataset workbook (supplied locally) + USGS MCS
Rscript scripts/capability_space/fetch_patents.R --stage=scopes  # battery-stage CPC overlay from cached raw files
# 2. Evidence Base (new studies)
Rscript scripts/50_build_evidence_base.R
# 3. Compile and validate
Rscript scripts/66_build_capability_space.R --strict
# 4. Diagnostics A-I (--technology=auto is the default; grid or all for the grid pilot), then the Phase 6 demo
Rscript scripts/67_capability_space_diagnostics.R --technology=all
Rscript scripts/68_capability_space_extensibility_demo.R
# 5. Anchor role of the auto industry (J1-J6)
Rscript scripts/capability_space/diag_anchor_customers.R
Rscript scripts/capability_space/diag_anchor_regions.R
Rscript scripts/capability_space/diag_option_value.R
Rscript scripts/capability_space/diag_anchor_events.R
Rscript scripts/capability_space/diag_anchor_rd.R
Rscript scripts/capability_space/diag_anchor_capex.R
# 6. Battery supply chain (K)
Rscript scripts/capability_space/diag_battery_chain.R
# 7. Auto spillover tests (L); plan frozen in AUTO_SPILLOVER_TEST_PLAN.md. Heavy: run one at a time
Rscript scripts/capability_space/fetch_cps_asec.R              # Census CPS ASEC microdata (about 270 MB)
Rscript scripts/capability_space/fetch_bls_tfp_detail.R
Rscript scripts/capability_space/build_patent_panels.R         # needs the raw files from fetch_patents.R --stage=download
Rscript scripts/capability_space/diag_spillover_carryover.R    # A1, A2
Rscript scripts/capability_space/diag_spillover_knowledge.R    # B1, B2
Rscript scripts/capability_space/diag_spillover_workers.R      # A3
Rscript scripts/capability_space/diag_spillover_tfp.R          # B3
Rscript scripts/capability_space/diag_spillover_postreview.R   # L7, checks chosen after seeing results
Rscript scripts/capability_space/diag_spillover_report.R       # verdicts, charts, README_L.md
# 8. Expert review workbook (needs openxlsx)
Rscript scripts/capability_space/build_review_packet.R
```

API keys come from the environment (`BEA_KEY`, `CENSUS_API_KEY`, `BLS_KEY`, `USPTO_KEY`); none is stored in the repo. A full acquisition takes a few hours, dominated by patents and Census; the build validates 16.5M observations in about 50 minutes on an idle machine.

## Deliverables

| Brief deliverable | Where |
|---|---|
| Repository audit and integration plan | `REPOSITORY_AUDIT.md` |
| Ontology and registry | `ONTOLOGY.md`, `CONCEPTUAL_FRAMEWORK.md`, `data/capability_space/ontology/`, `outputs/capability_space/tables/capabilities.csv` |
| Data architecture | `DATA_ARCHITECTURE.md`, `config/capability_space/schema.yml` |
| US auto/EV capability mapping | `mappings/pilot_activities.yml`, `tables/capability_matrix.csv`, Output B |
| US grid equipment pilot | `GRID_PILOT.md`, `mappings/grid_activities.yml`, `tables/capability_matrix_grid.csv`, `outputs/capability_space/diagnostics/grid/` |
| Source inventory | `SOURCE_INVENTORY.md`, `config/capability_space/sources/` |
| Working scripts | `scripts/capability_space/`, `scripts/66`–`68` |
| Validated tables | `outputs/capability_space/tables/`, `qa/validation_report.csv` |
| Literature database | Evidence Base studies + `literature/links_*.csv`; Output H; `literature/CHINA_IMPORT_COMPETITION_INNOVATION.md`, `PERFORMANCE_AND_OWNERSHIP_EVIDENCE.md` |
| Event registry | `data/capability_space/events/`, `tables/events.csv`, `HISTORICAL_EPISODES.md` |
| Diagnostic charts and tables | `DIAGNOSTICS.md`, `outputs/capability_space/diagnostics/A_*`–`L_*` |
| Research brief on US autos | `briefs/us_auto_capabilities.html` |
| Auto spillover tests | `AUTO_SPILLOVER_TEST_PLAN.md` (frozen), Output L |
| Capability preservation matrix | Output I (`I_preservation_matrix/`), rules in `DIAGNOSTICS.md` |
| Coverage and quality assessment | `COVERAGE_AND_QUALITY.md`, `VALIDATION_LOG.md`, `qa/` |
| Prioritized backlog | `BACKLOG.md` |
| Add-country/technology instructions | `EXTENDING.md`, demo in `diagnostics/X_extensibility/` |
| AIB Explorer integration path | `REPOSITORY_AUDIT.md` section 4 |

## Before this feeds the Explorer

1. Sector-expert review of the capability mappings and the draft link tags (`status: draft` → `reviewed`). The workbook is `outputs/capability_space/review/capability_space_review_packet.xlsx`, rebuilt by `Rscript scripts/capability_space/build_review_packet.R`.
2. Vintage-stamp the build through the change layer. (Sources are registered in `config/source_register.yml`; add a row for any new source.)
3. Acquire NBER-CES and historical OEWS (backlog #1–2).
4. Decide which outputs belong in the Explorer at all. The node capability profile (audit section 4.1) is the natural first step; the preservation matrix is a research-agenda tool, not a public display.
