# Repository audit and integration plan (Industrial Capability Space)

Audited 2026-12-15 against `origin/main` e23c71d1, before any capability-layer code was written. Every finding below was read from main, not from the stale OneDrive working tree.

## 1. What the AIB Explorer already has

| Area | Where | Use for the capability layer |
|---|---|---|
| **Technology and node identifiers** | OSI basket `data/reference/energy_hs6_master.csv` (tech × supply_chain × sub_sector × hs6, six-stage `stage`); AIB node source `data/reference/electro_industrial_hs6_dictionary.csv` (39 sectors > HS6). AIB `node_id` = `aib_slug(sub_sector)` (`R/aib/aib_nodes.R`), e.g. `li-ion-cells-and-packs`, `electric-motors`, `power-semiconductors`; compacts in `config/aib_strategic_compacts.yml` (SC-EV, SC-BATTERIES, SC-MAGNETS, SC-SEMIS, SC-GRID). | Reused. Activities and capability mappings cite OSI `tech` and AIB `node_id`s. No new technology taxonomy was created. |
| **Supply-chain stages** | `config/supply_chain_stages.yml`, `R/utils/supply_chain_stages.R` (Extraction … Recovery) | Reused through the AIB nodes. |
| **Countries** | ISO3 canonical (`R/utils/country.R`), `territory_sovereign_map.csv`, 64-economy allied set from `R/aib/aib_scope.R` | Reused. Observations use ISO3; subnational ids extend it (`USA-ST-26`, `USA-CO-26163`). |
| **Capability-like node descriptors** | `data/reference/posture_node_attributes.csv`: process_knowledge, workforce_suppliers, adjacent_innovation, qualification_time, reconstitution_time and others, by tech:stage | Closest existing construct. It is node-level expert assessment, not a capability registry. Linked in the integration path (section 4). |
| **Trade** | Comtrade pipelines (`scripts/94`, `96`–`99`); Atlas HS92 country × product × year 1995–2024 (`hs92_country_product_year_6.csv`, all countries, in the `stages` worktree's data/raw); Census HS10 imports in `scripts/trade_fence_explainer/20_fetch_carbon_inputs.R` | Atlas HS92 reused for long-run export competitiveness. US trade was re-pulled from the Census API at HS6 × partner and NAICS × partner, because the OSI basket has no ICE vehicles or 8708 parts. |
| **Economic complexity** | Atlas HS4 `distance`, `cog`, `pci` used for AEC feasibility (`R/categories/trade/trade_core.R`); export similarity (`R/charts/export_similarity.R`) | No product-space matrix or ECI file on main. Relatedness here is computed from occupations, patents and I-O, kept separate by method. |
| **Patents** | `config/patent_tech_cpc.yml` (Y02 only), `R/utils/uspto_patents.R`, `scripts/fetchers/uspto_patents.R` (USPTO ODP, 30–45 min, aggregate counts) | Superseded for this module by complete CPC-level data (see the patents source yml). The Y02 config is untouched. |
| **Industry, occupation and patent concordances** | HS10→NAICS (Census concordance, trade-fence module), NAICS→ICIO, UN-CPC→tech (legacy) | No SOC, O*NET, BEA-IO or patent-CPC concordances existed. New ones go in `data/capability_space/concordances/`. |
| **Subnational / clusters** | `subnational/` AIZ module (Python): QCEW county 3361/3363 location quotients, BEA county GDP, NAATBatt plant capacity, battery sector-fit co-location rules | Reused as a design reference. County CBP was added here because CBP gives long, consistent establishment counts. AIZ outputs stay in AIZ. |
| **Literature** | NEIS Industrial Policy Evidence Base (`data/evidence_base/studies/*.yml`, 241 studies; `scripts/50`) with findings, effect estimates, quality and bias ratings, and a verification ladder | Extended, not duplicated. New studies were added as Evidence Base YAMLs. The capability layer adds only a link table (`data/capability_space/literature/links_*.csv`) mapping findings to relationship types and capability families. |
| **Battery chain economics** | `config/portfolio/pilot_us/*`, `outputs/portfolio/pilot_us/battery_chain/research/` (NAATBatt pipeline, ramp/lead times, BatPaC intensities) | Cited as curated performance evidence. Not recomputed. |
| **Provenance and QC** | `config/source_register.yml` → `docs/source_register.csv` (`scripts/03`); manifest `config/raw_inputs_manifest.yml`; QC module (`qc/`); module conventions: unknown ≠ 0, `source_location` for every number, AI extraction capped below human verification | Followed. Each source has a registry fragment, and raw files have a per-vintage MANIFEST.csv with sha256. Registering the new folder sources in `config/source_register.yml` is left for merge time (section 5). |
| **Visualisation** | Dashboard (React/d3): `HeatTable.tsx` (accessible heat matrix with no-data hatching), `PostureMatrix.tsx`, `Sankey.tsx`, `quadScatter.tsx`; no force-directed network component | Proposed for Explorer integration (section 4). The research outputs here are static CSV and PNG. |

## 2. Gaps, which needed new infrastructure

1. **Capability entities.** Nothing in the repo separates capabilities from activities or nodes. New: capability registry, application mapping, capability concordances.
2. **US industry statistics.** No BEA industry, I-O, BLS productivity, CES, OEWS, Census CBP/ASM/BDS or NBER-CES data. New fetchers in `scripts/capability_space/`.
3. **Occupations.** No O*NET, OEWS or ACS data. New.
4. **A long observation store with status semantics.** The theme schema (`R/utils/schema.R`: Country, tech, supply_chain, variable, value, Year) is country × tech-node only. It cannot hold NAICS, SOC or CPC observations at native granularity. New: `observations` schema (config/capability_space/schema.yml) that keeps zero, missing, suppressed and not-applicable distinct.
5. **Competition and policy event registry.** None existed. New.

## 3. Placement (follows repo conventions)

- Pure functions: `R/capability_space/cs_*.R`. IO: `scripts/capability_space/fetch_*.R` and `scripts/66_build_capability_space.R`, `scripts/67_capability_space_diagnostics.R`, `scripts/68_capability_space_extensibility_demo.R`. IO helpers: `scripts/utils/capability_space_io.R`.
- Config and vocab: `config/capability_space/` (module.yml, schema.yml, vocab.yml, `sources/<source_id>.yml`). Curated data: `data/capability_space/`.
- Raw data (git-ignored, one immutable folder per retrieval date): `data/raw/capability_space/<source>/<YYYY-MM-DD>/`. Normalized intermediates (git-ignored): `outputs/capability_space/normalized/`. Validated tables, QA and diagnostics (small, committed): `outputs/capability_space/{tables,qa,diagnostics}`.
- Tests: `tests/testthat/test-capability-space-*.R`.
- Nothing in the production Explorer, its bundles or existing datasets was modified.

## 4. Integration path into the AIB Explorer (proposed, not done)

1. **Node capability profiles.** Join `capability_applications` (activity → capability) to AIB nodes through `pilot_activities.aib_nodes`. A node page could then list the capabilities its activities draw on, with an evidence-status chip. `HeatTable.tsx` already renders a node × capability matrix with no-data hatching.
2. **Cross-check against `posture_node_attributes.csv`.** Its expert fields (process_knowledge, reconstitution_time) are the natural recipients of measured evidence (ramp times, occupational specialisation). Report agreement; do not overwrite.
3. **Country extension.** The schema already accepts any ISO3, and the Atlas, OECD and patent series are all-country. A country tab needs only mappings (`docs/capability_space/EXTENDING.md`).
4. **Evidence Base.** Relationship links surface in the Evidence Explorer (`scripts/52`) as a filter by relationship type.
5. **Before any Explorer integration:** source-register entries, a vintage stamp (the change-layer pattern), and researcher verification of the capability mappings, which are draft and AI-curated.
