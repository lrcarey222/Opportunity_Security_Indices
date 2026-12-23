# Data architecture

The architecture is relational and graph-compatible. A capability is defined once and linked many-to-many to activities, AIB nodes, classifications, observations, literature findings and events. No table is keyed on country × technology × node. Column-level schemas are in `config/capability_space/schema.yml`, controlled vocabularies in `config/capability_space/vocab.yml`, and validators in `R/capability_space/cs_schema.R`.

```
                       ┌──────────────────────┐
   families.yml ──────►│ A capabilities       │◄──── capability_relations (related / complement)
   capabilities.yml    │ (family/capability/  │
                       │  manifestation)      │◄──── C capability_concordances ──► SOC / O*NET / CPC / NAICS codes
                       └─────────┬────────────┘                      ▲
                                 │ many-to-many                      │ C concordances (system↔system:
   pilot_activities.yml ─► B capability_applications                 │   HS↔NAICS, ACS↔SOC/NAICS, O*NET↔SOC,
                                 │  (activity, OSI tech, AIB node_id,│   BEA-IO↔NAICS, CPC scope)
                                 ▼  nature, essentiality, ice_ev,    │
                         pilot_activities  evidence, confidence)     │
                                                                      │
  E indicators ◄── sources ◄── config/capability_space/sources/*.yml  │
        │                                                             │
        ▼                                                             │
  D observations (long; native granularity: geo × classification code × period; status; vintage) ─┘
        ▲
        │ fetch_*.R (raw → normalized → observations)       F relationship_links ─► Evidence Base findings/estimates
        │                                                   G events (competition & policy episodes)
  data/raw/capability_space/<source>/<vintage>/ + MANIFEST.csv
```

## Entities (brief section 6)

| Brief entity | Table(s) | Key | Notes |
|---|---|---|---|
| A. Capability registry | `capabilities`, `capability_relations` | `capability_id` | Hierarchy via `parent_id` / `family_id`. |
| B. Capability application mapping | `capability_applications`, `pilot_activities` | `mapping_id` = `<activity>__<capability>` | Links to OSI `technology_id` and AIB `node_id` (list). Holds nature, essentiality, ICE/EV relation, evidence, basis, confidence. No importance weights. |
| C. Classification concordances | `concordances` (system ↔ system), `capability_concordances` (capability ↔ code) | composite | `mapping_quality` is one of exact / partial / inferred / ambiguous. Versions are kept on both sides. `weight` is filled only when the source supplies one. |
| D. Capability observations | `observations/<source_id>.csv.gz` | `observation_id` (hash of identifying fields) | Native granularity. `status` separates reported, zero, missing, suppressed, withheld, not-available and not-applicable. `price_basis`, `vintage`, `evidence_type`, `quality_flag` and source uncertainty are carried per row. |
| E. Indicator registry | `indicators`, `sources` | `indicator_id`, `source_id` | Assembled from one YAML fragment per source. Records what each indicator measures and does not measure, its concept dimension, biases and comparability. `capability_dimensions` is a "speaks to" tag for readers (29 indicators); it never attaches a value to a capability, and every observation's `capability_id` is empty for industry statistics. |
| F. Empirical relationship registry | Evidence Base (`data/evidence_base/studies/*.yml`) + `relationship_links` | `link_id` | Effect sizes, uncertainty and identification stay in the Evidence Base. The link adds relationship type, capability families, causal credibility, external validity, US-auto relevance and conflicts. |
| G. Competition and policy events | `data/capability_space/events/*.yml` → `events` | `event_id` | Each record covers dates, affected products and industries, available data, treatment and comparison groups, identification options, confounders, capability mechanisms and suitability. |

## Identifier conventions

- **Geography:** ISO3 for countries. `USA-ST-<FIPS2>`, `USA-CO-<FIPS5>` and `USA-MSA-<CBSA>` for US subnational units. `WLD` for world. `geo_level` is always stated.
- **Classifications:** `classification_system` + `classification_version` + `classification_code`, as published (e.g. NAICS 2017 `336111`, BEA `3361MV`, SOC 2018 `17-2141`, CPC `H01M`, HS 2017 `870380`). Codes from different versions are never summed. The build warns when the same key appears under two versions.
- **Indicators:** `<source prefix>.<measure>`, stable across vintages.
- **Technology and node:** OSI `tech` (from energy_hs6_master) and AIB `node_id` (`aib_slug(sub_sector)`). No parallel technology taxonomy is created.

## Data layers and lineage

1. **Raw** (`data/raw/capability_space/<source_id>/<YYYY-MM-DD>/`). This layer is immutable per retrieval date and git-ignored. `MANIFEST.csv` records the URL (keys redacted), sha256, bytes and timestamp of every file.
2. **Normalized** (`outputs/capability_space/normalized/<source_id>/`). Tidy, source-faithful tables, git-ignored.
3. **Observations** (`outputs/capability_space/observations/`). Schema-conformant and validated.
4. **Tables, QA and diagnostics** (`outputs/capability_space/{tables,qa,diagnostics}`). Small and committed.

Every derived value (`evidence_type: derived`) names its method in the indicator registry and its inputs in `source_series_id` or `quality_note`. Logs of each acquisition run go to `outputs/capability_space/qa/acquisition_log.tsv`.

## Quality checks (scripts/66, `--strict` to fail)

The build runs these checks:

- Duplicate ids and primary keys.
- Broken foreign keys: capability, activity, indicator and source.
- Vocabulary violations, including invalid country or level codes.
- Mixed units within one indicator.
- Status and value disagreement: zero vs missing, and values carried on suppressed rows.
- Period-format errors.
- Missing source metadata.
- Unregistered indicators.
- Classification-version overlaps, which risk double counting.
- Implausible negative values.
- Year-on-year jumps of more than ×3, written to `qa/discontinuities.csv` for manual review.
- Unresolved O*NET element names.
- Weakly supported capability assignments (expert judgement with low confidence).
- Unknown application domains.

Manual validation samples are recorded in `docs/capability_space/VALIDATION_LOG.md`.
