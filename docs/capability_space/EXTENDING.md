# Adding a technology or a country

The module was built so that expansion is mostly a mapping exercise, not new acquisition code. `scripts/68_capability_space_extensibility_demo.R` runs the checks below for grid power electronics (technology) and the Republic of Korea (country) and writes `outputs/capability_space/diagnostics/X_extensibility/` (capability reuse table, export RCA and patent specialization for KOR vs USA).

## Adding a technology

The grid equipment pilot (`GRID_PILOT.md`) is the worked example of a full second technology. Beyond the steps below it needed:
- a `technologies.<id>` block in `config/capability_space/module.yml` (label, transition axis, `transition_values` per role, class labels, `focal_domains`);
- a top-level `technology: <id>` in the mapping file and a `transition` value on each requirement (vocab `transition_relation`);
- one spec per diagnostic step in `config/capability_space/technologies/<id>/<step>.yml` (`registry.yml` for Outputs B, H and I: matrix tables, relation column, chart text and coverage caveat, preservation settings, literature-link globs);
- `scripts/67_capability_space_diagnostics.R --technology=<id>`, which writes to `outputs/capability_space/diagnostics/<id>/`.

The auto outputs must not change when a technology is added: run the auto diagnostics before and after with `OPSI_CAPABILITY_SPACE` pointing at a copy of `module.yml` whose `paths.diagnostics` is a scratch folder, and diff every CSV.

1. **Reuse capabilities.** Add `data/capability_space/mappings/<technology>_activities.yml` (or `extension_<technology>.yml` for a light demo), with activities and `requires` rows in the same format as `pilot_activities.yml`. Give the file a top-level `technology: <id>` listed under `technology` in `config/capability_space/vocab.yml`. A light extension needs nothing more: without a `technologies.<id>` block in `module.yml` it gets no per-technology tables or diagnostics, and its `transition_relation` stays `not_vehicle_specific`. Use a new activity-id prefix (e.g. `GRD-`) and reference existing capability ids. Add a manifestation under an existing capability only when it meets granularity rule G3 (`docs/capability_space/ONTOLOGY.md`). Add a new capability only when rules G1 and G2 justify it.
2. **Link the canonical ids.** Use OSI `tech` names and AIB `node_id`s (`aib_slug` of the dictionary sub-sector; see `config/aib_strategic_compacts.yml`). Do not invent node ids.
3. **Extend the classifications.**
   - Add the technology's NAICS codes to `industries:` in `config/capability_space/module.yml`, with a `role`.
   - Add HS6 codes to the activity (`hs6:`). The Atlas pull (`fetch_trade.R --only=atlas`) keeps product rows for every `hs6:` code in any mapping file, so world shares and RCA for a new technology need only a rerun. The US Census trade pull uses one basket per technology (`concordances/<technology>_trade_hs6.csv`, rules in `R/capability_space/cs_trade.R`); add a basket there for partner-level US trade, and build it with `fetch_trade.R --rebuild-basket=<technology>`.
   - Add CPC groups to `concordances/patents_cpc_scope.csv` with a `domain`, as a new scope layer (next section).
   - The fetchers already pull complete classifications (all industries, occupations and CPC classes) where the source allows it. Most observations therefore already exist, and the new codes simply select them.
4. **Rebuild.** Re-run the affected fetchers (cached raw files are reused for the same vintage), then `scripts/66_build_capability_space.R --strict` and `scripts/67_capability_space_diagnostics.R`.

### Patent scope layers

`concordances/patents_cpc_scope.csv` holds one layer of rows per technology. The layer comes from the `scope_id` prefix: `GRD-` rows are the `grid` layer, `BSC-` rows (`scope_set: battery_stage`) are the battery-stage overlay, which is matched separately and never enters a layer, and every row without a registered prefix is the `auto` layer. Register a new prefix in `cs_patents_scope_layer()` (`R/capability_space/cs_patents.R`).

- **Matching.** Each CPC code is matched to its longest prefix within each layer separately. The same or a nested prefix can therefore appear in two layers (`ADJ-H02J3` and `GRD-H02J3`) without taking codes from the other. A domain must sit in one layer; `cs_patents_scope_check()` stops the build otherwise.
- **Count tables.** `counts_scope_*`, `counts_domain_*` and `counts_main_group_*` hold the rows of all layers. Select domains when reading them: `D.csv_domain_layers` (layers) or `D.csv_domains` (list) in `networks.yml`.
- **Patent-level tables.** `patents_in_scope`, `cooccurrence_subclass_period5_in_scope`, `citation_flows_subclass_in_scope` and the `firm_groups_*` tables depend on which patents are in scope, so they are written once per scope set. Each technology names its set in `networks.yml`, for example `D.patent_scope: {layers: [auto, grid], table_suffix: "_auto_grid"}`. The set without a suffix is the auto layer alone. A new technology takes a new suffix, so existing tables keep their content.
- **Cost.** `fetch_patents.R --stage=build` reads the specs and builds every set. Each extra set lengthens the build and adds a patent-level file of about 90 MB (git-ignored).

The co-location method has the same issue with counties. List the NAICS codes that define its county universe in `E.colocation_universe_naics`, so county codes pulled for another technology do not change it.

## Adding a country

1. **Check internationally harmonised sources first.** These already hold every country:
   - Atlas HS92 trade (`atlas_hs92`).
   - Patents by inventor country (`uspto_patentsview`; US grants only, so expect home bias).
   - OECD STAN (`fetch_oecd_stan.R --countries=...`): ISIC Rev. 4 industry accounts for OECD members (not China or India). Compare within-country ratios; levels need PPPs.
2. **Write a country adapter.** National statistics need one adapter per source family: `scripts/capability_space/fetch_<source>_<iso3>.R`, writing the same `observations` schema with the national classification kept (`classification_system` KSIC, JSIC, WZ and so on, plus version). Add a system-to-system concordance to ISIC/NAICS in `concordances` with a `mapping_quality`. Never relabel national codes as NAICS.
3. **Make the comparability calls explicit:**
   - PPP vs market exchange rates (keep native currency and record the conversion method in the derived indicator).
   - Nominal vs real, and price deflators.
   - Hours definitions.
   - Capital measurement.
   - Industry coverage.
   - Establishment vs enterprise basis.
   - Patenting propensity.

   Record each one in the indicator's `intl_comparability` field. Where two countries cannot be compared, say so and do not compare them.
4. **Occupations.** O*NET is US-only. For other countries, use ISCO-08 national labour-force data with the ISCO↔SOC crosswalk (BLS publishes one), marked `partial` or `ambiguous`.

## What does not change

None of these change: the schema, the vocabularies, the capability registry, the validators, the build, the observation status semantics, or the evidence registries. When an extension needs a schema change, treat that as a design signal and record it in `docs/capability_space/BACKLOG.md`.
