# Adding a technology or a country

The module was built so that expansion is mostly a mapping exercise, not new acquisition code. `scripts/68_capability_space_extensibility_demo.R` runs the checks below for grid power electronics (technology) and the Republic of Korea (country) and writes `outputs/capability_space/diagnostics/X_extensibility/` (capability reuse table, export RCA and patent specialization for KOR vs USA).

## Adding a technology

1. **Reuse capabilities.** Add `data/capability_space/mappings/extension_<technology>.yml`, with activities and `requires` rows in the same format as `pilot_activities.yml`. Use a new activity-id prefix (e.g. `GPE-`) and reference existing capability ids. Add a manifestation under an existing capability only when it meets granularity rule G3 (`docs/capability_space/ONTOLOGY.md`). Add a new capability only when rules G1 and G2 justify it.
2. **Link the canonical ids.** Use OSI `tech` names and AIB `node_id`s (`aib_slug` of the dictionary sub-sector; see `config/aib_strategic_compacts.yml`). Do not invent node ids.
3. **Extend the classifications.**
   - Add the technology's NAICS codes to `industries:` in `config/capability_space/module.yml`, with a `role`.
   - Add HS6 codes to the activity (`hs6:`). The Atlas pull (`fetch_trade.R --only=atlas`) keeps product rows for every `hs6:` code in any mapping file, so world shares and RCA for a new technology need only a rerun. The US Census trade pull still uses `concordances/auto_trade_hs6.csv`; add a basket CSV there for partner-level US trade.
   - Add CPC groups to `concordances/patents_cpc_scope.csv` with a `domain`.
   - The fetchers already pull complete classifications (all industries, occupations and CPC classes) where the source allows it. Most observations therefore already exist, and the new codes simply select them.
4. **Rebuild.** Re-run the affected fetchers (cached raw files are reused for the same vintage), then `scripts/66_build_capability_space.R --strict` and `scripts/67_capability_space_diagnostics.R`.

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
