# Pipeline data QC summary

Generated 2026-12-16 13:49 EST by `scripts/qc/run_data_qc.R`. Layer: **pipeline** (processed tables), not the shipped bundle.

- Pipeline table: `outputs/strategic_position_tbl.rds` modified 2026-12-16 18:47 UTC, md5 `ce4143e56fc77faf8164202dde8b4392`, 14454 rows
- Shipped bundle release compared against: `rel-126f0e72e8ce` (`posture:2026-12-16T14:41:38Z@e1df2b32|country:2026-10-31T15:58:15Z@4bb2adc|sector:3aa6d3fc0c05908d31a0b44b0d999517|aib:2026-12-15T13:13:12Z|strategic:c1736c4a25c7a33e73d56466eac415e6|memos:1ab3c7644e0ae1d00db0489a4c405306943f034ac44e3266b1b2dcfd0baf3058`)
- Checks: 0 fail, 28 warn, 155 info

Passing checks are not evidence the analysis is right; they only say these defects were not found.

## Release alignment (can each shipped bundle be traced to these processed outputs?)
- [info] posture: bundle created 2026-12-16 14:41 UTC, processed output 2026-12-16 18:47 UTC; the processed output is newer than the bundle and reproduces its results (0 choice changes, 0 cells on one side only, max input difference 0.0005)
- [info] aib: bundle created 2026-12-15 13:13 UTC, processed output 2026-12-16 18:47 UTC; the processed output is newer than the bundle and reproduces its results (outputs/aib/aib_node_classification.csv vs compacts.82f3bb30.json: 0 of 77 node classes differ)

## Fails
- none

## Warnings needing a human explanation
- `numeric_share_sum_trade_benchmark_share` (strategic_position_tbl, n=35): trade_benchmark_share summed over the economies of a node exceeds 1 + 0.02 (double counting, or shares on different bases stacked); per-basis sums from trade_benchmark_source show which basis adds the excess
- `trade_shares_china_share_le_top` (strategic_position_tbl, n=490): china_share exceeds the top single supplier's share (exposure_basis: (none)=173, base=154, blend=163): china_share counts CHN + HKG + MAC (SP_CHINA_ISO3), top_supplier_share one exporter; on blend rows both are T12M blends but top_supplier_iso3 is the base year's
- `trade_shares_china_top_agree` (strategic_position_tbl, n=700): the top supplier is China but china_share differs from top_supplier_share by more than 0.005 (exposure_basis: (none)=222, base=145, blend=333)
- `class_excluded_rows_in_contender_set` (strategic_position_tbl, n=9): excluded rows (posture_exclusion) counted as contenders in 9 nodes: they set other economies' cp_contender_pct
- `class_exactly_on_threshold_cp` (strategic_position_tbl, n=15): cp_contender_pct exactly at its threshold 0.75 (inclusive rule: counts as high) (choices: catch_up=6, watch=9); 92 decided cells within the borderline band 0.05
- `class_node_constant_prize_near_threshold` (strategic_position_tbl, n=3): nodes where every economy carries the same prize within 0.05 of the 0.60 threshold: the whole node flips together
- `schema_theme_key_unique` (critical_minerals_production_tbl, n=432): rows unique on Country, iso3c, tech, supply_chain, sub_sector, category, variable, data_type, Year
- `numeric_theme_inf_nan` (reserves_tbl, n=1714): Inf or NaN values (a division by zero upstream); by variable: Overall Reserves Index: 1714
- `schema_theme_stage_vocabulary` (cm_fdi_projects_tbl, n=1042): column supply_chain: 1042 rows carry a legacy stage label (Upstream / Midstream / Downstream); 0 unknown stage labels
- `trade_mirror_vs_reported` (current_trade_dyads_tbl, n=7971): 7971 of 22615 exporter-reported dyad x code flows (same 12-month window, both sides >= 100000) differ from the partner's mirror imports by more than x2.0; median mirror/reported 0.977; 30.0% of matched value
- `hs6_known_misfiling_281290` (energy_hs6_master, n=3): HS 2812.90 is NF3 / SF6 (non-metal halides), not cabling; live basket rows filing it there: 3
- `prov_missing_licence` (raw_inputs_manifest, n=40): 40 of 80 external (api/manual) inputs have no licence (13 derived/generated inputs also lack it); filled for 40 of 93 entries
- `prov_licence_conflict` (sector_dictionary_vs_raw_manifest, n=7): dictionary source and raw-manifest entry for the same dataset disagree on reuse (62 linked pairs checked)
- `prov_licence_self_conflict` (sector_dictionary, n=3): dictionary sources whose licence field is permissive while their attribution / issues text names a non-commercial or restricted licence
- `tp_trade_without_production` (strategic_position_tbl x production evidence, n=85): 85 cells flagged trade_without_production (choices: (excluded)=2, catch_up=36, partner=3, preserve=5, secure=1, watch=38)
- `tp_entrepot_signature` (strategic_position_tbl x production evidence, n=57): 57 cells flagged entrepot_signature (choices: (excluded)=2, catch_up=28, partner=3, preserve=6, watch=18)
- `tp_trade_driven_position` (strategic_position_tbl x production evidence, n=295): 295 cells flagged trade_driven_position (choices: catch_up=191, partner=15, preserve=43, watch=46)
- `drift_large_input_moves` (drift: previous table strategic_position_tbl.rds -> pipeline 2026-12-16, n=1): cells with an input moving by more than 0.15
- `drift_compact_membership_changes` (drift: AIB AIB bundle 2026-12-15 -> pipeline outputs/aib 2026-12-16, n=3): 3 of 73 compacts with the same node set in both releases change their minimum coalition
- `drift_compact_set_changes` (drift: AIB AIB bundle 2026-12-15 -> pipeline outputs/aib 2026-12-16, n=1): 0 compact node sets only in the previous release, 1 only in the current (compacts formed, dissolved or re-scoped)

## Trade vs production flags (`pipeline_trade_production_flags.csv`)
- entrepot_signature: 57
  - JPN Batteries/Components (catch_up): re-export candidate: export share 12.8% (comtrade), stage imports 0.59x benchmark exports, production / capacity measured as zero
  - SGP Electric Grid/Components (catch_up): re-export candidate: export share 9.6% (comtrade), stage imports 0.74x benchmark exports, no production / capacity source covers this stage; a known re-export hub
  - DEU Solar/Assembly (preserve): re-export candidate: export share 8.4% (comtrade), stage imports 0.96x benchmark exports, production / capacity measured as zero
  - BEL Wind/Refining (catch_up): re-export candidate: export share 7.7% (comtrade), stage imports 0.13x benchmark exports, production / capacity measured as zero; a known re-export hub
  - SGP Gas/Components (preserve): re-export candidate: export share 6.7% (comtrade), stage imports 0.90x benchmark exports, no production / capacity source covers this stage; a known re-export hub
- export_exceeds_production: 46
  - MYS Electric Vehicles/Refining (catch_up): export share 22.8% is 4.4x the measured production share 5.1% (iea_mineral_refining:Rare Earths)
  - USA Electric Vehicles/Refining (secure): export share 17.7% is 3.4x the measured production share 5.3% (iea_mineral_refining:Rare Earths)
  - DEU Wind/Components (preserve): export share 10.4% is 17.8x the measured production share 0.6% (manufacturing_share:Overall Market Share)
  - POL Batteries/Assembly (catch_up): export share 8.1% is 3.4x the measured production share 2.4% (manufacturing_share:Overall Market Share)
  - HUN Batteries/Assembly (preserve): export share 7.5% is 3.1x the measured production share 2.5% (manufacturing_share:Overall Market Share)
- no_production_data_stage: 227
  - FRA Nuclear/Refining (preserve): export share 37.9% (comtrade); no production or capacity source covers Nuclear Refining: no production evidence (not imputed)
  - NLD Nuclear/Refining (catch_up): export share 30.6% (comtrade); no production or capacity source covers Nuclear Refining: no production evidence (not imputed)
  - CHN Electric Grid/Components (preserve): export share 28.8% (comtrade); no production or capacity source covers Electric Grid Components: no production evidence (not imputed)
  - CHN Nuclear/Assembly (preserve): export share 26.0% (comtrade); no production or capacity source covers Nuclear Assembly: no production evidence (not imputed)
  - CHN Oil/Assembly (preserve): export share 25.7% (comtrade); no production or capacity source covers Oil Assembly: no production evidence (not imputed)
- trade_driven_position: 295
  - FRA Nuclear/Refining (preserve): choice preserve, CP among contenders 0.95; export_position 0.91 is 100.0% of the 1 observed CP families' sum; no production / capacity source covers this stage
  - NLD Nuclear/Refining (catch_up): Catch Up anchored only on trade (direct_supply_share;direct_export_share); export share 30.6%; no production / capacity source covers this stage
  - CHN Electric Grid/Components (preserve): choice preserve, CP among contenders 0.98; export_position 0.90 is 54.7% of the 2 observed CP families' sum; no production / capacity source covers this stage
  - CHN Nuclear/Assembly (preserve): choice preserve, CP among contenders 0.98; export_position 0.89 is 50.5% of the 2 observed CP families' sum; no production / capacity source covers this stage
  - CHN Oil/Assembly (preserve): choice preserve, CP among contenders 0.99; export_position 0.88 is 100.0% of the 1 observed CP families' sum; no production / capacity source covers this stage
- trade_without_production: 85
  - JPN Batteries/Components (catch_up): export share 12.8% (comtrade) but production / capacity measured as zero (30 economies measured: CM-FDI (Net Zero Industrial Policy Lab))
  - KOR Batteries/Components (preserve): export share 10.7% (comtrade) but production / capacity measured as zero (30 economies measured: CM-FDI (Net Zero Industrial Policy Lab))
  - DEU Solar/Assembly (preserve): export share 8.4% (comtrade) but production / capacity measured as zero (214 economies measured: CM-FDI (Net Zero Industrial Policy Lab); CP family manufacturing_capacity (GCIM operating capacity index); Rhodium Group and MIT CEEPR, Clean Investment Monitor Global 2026 (Q4 2025 data))
  - BEL Wind/Refining (catch_up): export share 7.7% (comtrade) but production / capacity measured as zero (218 economies measured: CP family production_position (Production/size: EI, IEA CM, Red Book); IEA Critical Minerals Database; IEA Critical Minerals Dataset (Total supply for key minerals))
  - POL Wind/Refining (catch_up): export share 6.5% (comtrade) but production / capacity measured as zero (218 economies measured: CP family production_position (Production/size: EI, IEA CM, Red Book); IEA Critical Minerals Database; IEA Critical Minerals Dataset (Total supply for key minerals))

## Drift (`pipeline_drift_*.csv`)
- posture bundle 2026-12-16 (e1df2b32) -> pipeline 2026-12-16: 0 cells change choice
- previous table strategic_position_tbl.rds -> pipeline 2026-12-16: 0 cells change choice
- AIB (AIB bundle 2026-12-15 -> pipeline outputs/aib 2026-12-16): 0 of 77 node classes change; compacts matched on node set: 3 membership changes, 1 node sets on one side only; 0 compact IDs reused for a different node set

## Golden cases (`pipeline_golden_case_status.csv`)
A fail on a table other than the release a case was pinned to is drift evidence between the two (see Release alignment for which is newer); a fail on the pinned release means the case is out of date or wrong.

- pipeline strategic_position_tbl 2026-12-16 18:47 UTC: not_applicable=3, pass=28
- pipeline outputs/aib 2026-12-16 18:47 UTC: not_applicable=1, pass=3
- posture bundle 2026-12-16 (e1df2b32): not_applicable=3, pass=28
- AIB bundle 2026-12-15: not_applicable=1, pass=3
