# G. Competitive exposure of grid equipment (pilot 2)

Built by `Rscript scripts/capability_space/diag_industry.R --technology=grid`. Codes, labels and captions are in `config/capability_space/technologies/grid/industry.yml`. Same methods as the auto pilot (`../../G_competitive_exposure/README.md`), except G4, which is specific to grid. Descriptive only.

**Coverage: read this first.** NAICS codes are broader than grid equipment. HS codes describe products, not end use. Groups marked `*` in G2 (same groups in G3) also serve buildings, vehicles, data centres or electronics.

## What is shown
- **G1** (`G1_import_penetration.{csv,png}`): imports / (domestic output - exports + imports), 2013-2025, with three denominators kept separate: Census ASM shipments (to 2021), Economic Census shipments (2017, 2022) and BEA detail gross output (to 2025).
- **G2** (`G2_partner_import_shares.{csv,png}`): partner shares of US imports for 15 HS6 groups (`concordances/grid_trade_hs6.csv`; AC generators excluded). EU27 contains Germany.
- **G3** (`G3a`, `G3b`, `G3_atlas_export_share_rca.csv`): world export share and RCA by group, 1995-2024. In HS1992 the electrical steel group is all silicon-electrical steel.
- **G4a** (`G4a_ppi_*`): BLS producer price indexes for transformers, switchgear, cable and steel inputs.
- **G4b** (`G4b_lead_times.png`, `G4b_lead_times_prices_curated.csv`): lead times quoted in public documents, one row per statement. Source: `data/capability_space/curated/grid_lead_times_prices.csv`.
- **G4c** (`G4c_price_change_comparison.{csv,png}`): price increases quoted in the same documents next to the PPI change.
- **G5** (`G5_*`): majority-foreign-owned affiliates' share of 3353 and 3359 employment, 2007-2024. No owner-country split is published at this level.
- **G6** (`G6_*`): context lines: LP, US-inventor share of patent grants, import penetration.

## Caveats
- **335929 and 33592:** imports fall by half or more in 2022, and 335929 also breaks in 2017. Both dates match HS revisions; a concordance break is likely but not verified. Do not read across them.
- **335999** exceeds 100% with the BEA denominator in 2025: a scope mismatch, not a market share.
- **G4b is not a time series.** The statements differ in definition, sample and equipment size. They are survey averages and stakeholder statements, not official statistics. Two sources differ on some price ranges (see `notes`).
- **WPU101707** (cold-rolled sheet and strip) stands in for electrical steel, which has no PPI of its own here.
- **G5:** affiliates are classified by main industry, so steps can reflect acquisitions or reclassification. 3359 is withheld for 2008-2015.
- Suppressed cells are missing, not zero. Vertical lines mark policy events for reference; no causal interpretation.

## What this does not show
- Whether imported equipment went to grid operators.
- Plant capacity, order backlogs, or supply by voltage or MVA class.
- Any effect of a tariff or law on prices, imports or lead times.
