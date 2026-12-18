# G. Historical competitive exposure

Built by `scripts/capability_space/diag_industry.R` (pure helpers `R/capability_space/cs_diag_industry.R`). Descriptive only.

## What is shown
- **G1** (`G1_import_penetration.{csv,png}`): imports / (domestic output - exports + imports), 2013-2025, for 3361, 3363, 336111, 336112, 335911 (to 2022) and 335910 (2022 NAICS), with three denominators kept separate: Census ASM shipments (to 2021), Economic Census shipments (2017, 2022), BEA gross output (detail). All components retained; `flag`, `version_mismatch`, `mismatch_note` columns.
- **G2**: partner shares of US imports (CHN, JPN, KOR, MEX, CAN, DEU, EU27, rest of world) for HS 8703 total, 870380 BEV, 870360+870370 PHEV, 8708 parts, 850760 Li-ion. EU27 overlaps DEU and is excluded from the residual.
- **G3**: world export share and RCA, 1995-2024, for USA, CHN, JPN, KOR, DEU, MEX by Atlas basket.
- **G4**: curated 1974-1984 import share of US new-car sales, Japanese exports to the US, VER limits, transplant production. **Not in git:** the series come from Ward's via Atsumi (2017), which may be cited but not redistributed. The rows live in the git-ignored `data/capability_space/curated/restricted/`, so `G4_curated_auto_history.{csv,png}` is git-ignored too. G4 is skipped on a clone without that file.
- **G5**: employment of majority-owned US affiliates (motor vehicles & parts) by ultimate-beneficial-owner country, 2007-2024, as a share of BEA FTE and of CES jobs (both shown; mismatch: AMNE counts year-end employees of affiliates classified by their main industry, so whole-firm employment can sit outside 3361-3363 plants; NIPA counts FTE and CES counts jobs by establishment; shares are indicative).
- **G6**: context lines: BLS LP (3361, 3363), US-inventor share of US patent grants by domain, import penetration.

## Sources / indicators
`census_trade_naics` (trade_naics.imports_consumption, exports_total), `census_asm` (shipments), `census_ecn` (shipments), `bea_underlying_gdp_by_industry` (gross_output_detail), `census_trade_hs`, `atlas_hs92` (basket_world_export_share, basket_rca), `curated_auto_history` (auto_hist.*), `bea_amne_inward`, `bea_nipa_industry_employment`, `bls_ces`, `bls_ip_via_fred`, `uspto_patentsview` (normalized counts_domain_grant_year). Events: `data/capability_space/events`.

## Caveats
- Trade is product-based (HS mapped to NAICS); shipments and gross output are establishment-based. 336111 with the BEA denominator exceeds 100% (flagged scope mismatch).
- 335910 (2022 NAICS) includes primary batteries; not continuous with 335911. BEA 335911 gross output rises from $7.9bn (2021) to $19.8bn (2022), which drives the 2022 drop.
- Suppressed AMNE cells are missing, not zero. Some UBO countries appear only in some years.
- Patents: US grants by inventor location (fractional), not ownership.
- Vertical lines: episodes marked for reference; no causal interpretation.

## What this does not show
- Import penetration is not the full measure of competitive pressure (no prices, foreign-owned domestic output, or third-market competition).
- Export share/RCA is revealed trade specialization, not capability or cost competitiveness.
- Foreign-owned employment is not foreign technology transfer.
- No causal link between any episode and any series.
