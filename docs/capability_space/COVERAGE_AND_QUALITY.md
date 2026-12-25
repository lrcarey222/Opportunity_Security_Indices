# Coverage and quality assessment

Build of 2026-12-23 (`scripts/66`): 41 registered sources (35 with observations; 3 reference tables without observations: `curated_ownership`, `curated_battery_chain_facilities` and the commuting-zone crosswalk `usda_ers_commuting_zones`; 3 documented but not acquired), 517 indicators, 16,452,726 observations, 33 events, 136 literature links. **Validation: 0 errors, 7 warnings.** The sixth is 14 negative values in `bea_fixed_assets_detail` structure and transport assets that J6 does not use; the seventh is 2 rounding-size negatives in `bea_io_summary`. Per-source counts are in `outputs/capability_space/qa/coverage_by_source.csv`, per-indicator counts in `qa/coverage.csv`, the source index in `SOURCE_INVENTORY.md`, spot checks against published figures in `VALIDATION_LOG.md`.

## Status semantics hold

Every observation carries a `status`. Zero, missing, suppressed and withheld are different values and stay different:

| Source | Reported | Suppressed / withheld | Missing | Why |
|---|---|---|---|---|
| Census CBP | 74% | 26% | 0% | Disclosure-withheld county and state cells (flag D or an employment-size range letter in 1998–2011; inferred from 0 employment and payroll with establishments > 0 in 2012–2016). After 2017 Census drops suppressed cells instead of flagging them, so post-2017 absences are not observations. |
| Census Economic Census | 56% | 0% | 44% | The API writes most withheld or unpublished cells as 0 with no flag; unflagged zeros are recorded as `not_available` (counted here as missing), since true zeros cannot be told apart. |
| Census ASM | 76% | 5% | 18% | Suppressed and not-available cells; ASM ends in 2021. |
| BEA AMNE | 73% | 27% | 0% | (D) disclosure suppression of affiliate data by country and industry. |
| ACS PUMS | 82% | 17% | 0% | Median-wage cells with fewer than 30 unweighted wage earners are marked suppressed, not zero; employment counts in small cells stay reported with a `caution` flag. |
| OEWS | 74% | 0% | 26% | Estimates not released for small cells. |
| EPA Trends | 89% | 0% | 11% | Report table cells published as "-" or blank (e.g. series not tracked in early model years); recorded as `not_available`. |
| NCSES BERD | 92.5% | 5.3% | 2.2% | D (withheld to avoid disclosure), '*' (positive but below half the table unit) and published ranges are suppressed or withheld with value NA; NA cells are `not_available`; flag i is `estimated_by_source`. Nothing is imputed. |
| Census ACES robotics | 87.1% | 12.9% | 0% | D is withheld; X, S and Z are suppressed with value NA (Z is positive but rounds to zero). |
| USGS MCS | 98.5% | 1.5% | 0% | US lithium mine production is withheld (W), and the world total excludes it. 2025 values are USGS estimates. |
| IEA critical minerals | 100% | 0% | 0% | The 2025 base-year column does not say whether it is actual production or an estimate, so every 2025 row is quality `caution`. Projections are separate indicators. |

## The seven validation warnings

1. **Weakly supported assignments** (24, of which 8 are in the battery supply-chain extension and 2 in the grid pilot; listed in `qa/validation_report.csv`): curated requirements whose basis and confidence are both low. Flagged for researcher review (backlog #3); not errors.
2.–5. **Negative values in value/count units** in BEA fixed assets (3), GDP by industry (41), NIPA industry employment (320) and underlying GDP by industry (42). All checked and genuine: employment and compensation of the NIPA "rest of the world" line (all 320), BEA's "not allocated by industry" residual in the chained-dollar real gross output and intermediate inputs tables (all 41 and 42), and investment in transit and ground passenger transportation in 1947 and 1958 (the 3 fixed-assets values). The check is kept because a negative employment count elsewhere would be a bug.
6. **Negative values in BEA detailed Fixed Assets** (14: 7 cells in current and 7 in fixed-cost dollars): net investment of water transportation (4830) in transportation equipment ET40 in the 1980s, transit (4850) in structures in the 1940s-1950s, and depository credit intermediation (5221) in transportation equipment ET12 and ET50 in the 2000s. Net sales of used assets can make a published cell negative. None is in motor vehicles (336M) or in the production-equipment asset types J6 uses.
7. **Negative values in the summary I-O tables** (2): domestic total requirements of industry 335 for commodity `Other`, 2007 and 2012, both -0.0000001 as published. Rounding residuals.

## Discontinuities

`qa/discontinuities_summary.csv` lists year-on-year jumps larger than ×3 in country and world series, by source and indicator (413,627 jumps in the 2026-12-23 build; the full list is `qa/discontinuities.csv.gz`, git-ignored). They are concentrated where they are expected: Atlas country × product exports (46%), patents in thin country × subclass cells (42%) and Census trade cells by partner (7%); BEA's detailed industry-by-asset Fixed Assets add 2%. Almost all patent jumps (99.6%) and over half of Atlas jumps (55%) start from a base below 100. Classification changes are not discontinuities to fix: they are kept as separate editions (SIC vs NAICS employment, NAICS 2017 vs 2022 battery codes, ACS occupation-code windows, HS versions) and never spliced.

## Known coverage limits

| Limit | Effect | Backlog |
|---|---|---|
| NBER-CES not acquired | No 6-digit TFP or capital before BLS coverage (1987) | #1 |
| OEWS latest year only | Occupational profile is a snapshot; ACS gives the history in coarser codes | #2 |
| Capability mappings AI-drafted | B and I inherit draft status | #3 |
| Literature links at family level | I is mostly inherited evidence. Draft capability-level tags (41 specific of 242 pairs, AI-checked) narrow 97 cells | #4 |
| CBP county disclosure withholding (co-location uses 2012–2016; from 2018 suppressed cells are dropped) | County co-location thin (only 29 county-years with positive 3361 employment in 2012–2016) | #6 |
| ASM ends 2021 | No 6-digit annual shipments after 2021 | #7 |
| Detail I-O for 2007/2012/2017 only | Detail network analysis is a 2017 snapshot | #8 |
| AMNE from 2007, majority-owned only | Foreign-owned employment series starts in 2007 | #9 |
| BEA fixed assets combine 3361–3363 | Capital intensity cannot separate vehicles and parts | n/a |
| USPTO grants only | Home bias in inventor-country shares; filing years after about 2021 truncated by grant lags | #11 |
| Curated tables | Hand-compiled from public sources, `cite_only`; plant capacities not verified against filings. The 82 Ward's-derived rows (Atsumi 2017: US sales and import share 1974-84, Japanese exports, VER limits, transplant output) are git-ignored in `data/capability_space/curated/restricted/`. On a clone without them, `curated_auto_history` has 29 rows and G4 is skipped | #12 |

## International comparability

Three sources are used across countries.
- Atlas HS92 trade and USPTO patents are internally consistent across countries but measure exports and US patenting, not production or capability.
- OECD STAN (15 OECD members) adds industry value added, employment, compensation and investment. It is in national currency with no PPPs, so the module compares only within-country ratios and volume growth. STAN does not publish C29 volumes for Korea or Japan or GFCF by activity for Korea, and about a third of its kept values are OECD estimates (`X_extensibility/stan_ratio_coverage.csv`).

China and India are in none of the industry-accounts sources. National statistics for any second country need their own adapter with the classification kept (`EXTENDING.md`).
