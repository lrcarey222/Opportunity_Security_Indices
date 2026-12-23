# Coverage and quality assessment

Build of 2026-12-18 (`scripts/66`): 30 registered sources (26 with observations, 1 curated table source without observations (`curated_ownership`), 3 documented but not acquired), 453 indicators, 13,246,514 observations, 17 events, 117 literature links. **Validation: 0 errors, 5 warnings.** Per-source counts are in `outputs/capability_space/qa/coverage_by_source.csv`, per-indicator counts in `qa/coverage.csv`, the source index in `SOURCE_INVENTORY.md`, spot checks against published figures in `VALIDATION_LOG.md`.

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

## The five validation warnings

1. **Weakly supported assignments** (`ACT-01__CAP-SCI-004`, `ACT-10__CAP-DES-005-stationary`, `ACT-19__CAP-SCL-003`): curated requirements whose basis and confidence are both low. Flagged for researcher review (backlog #3); not errors.
2.–5. **Negative values in value/count units** in BEA fixed assets (3), GDP by industry (41), NIPA industry employment (320) and underlying GDP by industry (42). All checked and genuine: employment and compensation of the NIPA "rest of the world" line (all 320), BEA's "not allocated by industry" residual in the chained-dollar real gross output and intermediate inputs tables (all 41 and 42), and investment in transit and ground passenger transportation in 1947 and 1958 (the 3 fixed-assets values). The check is kept because a negative employment count elsewhere would be a bug.

## Discontinuities

`qa/discontinuities_summary.csv` lists year-on-year jumps larger than ×3, by source and indicator (422,440 jumps; the full list is `qa/discontinuities.csv.gz`, git-ignored). They are concentrated where they are expected: patents in thin country × subclass cells (40%), detailed Census trade cells by partner (35%) and Atlas country × product exports (21%); in the patent series almost all jumps (99.6%) start from a base below 100, in the ACS industry × occupation cells about 60%. Classification changes are not discontinuities to fix: they are kept as separate editions (SIC vs NAICS employment, NAICS 2017 vs 2022 battery codes, ACS occupation-code windows, HS versions) and never spliced.

## Known coverage limits

| Limit | Effect | Backlog |
|---|---|---|
| NBER-CES not acquired | No 6-digit TFP or capital before BLS coverage (1987) | #1 |
| OEWS latest year only | Occupational profile is a snapshot; ACS gives the history in coarser codes | #2 |
| Capability mappings AI-drafted | B and I inherit draft status | #3 |
| Literature links at family level | I is mostly inherited evidence | #4 |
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
