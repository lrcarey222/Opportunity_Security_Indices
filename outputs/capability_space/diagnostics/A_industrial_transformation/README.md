# A. US automotive industrial transformation

Built by `scripts/capability_space/diag_industry.R` (pure helpers `R/capability_space/cs_diag_industry.R`). Descriptive only.

## What is shown
- **A1** (`A1_index_base1997.png`, `A1_index_base2017.png`, `A1_indexed_series.csv`): employment, hours, real output, labor productivity (LP), TFP for 3361 vehicles, 3362 bodies/trailers, 3363 parts vs manufacturing. `A1b_*.csv`: same for comparators 3364, 3353, 3344 and 5-digit 33631/33632/33635/33621.
- **A2** (`A2_decomposition*.{csv,png}`, `A2b_*.csv`): log output change = log LP change + log hours change, by period 1987-2000, 2000-2007, 2007-2019, 2019-latest; residuals reported.
- **A3** (`A3_lp_vs_tfp.png`, `A3_lp_tfp_capital.csv`, `A3_lp_vs_tfp_by_period.csv`): LP vs TFP vs capital productivity and capital input per hour. `A3b_capital_intensity.png`, `A3_capital_intensity.csv`, `A3_fixed_assets_series.csv`: BEA real net stock per FTE and per hour (derived).
- **A4**: G.17 assemblies (autos, light trucks, heavy/medium trucks; million units, SAAR annual mean) since 1967, and capacity utilization.
- **A5**: BEA NIPA FTE employment by edition (SIC pre-1972, SIC 1972, SIC 1987, NAICS) as separate segments; overlaps in `A5_edition_overlaps.csv`; CES jobs for reference.
- **A6**: BEA real value added vs real gross output (3361MV, 31G; underlying 336111/336112/33612/3362BP).

## Sources / indicators
`bls_ip_via_fred` (bls_ip.employment, .hours, .real_output_index, .labor_productivity, .tfp, .capital_productivity, .capital_input_index); `bls_ces` (all/production employees, weekly hours); `frb_g17_via_fred` (ip_index_sa, capacity_utilization, assemblies_*); `bea_nipa_industry_employment` (fte_employees_*); `bea_fixed_assets` (net_stock_qi_all, investment_*); `bea_gdp_by_industry`, `bea_underlying_gdp_by_industry`. Every row carries its indicator_id.

## Method and caveats
- Manufacturing has no BLS IP series here: output = FRB IP 31-33, hours = CES production workers x weekly hours x 52 (from 1990), LP derived. Not level-comparable with BLS industry LP; no manufacturing TFP.
- BLS TFP ends 2023; the LP-vs-TFP period table therefore ends 2023, while A2 ends 2025.
- Fixed assets are only available for combined 3361-3363, so capital intensity cannot separate vehicles from parts.
- SIC 1987 vs NAICS FTE in 1998-2000 differ by ~28% (NAICS 3361-3363 is broader); never splice.
- Monthly series are calendar-year means; partial years flagged (`complete_year`).
- Episodes in `A_events_marked.csv` are for reference only.

## What this does not show
- Causes of any divergence: the decomposition is an accounting identity, not attribution.
- Capability: employment and hours are inputs, not know-how.
- LP growth is not efficiency growth; LP minus TFP mostly reflects capital and intermediate-input deepening (including outsourcing to parts suppliers).
- Quality change in vehicles beyond what BLS deflators capture, or ownership of plants (see G5).
