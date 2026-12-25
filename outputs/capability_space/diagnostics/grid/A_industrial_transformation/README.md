# A. Industrial transformation of grid-related manufacturing (pilot 2)

Built by `Rscript scripts/capability_space/diag_industry.R --technology=grid`. Codes, labels and captions are in `config/capability_space/technologies/grid/industry.yml`. Same methods as the auto pilot (`../../A_industrial_transformation/README.md`). Descriptive only.

**Coverage: read this first.** No productivity, hours or capital series isolates grid equipment.
- 3353 also holds motors and generators (335312) and industrial controls (335314). 3359 also holds batteries, building and fibre-optic wire, wiring devices and carbon products. 335 adds lighting and appliances.
- BLS productivity stops at 4 digits (33531 is identical to 3353). Capital stock, FTE employment and real value added stop at 335.
- Only A6 (gross output) and A7 (shipments, value added, employment) reach 6 digits.

## What is shown
- **A1** (`A1_index_base1997.png`, `A1_index_base2017.png`, `A1_indexed_series.csv`): employment, hours, real output, labor productivity (LP) and TFP for 3353, 3359, 335 and manufacturing.
- **A2** (`A2_decomposition.png`, `A2_decomposition_log_changes.csv`): log output change = log LP change + log hours change, by period.
- **A3** (`A3_lp_vs_tfp.png`, `A3_lp_vs_tfp_by_period.csv`, `A3_lp_tfp_capital.csv`): LP and TFP. **A3b** (`A3b_capital_intensity.png`, `A3_capital_intensity.csv`, `A3_fixed_assets_series.csv`): real net stock per FTE and per hour, 335 only.
- **A4**: industrial production for 3353 and 3359; capacity utilization for 335 and manufacturing only.
- **A5**: 335 FTE (BEA) and 3353 / 3359 jobs (CES). SIC-era editions are not drawn, because SIC 36 includes electronics.
- **A6**: real value added vs real gross output (335), and real gross output of 6-digit lines.
- **A7**: 6-digit shipments, value added and employment, 2002-2022 (ASM to 2021, Economic Census 2012, 2017 and 2022).

## Caveats
- Manufacturing LP is derived (FRB output index over CES production-worker hours), so it is not level-comparable with BLS industry LP.
- TFP ends in 2023; A2 ends in 2025. Compare LP with TFP only over the common period in `A3_lp_vs_tfp_by_period.csv`.
- 2026 values of monthly series cover January-October.
- A7 has gaps: there is no ASM for Economic Census years, and the ASM ended with 2021.
- Vertical lines mark policy events for reference; no causal interpretation.

## What this does not show
- Why output or productivity moved: the decomposition is an accounting identity.
- Capability, or how transformer and switchgear plants did apart from the motor, battery and wire plants in the same codes.
