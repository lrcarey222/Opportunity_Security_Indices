# Yards & Fences publication charts: implementation plan and shared rules

Spec: the NEIS request "Claude Code Prompt: Yards & Fences Publication Charts" (2026-12-09). This file is the shared
brief every figure script follows. Worktree: `~/osi-worktrees/yfcharts`, branch `feat/yards-fences-charts` off
origin/main f300635d. Project folder: `charts/yards_fences/`.

## Data vintage (pinned 2026-12-09)

| Layer | Where (config.yml key) | Vintage |
|---|---|---|
| Strategic position / posture / choice / yard / fence, all countries x 11 techs x 6 stages | `posture_outputs/strategic_position_tbl.rds` | canonical posture run = supply-depth rebuild merged to main c1bbb369 (PR #385, 2026-12-05): 2024 trade, 64-economy trusted network, GCIM battery remap |
| Layer (component) postures | `posture_outputs/strategic_posture_layers_tbl.rds` | same run |
| AIB disruption scenarios used by the posture (2024 trade, 64 scope) | `posture_outputs/aib/` (allied_trade_stress_test.csv, aib_diversification.csv, ...) | same run |
| AIB run behind the published Explorer (current trade, 64 scope) | `aib_current/` | Nov 2026 |
| Component-level Y&F assessments (paper placements, attributes) | `repo/data/reference/yards_fences_assessments.csv`, `repo/docs/yf_node_attributes.md`, `repo/diagnostics/strategic_position/yf_paper_reproduction.csv` | main f300635d |
| Tariff audit (TRI by tech x stage x supplier group, verdicts) | `repo/outputs/trade_fence_explainer/data/05_yards_fences_audit.csv` (+ the explainer's other CSVs under `tri_explainer/data/`) | Aug 2026 observed tariffs + Dec 4 2026 snapshot columns (`*_dec4`); posture as of the explainer build (Nov 2026) |
| TRI cells / goods | `tri_outputs/us_trade_restrictiveness_{cells,goods}.rds` | scripts/28, Aug 2026 |
| Processed theme tables (geo alignment, minerals, market shares, LCOE, FDI, ...) | `processed/` | canonical run |
| Raw data (Atlas, Comtrade, IEA, GCIM, ...) | `raw/` | stages worktree |

Never read the 119 MB `strategic_position_tbl.csv`; the `.rds` loads fine. Read inputs only through `yf_in()` /
`yf_rds()` / `yf_csv()` so the vintage register (`data/inputs_used/<fig>.csv`) is complete. Never write into any input
root: outputs go only under `charts/yards_fences/`.

## Code layout (AGENTS.md: functions in R/ are pure, IO only in scripts/, no hard-coded paths, no secrets)

- `R/yf_style.R` shared palette + theme (do not edit from a figure script; ask in notes if something is missing).
  Yards: `YF_YARD[c("small","medium","large","mixed","none")]`, labels `YF_YARD_LABEL`, shapes `YF_YARD_SHAPE`.
  Supplier groups: `YF_GROUP[c("USA","trusted","CHN","coercive","nonaligned","all")]`. Ink: `YF_INK`, roles `YF_COL`,
  sequential `YF_SEQ`, diverging `YF_DIV`, theme `yf_theme(family = FAM)`, text size helper `yf_pt()`.
- `R/figNN_<name>.R` pure data-prep and ggplot builders for figure NN (no file IO).
- `scripts/NN_<name>.R` the figure's entry point: `source(.../scripts/lib_render.R)`, `yf_figure("figNN")`, read inputs,
  call R/ builders, `yf_render()` each chart (both grounds), write `notes/figNN.md`.
- Run one script: `YF_SKIP_PDF=1 <Rscript> charts/yards_fences/scripts/NN_<name>.R` from the worktree root while iterating,
  then once without `YF_SKIP_PDF` for the final PDFs. Rscript: `C:\Users\LCarey\AppData\Local\Programs\R\R-4.4.1\bin\Rscript.exe`.
  Package loading takes ~40 s on this machine.
- Chart ids: `figNN<variant>_<slug>`, e.g. `fig04a_value_vs_position`, `fig04b_value_vs_position_curated`.

## Visual rules (NEIS blue and white)

Every chart is rendered on the white ground and the NEIS navy ground by `yf_render()` (Roboto, NEIS card: orange top
bar, logo, rule, headline, subtitle, chart, hairline, notes, source). 6.5 in wide = report text width; only appendix
exhibits may use `width = 9`. Body text >= 7 pt at 6.5 in (labels `size = yf_pt(7)` minimum). Direct labels over
legends; minimal gridlines; headlines state the finding (and must be supported by the plotted data); subtitles say what
is measured, units and the vintage. Unknown/missing is drawn as missing (grey hollow / "n/a" / hatched), never as zero.
Redundant encoding (shape or label) wherever yard colour carries meaning. Never equate non-aligned with coercive.

## Notes file per figure (`notes/figNN.md`), consumed by the gallery and docs

Sections: `## Charts` (id, version A/B, headline, caption, source note), `## Finding` (key empirical finding; why it
matters; reinforces / qualifies / challenges the framework; strongest example), `## Method` (inputs + vintage, exact
definitions, filters, thresholds, any new calculation), `## Caveats`, `## Discrepancies` (paper vs OSI/Explorer, recorded
not resolved), `## QC` (each numeric label checked against the source table: how), `## Status` (one of
Publication-ready / Requires targeted validation / Exploratory or follow-up research) and `## Placement`.

## Figure assignments

1 three yards (concept, A + B) | 2 concentration vs vulnerability | 3 cooperation vs new capacity (AIB) |
4 strategic industrial value vs competitive position (+ SIV decomposition) | 5 one technology, multiple yards (A + B) |
6 trusted-partner tariff exposure (A + B) | 7 strategy vs tariff alignment heatmaps (publication, appendix, compact) |
8 affordability sensitivity (exploratory) | 9 capabilities evolve (exploratory) | 10 allied capabilities (exploratory).
