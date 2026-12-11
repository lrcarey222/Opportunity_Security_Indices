# 2026 Year in Review: chart package

Charts, data and analysis for the NEIS Center Substack **"Five Moments That Defined Energy Industrial Strategy in 2026 —
And Five Tests for 2027"**. Five chart families, each with a primary chart and every defensible alternative, drawn as
NEIS cards on the white and the navy ("blue") ground.

| Family | Question | Folder |
|---|---|---|
| 1 Hormuz | Did the 2026 energy security shock accelerate electrification? | `figures/01_hormuz` |
| 2 AI | Are the financial, investment and electricity foundations of AI growing together? | `figures/02_ai` |
| 3 Abundance | Who is building abundant, affordable electricity systems? | `figures/03_abundance` |
| 4 Trade | What industrial cooperation architecture is emerging, and is it delivering? | `figures/04_trade` |
| 5 Industrial policy | How do policy strength, spending and capabilities line up? | `figures/05_industrial_policy` |

## Start here

- `index.html` — the gallery (toggle white / navy ground; tabs switch between variants of a chart).
- `findings.md` — research memo: executive summary, strongest findings, hypothesis challenges, questions for 2027.
- `chart_catalog.md` — one editorial entry per chart, with the recommended chart per family.
- `methodology.md` — sources, transformations, definitions, sensitivity analyses and limitations.
- `data/sources.csv` — machine-readable source register (merged from `data/sources_<family>.csv`).

## Layout

```text
R/                 pure functions (no IO): yir_style.R (shared palette/theme) + <family>_*.R builders
scripts/           IO: lib_render.R (shared renderer), 1x_..5x_ family scripts, 90_build_gallery.R, run_all.R
data/raw/<family>  cached downloads and hand-entered tables (data/raw/<family>/manual/*.csv, one source URL per row)
data/processed/<family>  processed analysis tables
figures/<family>/{white,blue}/<id>.png|svg (+ .pdf on white)   figures/<family>/data/<id>.csv   figures/<family>/meta/<id>.json
notes/<family>.md  each family's working notes (compiled into findings / catalogue / methodology)
tests/             testthat checks for the pure functions and data validations
fonts/             Roboto (Apache 2.0), used by the cards
```

## Rebuild

R 4.4 with ggplot2, ragg, svglite, systemfonts, gridExtra, ggrepel, igraph, jsonlite, readxl, curl. From the repo root:

```powershell
Rscript charts/2026_year_in_review/scripts/run_all.R
```

- `--charts-only` redraws from cached/processed data (fast; use just before publication after editing text).
- `--refresh` re-downloads every source (sets `YIR_REFRESH=1`); `--families 1,3` limits the run.
- Each family's own run order is listed at the end of its `notes/<family>.md`.
- PDFs are printed from the SVG by headless Microsoft Edge with Roboto embedded (`YIR_EDGE` overrides the path); if Edge
  is missing the PDFs are skipped.
- API keys (Census, BEA, Comtrade) are read from the `.Renviron` named by `OPSI_RENVIRON`; none are stored here.
- Cached downloads in `data/raw` are not committed (only the hand-entered `data/raw/*/manual/` tables are); a fresh
  checkout refetches them. Family 4 needs `OPSI_AGR_BACKUP` (the agreements layer's DESTA file) on a fresh run, and
  family 5 copies its inputs from sibling worktrees (`POL_IPS_DIR`, `POL_SUBSIDY_DIR`, `POL_FEDSPEND_DIR`,
  `POL_STAGES_DIR`), so without them only `--charts-only` works for that family.

For the 2027 retrospective: rerun with `--refresh`, then update the event dates and narrative text in the family scripts.

## Style

`R/yir_style.R` holds the shared palette (`yir_palette(ground)`), country colours (`YIR_COUNTRY`, the same in every
family), theme and the visual grammar: observed solid / forecast dashed; announced hollow / realized filled; proposed
hollow / enacted solid; missing grey and never drawn as zero; partial 2026 labelled. The card frame is the NEIS card
from `R/chart_of_day/cod_card.R` (orange top bar, NEIS logo, Roboto Medium headline, source footer).
