# Yards & Fences publication charts

Publication exhibits for the NEIS Center's *Yards & Fences* report. The charts are built on the OSI strategic
position engine, the Allied Industrial Base (AIB) model and the US tariff restrictiveness audit. Each is rendered in
the NEIS card style on white and on NEIS navy.

- Request: `SPEC.md`. Shared rules and data vintage: `PLAN.md`.
- Findings and recommended package: **`findings.md`**.
- Contact sheet: **`gallery.html`** (open from this folder; toggle the navy ground).
- Captions: `captions.md`. Methods: `methodology.md`. Checks: `qc_report.md`.
- One row per chart: `chart_manifest.csv`.

## Regenerate

```
Rscript charts/yards_fences/run_all.R              # all figures + gallery and docs
Rscript charts/yards_fences/run_all.R --skip-pdf   # faster, no PDFs
Rscript charts/yards_fences/run_all.R --only 03,06 # selected figures
Rscript charts/yards_fences/run_all.R --docs-only  # gallery, manifest, captions, methodology, QC report
Rscript charts/yards_fences/scripts/89_reprint_missing_pdfs.R   # PDFs that timed out (Edge headless)
```

- **Input locations.** Inputs are read from the folders in `config.yml`; override any of them with a `YF_<KEY>`
  environment variable. Every file a figure reads is logged with its size, timestamp and md5 in
  `data/inputs_used/figNN.csv`.
- **Vintage.** The pinned vintage is the canonical posture run of 2026-12-05 (main c1bbb369). That run lives in a
  local worktree (`~/osi-worktrees/rebuild`). A fresh checkout can redraw the charts only after pointing `config.yml`
  at an equivalent run.
- **PDFs.** PDFs are printed by headless Microsoft Edge from the SVG, with Roboto embedded. If Edge is missing, the
  PDF step is skipped.

## Layout

| Path | Contents |
|---|---|
| `R/yf_style.R` | Palette (three yards, supplier groups, NEIS ink), theme, labels. Pure. |
| `R/figNN_*.R` | Data preparation and chart builders per figure. Pure. |
| `scripts/lib_render.R` | Input register (`yf_in`), fonts, NEIS card renderer (`yf_render`), PDF printing. |
| `scripts/NN_*.R` | One entry point per figure (Figures 6 and 7 share `lib_fig67.R`). |
| `scripts/89_*.R`, `scripts/90_*.R` | PDF reprint; gallery, manifest and compiled docs. |
| `figures/png`, `svg`, `pdf` | `<id>.*` on the white ground and `<id>_blue.*` on the navy ground. PNGs are 300 dpi at 6.5 in (appendix exhibits 9 in). |
| `figures/data/<id>.csv` | The exact plotted data. |
| `figures/meta/<id>.json` | Headline, caption, finding, caveats, vintage, status. |
| `notes/figNN.md` | Per-figure charts, finding, method, caveats, discrepancies, QC, status, placement. |

## Palette

- **Small yard (security):** NEIS orange.
- **Medium yard (competitiveness):** NEIS deep blue.
- **Large yard (deployment):** NEIS light teal.
- **Not assessed:** grey, hatched.

Wherever a yard carries meaning, colour is paired with a shape or a direct label. The supplier groups follow OSI
classifications: United States, trusted partners (the 64-economy trusted network), China, other potentially coercive
suppliers and non-aligned suppliers. Non-aligned suppliers are never merged with coercive ones.
