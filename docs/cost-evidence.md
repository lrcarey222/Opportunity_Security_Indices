# Cost evidence

Published production costs for batteries, graphite and solar, read as a gap to China. Shown at `/lab/cost-evidence`, a
test page that nothing links to. **No score, strategic choice or partner ranking reads this data.**

## Files

| File | What it is |
|---|---|
| `data/reference/cost_evidence/cost_evidence.csv` | The table. One row per published figure, kept by hand. |
| `data/reference/cost_evidence/irena_solar_recalculated.csv` | IRENA's solar model solved for six countries (script 01). |
| `config/cost_evidence.yml` | Products, economies, sources, licences and the reading rules. |
| `R/cost_evidence/cost_evidence.R` | Checks the table, computes gaps and readings. No file access. |
| `scripts/cost_evidence/01_recalculate_irena_solar.py` | Solves IRENA's workbook for each country. Needs the workbook, which is not committed. |
| `scripts/cost_evidence/02_export_cost_evidence.R` | Writes `dashboard/public/data/cost-evidence/cost-evidence.json`. |
| `dashboard/src/costLab/` | The page. |

After changing the table or the config, run script 02 and `tests/testthat/test-cost-evidence.R`. The test fails if the
page's file no longer matches the table.

## Rules

1. **A gap is computed within one source.** Each figure is divided by that source's own figure for China. Figures from
   two sources are never divided by each other.
2. **Only like for like counts.** A range uses figures that compare cost with cost, before tax credits. These rows are
   shown and not counted, and the page says why:
   - after tax credits, or after assumed improvements
   - cost against a Chinese selling price, or against a Chinese cost that was fitted to a selling price
   - location effect only
   - a different scope, such as a module assembled from Chinese cells
   - an older edition from a publisher whose newer figure is in the table
3. **Bands.** Under 15% is small, 15% to 50% is material, over 50% is large. Sources in neighbouring bands give a span,
   such as "material to large". Sources in different bands and more than 50 points apart are reported as disagreeing.
4. **One publisher counts once.** For each product and economy only the newer edition counts. The check in
   `ce_problems` fails if two do.
5. **No figure means "not measured".** Nothing is estimated or filled in.

## What the evidence says (24 December 2026)

United States cost above China's:

| Product | Range | Reading | Sources |
|---|---|---|---|
| Battery cells | 16% to 49% | Material | 2 |
| Cathode material | 8% | Small | 1 |
| Cathode precursor | 4% | Small | 1 |
| Anode graphite, synthetic | 128% | Large | 1 |
| Anode graphite, natural | 133% | Large | 1 |
| Polysilicon | 15% to 140% | Sources disagree | 3 |
| Wafers | 64% to 181% | Large | 2 |
| Solar cells | 64% to 164% | Large | 2 |
| Module assembly | 29% to 141% | Sources disagree | 2 |
| Whole solar module | 45% to 88% | Material to large | 3 |

## Known weaknesses

- **IEA 2024 rows.** The values are in `data/raw/Relative_Costs_IEA.csv` and were plotted in Figure 1.28 (p. 75) of Energy
  Technology Perspectives 2024, which is CC BY 4.0. The figure's note says solar and battery costs cover only the last
  step, with parts bought from China. No row from it is counted. Battery cells in India and Southeast Asia therefore
  read as not measured. The IEA's 2026 edition gives about 18% to 58% for emerging economies as a group.
- **IEA 2026 bars.** Nine values are measured from the bars of Figures 7.22 (p. 332) and 7.28 (p. 340), which print no
  numbers. A test checks them against the report's text.
- **TU Munich.** Its cost for China is fitted to a reported cell price of about 60 USD/kWh, so its gaps (47% for the
  United States, 52% for Germany) are shown and not counted. The IEA puts China's cost at about 67.
- **NLR.** Every chart is marked preliminary and labelled in whole dollars. United States figures for wafers, cells and
  modules include tariffs on Chinese equipment or materials.
- **NLR, Fraunhofer ISE and IRENA overlap.** NLR's slides credit a joint model with Fraunhofer ISE, and IRENA takes
  several inputs from NLR. Three names are not three independent estimates.
- **Stanford battery model.** It prices labour at minimum wage. Cathode and precursor plant costs outside the United
  States are scaled from US plants, using cost ratios for cell plants. The small cathode and precursor gaps rest on this
  one study.
- **NLR after tax credits.** NLR assumes 35% of the credit reaches the buyer. A full pass-through would narrow the gap
  further.
- **China's capacity share.** The IEA's groups are often wider than the product (all anode material, or polysilicon and
  wafers together). `covers` in the config says which, and the page prints it. No source gives whole-chain capacity.
- **Not measured.** Lithium chemicals, LFP cells and cathode, nickel, cobalt and manganese refining, transformers,
  magnets, uranium conversion and enrichment, and any product in Japan.

## Not built yet

- The Sector page version, after expert review round 1 closes. Adding cost to the Sector, Country or Allied Industrial
  Base data changes the review release id.
- A model that estimates costs where no one has published them. One was built and tested on 27 December 2026 and is not good
  enough to use yet (`docs/cost-model.md`).
- A yearly bill for each product, which needs an agreed volume.
