# Cost evidence

Published production costs for batteries, graphite, solar and wind, read as a gap to China. Shown at `/lab/cost-evidence`, a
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
   - a different scope, such as a module assembled from Chinese cells, or a cost that leaves the plant out (Roland Berger)
   - an older edition from a publisher whose newer figure is in the table. This also covers economies the newer edition
     leaves out, when the two editions differ widely on the same product (the IEA on wind turbines)
   - suppliers' quotes more than ten years old
3. **Bands.** Under 15% is small, 15% to 50% is material, over 50% is large. Sources in neighbouring bands give a span,
   such as "material to large". Sources in different bands and more than 50 points apart are reported as disagreeing.
4. **One publisher counts once.** For each product and economy only the newer edition counts. The check in
   `ce_problems` fails if two do.
5. **No figure means "not measured".** Nothing is estimated or filled in.

## What the evidence says (28 December 2026)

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

No wind figure for the United States counts, so wind is not in this table. Wind costs above China's, where a figure counts:

| Product | European Union | Brazil | Sources |
|---|---|---|---|
| Nacelles | 78%, large | 40%, material | 1 |
| Blades | 43%, material | 8%, small | 1 |
| Towers | 26%, material | 7%, small | 1 |
| Whole turbine | 65%, large | 31%, material | 1 |

Roland Berger puts a turbine made in the EU at 14% above China without plant cost, which is shown and not counted. So are two
figures for the United States: whole turbines at 14% (IEA 2024) and towers at 13% (GLWN,
quotes from 2013). The IEA also puts a turbine made in Europe with labour-intensive parts from India at only 15% above
China, and an EU nacelle assembled from Chinese parts at about 11%.

## Known weaknesses

- **Wind turbines in Europe.** The reading rests on the IEA alone. Roland Berger's 14% is not counted, because it leaves plant
  cost out. Counting it would move Europe's whole turbine from large to sources disagree (14% to 65%). Plant cost explains
  little of the 51 points between them. Most are labour and energy. The IEA's gap holds about 37 points of labour and 13 of
  energy, most of it in making nacelle parts. Roland Berger's holds 13 of labour and less than 1 of energy, with materials
  and overhead the same in both places. A later slide (132) dates its cost to 2022 and marks it indicative. The IEA's own
  text implies about 60% for the EU, not 65%.
- **IEA 2026 wind charts.** The whole-turbine figures are added up here from three charts. The axis says USD million per
  MW, which looks like a mistake, and is read as USD per kW. The IEA's modelled cost for China is well above the Chinese turbine price it quotes, so use
  the gap and not the level. Its nacelle figures sit outside its own ranges in Figure 7.19: 78% for the EU against about
  20% to 60% for advanced economies, and 40% for Brazil against about 10% to 31% for emerging ones. In its cost breakdown of an EU turbine (Figure 7.26) blades are 16%, and in Figure 7.25
  they come to 10%.
- **IEA 2024 wind rows.** The IEA put EU turbines at 14% above China in 2024, and the bars in its 2026 edition add up to
  65%. Its 2024 figures for the United States, Korea, India and Southeast Asia (2% to 14%) have no newer version, so they
  are shown and not counted.
- **Roland Berger on solar and batteries.** The same slides put EU solar modules 34% and EU nickel-based battery cells 45% above
  China for 2022 (slides 67 and 119). Both leave plant cost out, unlike every counted source for these products, so they are
  shown and not counted. Counting the solar one would move Europe's whole module from large (57% to 110%) to sources disagree
  (34% to 110%). Much of that distance may be the year. The IEA's own 2022 chart put Europe about 36% above China with plant
  cost in, and its figure for 2024 is 110%. That chart (Special Report on Solar PV Global Supply Chains, 2022, p. 87, bars
  measured) gives every country the same material cost, so part of the change may be method. It is marked all rights
  reserved, so it is cited and its figures are not in the table. In the 2024 figure plant cost is 18 of the 110 points and
  plant size 19, some of which may also be plant cost. The battery gap falls inside the counted range for Europe (33% to 52%).
  The slide prints 46% for the cells and Agora's report 49%; the table divides the slide's own two figures. The LFP cell is
  scaled from the nickel one. IEA, IRENA, NREL and Fraunhofer ISE reports are among the study's sources.
- **IEA 2024 rows.** The values are in `data/raw/Relative_Costs_IEA.csv` and were plotted in Figure 1.28 (p. 75) of Energy
  Technology Perspectives 2024, which is CC BY 4.0. The figure's note says solar and battery costs cover only the last
  step, with parts bought from China. No row from it is counted. Battery cells in India and Southeast Asia therefore
  read as not measured. The IEA's 2026 edition gives about 18% to 58% for emerging economies as a group.
- **IEA 2026 bars.** Nineteen values are measured from the bars of Figures 7.22 (p. 332), 7.25 (p. 336), 7.26 (p. 337) and
  7.28 (p. 340), which print no numbers. A test checks them against the report's text where it gives a figure. The text
  has none for wind blades, towers or Brazil's nacelle. The EU nacelle and blades also match Figure 7.20 (p. 329), and
  Brazil's three parts add up to the 30% in the text. The EU tower has no check of its own.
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
  magnets, uranium conversion and enrichment, wind in the United States and Asia, and any product in Japan.

## Not built yet

- The Sector page version, after expert review round 1 closes. Adding cost to the Sector, Country or Allied Industrial
  Base data changes the review release id.
- A model that estimates costs where no one has published them. One was built and tested on 27 and 28 December 2026 and is not
  good enough to use yet (`docs/cost-model.md`).
- A yearly bill for each product, which needs an agreed volume.
