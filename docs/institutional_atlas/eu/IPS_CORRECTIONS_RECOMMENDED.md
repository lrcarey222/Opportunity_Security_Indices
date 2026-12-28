# Recommended corrections to the EU-level IPS records (partly applied)

Generated from `outputs/institutional_atlas/eu/tables/v02_ips_comparison.csv` and the research notes in
`data/institutional_atlas/eu/review_queue/batch_notes/`. No EU set of Industrial Policy Strength (IPS) records exists: the
EU-level records sit inside the German, French and Italian sets. Most are the same in all three; five differ, mainly
EU-INNOVATION-FUND, EU-IPCEI and EU-EIB-CLEAN-ENERGY, which list projects in each country. The clear errors were corrected
on 23 December 2026 (`docs/industrial_policy_strength_eu_corrections.md`), and the aluminium foil and manganese dioxide
tags on Batteries Refining on 27 and 28 December 2026 (`docs/industrial_policy_strength_us_battery_correction.md`). The
tables below show the state before all of these. The
IPS scoring method and the EU subsidy ledger are unchanged. These are leads found by AI agents and not verified by a
researcher.

Verdicts: unsupported = no independent evidence found for the mapped cell; reclassified = supported on a different
basis or stage; too_broad = the mapping covers more than the evidence supports; outdated = true earlier but overtaken;
not_reviewed = no document on the cell was opened.

## Record-level points

- **EU-ADCVD-SOLAR-GLASS**: both duties on solar glass from China were repealed from 22 October 2026, because EU production
  had stopped.
- **EU-HYBRID-SAFEGUARD**: recorded as a duty. It is a provisional import quota for 200 days from 1 December 2026.
- **Seamless pipes**: the anti-dumping duty covers Russia and China. Ukraine is not covered.
- **Grain-oriented electrical steel**: a provisional safeguard runs for 155 days from 25 September 2026. The anti-dumping duty
  is not collected in that time.
- **EU-HYDROGEN-BANK**: the limit on electrolyser stacks from China was not confirmed in the documents read.
- **Reach**: for carbon border levy, renewable energy, car emission and methane rules, some cells are recorded as indirect.
  In law these rules bind the companies concerned directly.

## Stage choice to settle

- Battery cell plants and solar cell and module plants: the IPS records use Assembly, the Atlas has Components. This choice
  explains most of the "too broad" verdicts below.

## Cell-level verdicts needing review (18 of 103 mapped cells)

| IPS record | Tech | Stage | Verdict | Atlas basis | Review note |
|---|---|---|---|---|---|
| EU-ADCVD-ALUMINIUM-FOIL | Batteries | Refining | too_broad | formal_eligibility | Foil is a finished cell component here, not a refined material. The Components stage is supported. |
| EU-ADCVD-EMD | Batteries | Refining | reclassified | indirect_enabling | The product is an input to single-use consumer batteries. Heat-treated material is excluded. |
| EU-ADCVD-SILICON | Solar | Refining | reclassified | indirect_enabling | The duty covers silicon below 99.99% purity. The regulation names aluminium and semiconductors, not solar, and polysilicon is outside the scope. |
| EU-ADCVD-SOLAR-GLASS | Solar | Components | outdated | explicit_targeting | Both duties were repealed from 22 October 2026 because EU production of solar glass had stopped. |
| EU-BATTERY-BOOSTER | Batteries | Assembly | too_broad | explicit_targeting | The project must make cells, which are Components. Module making is allowed only as an addition, and assembly alone is excluded. |
| EU-EIB-CLEAN-ENERGY | Batteries | Assembly | too_broad | observed_use | The battery loan found is for a cell plant, which the Atlas counts as Components. |
| EU-EIB-CLEAN-ENERGY | Electric Grid | Assembly | too_broad | observed_use | The guarantee found covers makers of cables, transformers and other equipment, counted mainly as Components. |
| EU-EIB-CLEAN-ENERGY | Electric Vehicles | Assembly | not_reviewed | potential_applicability | No Bank document on a loan for this stage was opened. The cell is left open. |
| EU-EIB-CLEAN-ENERGY | Electric Vehicles | Components | not_reviewed | potential_applicability | No Bank document on a loan for this stage was opened. The cell is left open. |
| EU-EIB-CLEAN-ENERGY | Solar | Assembly | too_broad | observed_use | The 3Sun plant makes cells and modules, which the Atlas counts as Components. |
| EU-EIB-CLEAN-ENERGY | Solar | Refining | unsupported | potential_applicability | The Wacker loan of EUR 150 million is for polysilicon of semiconductor grade, not for solar. |
| EU-ETS | Gas | Recovery | unsupported | potential_applicability | No rule on recovering gas or methane was found. The nearest rule frees captured and permanently stored CO2 from the surrender duty. |
| EU-HYDROGEN-BANK | Green Hydrogen | Assembly | reclassified | indirect_enabling | The auctions pay for hydrogen produced. They only create demand for electrolysers and do not fund plants that make them. |
| EU-INNOVATION-FUND | Batteries | Assembly | too_broad | observed_use | The battery grants found are for cell plants, which the Atlas counts as Components. The named Leclanché award was not checked. |
| EU-INNOVATION-FUND | Batteries | Extraction | reclassified | observed_use | The Imerys project described in the list is a lithium refinery, not the mine, so it supports Refining. A different project, geothermal lithium in Alsace, supports Extraction from October 2026. |
| EU-INNOVATION-FUND | Solar | Assembly | too_broad | observed_use | Cell and module plants are counted as Components. A project at Hambach was selected in 2026 for Holosolis; the older REC Solar award was not checked. |
| EU-NZIA-RESILIENCE-CRITERIA | Wind | Assembly | too_broad | formal_eligibility | Whole turbines are far below the threshold. The test is met for permanent magnets, which are Components. |
| EU-SOLAR-RULES-OF-ORIGIN | Solar | Assembly | too_broad | explicit_targeting | Cells and modules both fall under Components here. No rule on complete solar systems was found. |
