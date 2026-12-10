# Figure 8: The affordability cost of protection (EXPLORATORY)

## Charts

- `fig08a_capex_sensitivity` (version A). Headline: *Priced at the world spot price, modules are about a tenth of US solar capex, so each 10% module premium would add about 1%* (rewritten at QC). Line sensitivity: change in total installed capex of a US utility-scale solar project (y) against an assumed module price premium of 0-100% (x), for three ASSUMED module shares of capex (20%, 30%, 40%, dashed) and one measured REFERENCE share (orange, 9.6-10.5%). Dotted verticals mark the IEA 2023 PV manufacturing production-cost gap vs China (US +14%, EU +41%) as context, labelled as a cost, not a price.
  Caption: Arithmetic sensitivity of US utility-scale solar capex to an assumed module price premium, for assumed module cost shares, with a reference share derived from 2024 measured prices.
  Source: NEIS Center analysis. Measured reference: BloombergNEF LCOE Data Viewer (Aug 2026) and Energy Transition Supply Chains 2025 (BNEF, PV Infolink); IEA relative production costs (2023). All other values are assumptions.
- `fig08b_capex_sensitivity_heatmap` (version B). Headline: *At the world module spot price, doubling the module price would add about a tenth to US solar capex; at higher module shares, two to four times that* (rewritten at QC). 4 x 4 grid: premium (+10/25/50/100%, assumed) x module share (10.5% reference, 20/30/40% assumed), cell = capex change. Reference row outlined in orange.
  Caption: Two-way sensitivity of US utility-scale solar capex to assumed module price premium and module share of capex.
  Source: NEIS Center analysis. Measured reference: BloombergNEF LCOE Data Viewer (Aug 2026) and Energy Transition Supply Chains 2025 (BNEF, PV Infolink). All other values are assumptions.

Use one or the other, not both (B duplicates A in tabular form; A carries the IEA context).

## Finding

- **Key finding (arithmetic, not an estimate).** The capex cost of a module price premium is the premium times the module share of capex. At 2024 open-market prices modules are only about a tenth of US utility PV capex (world c-Si spot $0.102/W against BNEF US capex $965/kW fixed-axis and $1,057/kW tracking), so a +100% module premium would add about 10-11% to capex and a +14% premium (the IEA US-vs-China production-cost gap) about 1.4-1.5%. If the true US module share is 20-40%, the same premium costs two to four times as much.
- **Why it matters.** The paper's large-yard argument rests on protection being costly for deployment. This exhibit shows the size of that cost is governed by two quantities the repository does not measure for the US: the delivered module price premium a sourcing policy creates, and the module share of US project capex. It also shows that, valued at the world spot price, the module is a small part of the bill: the other ~90% of BNEF US capex is everything else (the extract has no breakdown, and that remainder still contains whatever US module premium was paid in 2024).
- **Effect on the framework: qualifies.** It does not test the paper's claim; it bounds it. At the measured open-market reference share, even large module premia produce single-digit to low-double-digit capex increases, which is a weaker affordability case than "protection is expensive" implies for module assembly alone. But the reference share understates the US share (US delivered module prices sat well above the world spot price in 2024 under AD/CVD, Section 201 and UFLPA; not measured in the repository), and affordability also runs through deployment volumes, which this chart does not and cannot estimate. The headlines are conditioned on "priced at the world spot price" for that reason.
- **Strongest illustration.** The IEA production-cost gap (US +14% vs China, 2023) times the reference share gives about +1.4-1.5% capex; the same premium at a 40% share gives +5.7%. The assumption, not the data, drives the answer.

## Method

- Inputs (all logged with md5 in data/inputs_used/fig08.csv; measured values in data/processed/fig08_measured_inputs.csv):
  - BNEF LCOE Data Viewer, 2026-08-11 release (`raw/2026-08-11 - LCOE Data.xlsb`, flattened once to `raw_cache/bnef_lcoe/2026-08-11 - LCOE Data__Raw LCOE data.csv` by scripts/utils/bnef_lcoe.R): US Capex for PV fixed-axis and PV tracking, 2024, 2025 real US$/kW. Historical 2024 values are identical across Low/Mid/High scenarios (checked in script, then collapsed).
  - BNEF Energy Transition Supply Chains 2025 (`raw/BNEF_Energy Transition Supply Chains 2025.xlsx`, sheet Figure 17, "Solar module, onshore wind turbine and battery pack prices"): global crystalline-silicon module spot price, nominal US$/W, annual 2019-2024 (BNEF, PV Infolink).
  - IEA relative production costs (`raw/Relative_Costs_IEA.csv`, 2023, China = 100; the existing OSI "IEA relative equipment cost" input): Solar PV rows for the US (114.3) and EU (140.8), drawn as context lines only.
- Definitions: reference share = module price (US$/W) x 1000 / capex (US$/kW); capex change = module share x module premium. The premium is applied to modules only; balance of system, soft costs, financing and tax credits are held unchanged.
- Assumptions (labelled as such on the charts): module shares 20/30/40%; premia 0-100% (8a) and 10/25/50/100% (8b).
- Three stylised scenarios (open sourcing / limited domestic floor / extensive localisation) were NOT built: no measured price premium for any sourcing scenario exists in the repository (see Missing inputs).
- Repository search (2026-12-09): stages raw root (all LCOE / cost / price / solar / BNEF / IRENA / LBNL / NREL file names), processed outputs (`cost_competitiveness_tbl.rds`, `lcoe_competitiveness_tbl.rds`, `energy_prices_tbl.rds`: LCOE and relative-cost indices, no capex breakdown), all 75 figure sheets of BNEF ETSC 2025 (only a world module spot price; the tariff sheets 61/72/75 give tariff rates, which the spec forbids converting into pass-through), docs/sources.md and docs/*.md. No LBNL Utility-Scale Solar, NREL ATB / PV cost benchmark, IRENA cost database, SEIA/Wood Mackenzie or US module price series is present.

### Missing inputs (research-ready prototype)

1. US delivered module price (e.g. US DDP utility module price series) versus the world spot price: the observed premium of the current US policy regime.
2. US module (and equipment) share of utility PV installed cost: NREL PV system cost benchmark or LBNL Utility-Scale Solar component breakdown.
3. Cost of US-made modules with and without 45X credits, and of US cells/wafers, to price the "limited floor" (domestic module assembly) and "extensive localisation" (cells, wafers, polysilicon) scenarios.
4. Capacity factor and WACC (e.g. NREL ATB) to translate capex changes into LCOE (the BNEF extract has capex, O&M and LCOE but no CF or WACC).
5. A defensible deployment response (price elasticity of US solar additions or a deployment model) before any deployment-loss estimate.
With 1-3 the script can plot the three scenarios as points on chart 8a; with 4 it can add an LCOE axis.

## Caveats

- Sensitivity, not an estimate: shares and premia are assumptions; only the reference share is derived from measured data.
- The reference share mixes a world module spot price with US capex; the US delivered module price and the US module share of capex are not in the repository. The US share is very likely higher than the reference.
- Premium applies to modules only and is fully paid by the project; no change to balance of system, soft costs, financing or tax credits.
- IEA gaps are manufacturing production costs relative to China (2023), not prices, and not a forecast of any policy's price effect. Chinese prices in 2024 were below many producers' costs (BNEF ETSC overcapacity sheets), so cost gaps and price gaps differ.
- No tariff pass-through is inferred and no deployment effect is estimated.
- Capex only: financing scales with capex, so the LCOE effect is the capex change times the capital-recovery share of LCOE (smaller only by the O&M share); not computed here.
- The reference share divides a nominal 2024 module price by capex in 2025 real dollars; the deflator gap (a few percent of the share, i.e. about 0.3 percentage point) is not corrected.
- DC/AC basis (added at QC): the module price is per watt DC; the BNEF capex unit is "$ per kilowatt" with no stated DC/AC basis in the extract. If capex is per kW AC, the reference share is understated by the DC/AC ratio (typically about 1.2-1.35 for US utility PV), i.e. roughly 12-14% rather than 10-11%. The "about 1% per 10%" headline would then be about 1.2-1.4%.
- Hybrid reference (added at QC): world spot price over a US capex that already embeds 2024 US (above-world) module prices; at true open-market module prices US capex would be lower, so the reference is a lower bound on the open-market module share.

## Discrepancies

- **Paper headline vs evidence.** The proposed headline ("The strategic benefits of manufacturing protection must be weighed against its deployment costs") is a normative statement the data cannot test: neither benefits nor deployment costs are measured. The charts use descriptive headlines about the capex arithmetic instead.
- **Size of the affordability cost.** At the measured open-market reference share the capex effect of module protection is small (about 1% per 10% premium). If the paper implies module protection is a large deployment cost, that holds only with a large premium AND a module share well above the open-market reference, or through deployment volumes; neither is evidenced in the repository. Recorded, not resolved.
- **Production cost vs price.** OSI's IEA relative-cost input (US +14% vs China) is a production-cost gap; the observed US-world module price gap under current trade measures is larger (not measured here). The two should not be used interchangeably in the paper.

## QC

- Every plotted value is exact arithmetic (share x premium), checked in script: line ends at +100% equal the share; heatmap cells equal premium x share (data in figures/data/fig08a_capex_sensitivity.csv, fig08b_capex_sensitivity_heatmap.csv).
- Reference share recomputed: 0.1018 x 1000 / 965.4 = 0.1055 (fixed-axis); 0.1018 x 1000 / 1056.8 = 0.0964 (tracking). Headline "about 1%" asserted in script (round(100 x 0.1 x share) == 1 for both).
- Module price 2024 cross-checked against the sheet's own index column (40.4 vs 2019 = 100; recomputed 40.4).
- BNEF release header read programmatically ("Key cost metrics (2025 real)"); capex identical across scenarios for 2024 (asserted).
- IEA labels: US 114.3 -> +14%, EU 140.8 -> +41% (data/processed/fig08_measured_inputs.csv).
- PNGs inspected at 6.5 in on white and navy grounds: no clipping or overlap; end labels moved clear of the dashed line ends; heatmap text contrast checked by pixel (dark navy text on light cells on the navy ground).
- Full log: data/processed/fig08_qc.txt.

## Status

Exploratory or follow-up research. Arithmetic is exact and the measured anchor is sourced, but the quantities that decide the answer (US delivered module premium, US module share, deployment response) are missing.

## Placement

Large-yard section as a boxed methodological illustration (8a), not as an empirical finding; or the methods appendix (8b). Not recommended for the final six-exhibit package unless inputs 1-2 are added.

## QC review

Independent reviewer, 2026-12-09.

Checked:
- Re-derived every input from the raw files with a separate R one-off (not the builder's functions). BNEF LCOE extract: US Capex 2024 PV fixed-axis $965.36/kW and PV tracking $1,056.76/kW, identical across Low/Mid/High; header "Key cost metrics (2025 real)"; unit "$ per kilowatt". ETSC 2025 Figure 17: module $/W 2019-2024 = 0.2518, 0.2030, 0.2414, 0.2598, 0.1803, 0.1018; the sheet note says "average spot price for crystalline silicon modules"; the index column matches (2024 = 40.4). Reference shares 0.1055 and 0.0964 match. IEA Solar PV 2023: US 114.33, EU 140.76 (labels +14%, +41% correct).
- figures/data: every row satisfies capex_change = share x premium (max error 3e-16). Heatmap labels (+1.1/2.6/5.3/11% on the reference row; 2/5/10/20, 3/7.5/15/30, 4/10/20/40 elsewhere) all match. In the notes, 14% x reference = 1.38-1.51%; 40% x 14.3% = 5.7%.
- Definitions: the rule (capex change = share x premium) is a stated assumption, not an OSI metric. The IEA input matches the OSI "IEA relative equipment cost" file (Relative_Costs_IEA.csv), and it is correctly called a production cost, not a price. No OSI metric is redefined.
- SPEC rules: assumptions and measured values are separated on the chart (dashed vs solid orange, "Assumed" axis titles, source line). There is no tariff pass-through and no deployment-loss estimate. The three scenarios are honestly reported as not built. Vintages are mixed (2024 nominal price, 2025 real capex, 2023 IEA), but this is disclosed.
- Selection: the shares 20/30/40% are a neutral bracket above the reference, not chosen to flatter the paper. The exhibit in fact tempers the paper's "deployment cost" framing, and this is recorded in Discrepancies.
- Visual: all four PNGs read at 6.5 in. Direct labels; no clipping or overlaps; text is at least 7 pt. Heatmap text contrast was checked by crop on the navy ground (dark text on the light +30/+40% cells). Colours follow the YF_SEQ ramp plus the accent orange. Lines are told apart by luminance and direct labels, not hue alone.

Fixed:
- **Data export bug.** The 8a CSV silently dropped the +15/30/60/85% premium rows (a floating-point `%in%` against `seq(0, 1, 0.05)`): 85 rows instead of 105. Replaced it with an integer test and added a stopifnot (21 rows per series).
- **Headlines.** Both headlines were rewritten to say "priced at the world spot price". Neither is now stated as a fact about US capex, because the reference share is a world spot price divided by a US capex.
  - 8a: "Priced at the world spot price, modules are about a tenth of US solar capex, so each 10% module premium would add about 1%".
  - 8b: "At the world module spot price, doubling the module price would add about a tenth to US solar capex; at higher module shares, two to four times that".
- **New caveats** (script meta and notes):
  - DC/AC basis: the module is priced per W DC, and the BNEF capex basis is unstated. If capex is per kW AC, the share is about 12-14% and the effect about 1.2-1.4% per 10% premium.
  - The reference is a hybrid lower bound on the open-market share.
- **Notes:**
  - "+1.5%" is corrected to "+1.4-1.5%".
  - The unsupported claim that "most US capex is balance of system, labour, interconnection and soft costs" is softened. The extract has no breakdown.
- **PDFs.** Only fig08a (white) existed. The Edge headless step failed for the other three, with about 160 msedge processes from parallel agents. Re-ran the full script without YF_SKIP_PDF, then produced the missing PDFs by calling yf_svg_to_pdf on the final SVGs. All four PDFs now exist. Meta JSON lists PDF paths only where the render-time step succeeded; the next run_all will record them all.

Remaining:
- DC/AC basis of BNEF capex: unresolved.
- No US delivered module price.
- The 8b headline wraps to three lines (acceptable).
