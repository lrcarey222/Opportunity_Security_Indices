# Production emissions by battery-chain stage: US vs China (Korea/Japan where possible)

Research note for the battery-chain outcome metrics (emissions). Written 2026-12-12. Parameters in
`production_emissions_parameters.csv`. Tags: [S] sourced, [D] derived, [J] judgement.

**Scope of the method.** The note follows the method of the Transition Acceleration Framework: transition
potential = avoided emissions with the policy minus baseline, and transition efficiency = incremental avoided
emissions / capex (Mt CO2e per $bn). No Rhodium TAF numbers are used or quoted; the report is recipient-only.
All figures come from the public sources listed below.

## 1. Bottom line

All deltas are China minus US. A positive value means US production is cleaner. Each figure covers only that
stage's own process, so stages can be added up without double counting. The table uses 2030 grids, with 2035
values in brackets.

| Stage (unit) | China | US | Delta 2030 [2035] | Range | Main driver |
|---|---|---|---|---|---|
| LFP cells, manufacturing step only (kg/kWh) | 7.5 | 5.9 | **1.6** [1.0] | 0.2 to 4.5 | electricity (dry rooms, coating/drying, formation); gas heat |
| NMC cells, manufacturing step only (kg/kWh) | 6.0 | 4.7 | **1.2** [0.8] | 0.2 to 3.5 | same |
| LFP CAM incl. FePO4, excl. lithium (t/t) | 2.0 | 1.6 | **0.44** [0.32] | -0.40 to 1.2 | kiln electricity; FePO4 drying heat |
| LFP CAM, plant on the Missouri grid (t/t) | 2.0 | 2.4 | **-0.40** [-0.39] | | coal-heavy Ameren grid |
| NMC CAM, calcination step (t/t) | 2.5 | 2.0 | **0.48** [0.24] | 0.15 to 1.0 | roller-kiln electricity, O2 |
| pCAM, co-precipitation (t/t) | 3.8 | 2.9 | **0.95** [0.85] | 0.2 to 2.0 | process steam (coal vs gas), NaOH/NH3 |
| Lithium chemicals, cradle-to-gate (t/t LCE) | 15.1 | ~10 | **5.1** [4.3] | -4 to 10 | China: coal roasting and grid; US SWA: off-grid gas power |
| Natural-graphite AAM: spheroidise, purify, coat (t/t) | 6.7 | 5.1 | **1.6** [1.2] | 0.5 to 3.5 | electricity (coating carbonisation, milling) |
| Synthetic-graphite AAM, whole route (t/t) | 13.4 | 9.0 | **4.4** [3.3] | 1.5 to 9 | graphitisation electricity (8 to 16 kWh/kg) |

All figures are [D], built from energy intensity × emission factors (section 3). Korea and Japan are covered for
cells only: Korean LFP cells are 0.9 kg/kWh above the US in 2030, and Japanese cells 1.4 kg/kWh above [D]. For the
other stages, use the same intensities with the Korea and Japan grid factors in section 2.

**What the model should take from this:**
1. Graphite and lithium dominate the avoided emissions per plant. Cells and cathode matter much less, and their
   gap shrinks as China's grid cleans up faster than the US grid (IEA: -4.8%/yr vs -3.2%/yr).
2. Where a plant is sited matters as much as whether it is in the US. An LFP CAM plant on the Missouri grid
   (ICL St Louis) emits more per tonne than the China average unless it contracts clean power. A Kentucky or
   Indiana plant would be worse still. The model should take the grid factor from the plant's state, not the US
   average.
3. The lithium delta is the most uncertain. The SW Arkansas DLE project self-generates power from natural gas
   (about 30 to 40 MW). Its direct emissions alone, 7.3 to 11.7 t CO2e per t LCE, are close to the Chinese
   spodumene route.

## 2. Grid intensities used (kg CO2e/kWh, lifecycle basis)

| | 2025 | 2030 | 2035 | Tag / basis |
|---|---|---|---|---|
| China average | 0.525 | 0.41 (0.36 to 0.45) | 0.32 (0.27 to 0.40) | 2025 [S] Ember; 2030 [D] IEA Electricity 2026 rate (530 to 415 g, 2025 to 2030); 2035 [J] |
| China graphite regions (production-weighted) | 0.65 | 0.52 (0.35 to 0.80) | 0.42 | [J] Inner Mongolia and the Northeast (coal) vs Sichuan, Yunnan and Guizhou (hydro) |
| US average | 0.384 | 0.33 (0.30 to 0.37) | 0.28 (0.22 to 0.34) | 2025 [S] Ember; 2030 [D] IEA -3.2%/yr; 2035 [J] |
| Korea | 0.417 | 0.36 | 0.30 | 2025 [S] Ember; later years [J] |
| Japan | 0.477 | 0.40 | 0.33 | 2025 [S] Ember; later years [J] |

US states use eGRID2023 rev2 total-output CO2e × 1.10, a lifecycle uplift [D] (Ember US 2023 0.393 / eGRID 0.350).
Each later year is scaled by the US-average ratio [J]:

| State (likely plants) | 2023 | 2030 | 2035 |
|---|---|---|---|
| Missouri (ICL LFP CAM, St Louis) | 0.73 | 0.61 | 0.52 |
| Arkansas (SWA lithium; off-grid in practice) | 0.50 | 0.42 | 0.36 |
| Louisiana (Syrah Vidalia) | 0.38 | 0.32 | 0.27 |
| Tennessee (Novonix Chattanooga) | 0.33 | 0.28 | 0.24 |
| Georgia / Michigan / N. Carolina / Arizona (cells) | 0.36 / 0.40 / 0.31 / 0.34 | 0.30 / 0.33 / 0.26 / 0.29 | 0.26 / 0.28 / 0.22 / 0.25 |
| Kentucky / Indiana (cells, CAM) | 0.87 / 0.73 | 0.73 / 0.61 | 0.62 / 0.52 |

Heat: US natural gas 0.06 kg/MJ [D] (EPA 53.06 kg CO2/MMBtu plus about 15% upstream [J]). China industrial
steam 0.08 kg/MJ [J], a mix of coal and gas.

## 3. Stage-by-stage derivation

The same process energy intensity is assumed in both countries [J]. Chinese plants are larger and further down
the learning curve. If they use less energy per unit, the true deltas are smaller.

**Cells: manufacturing only.** Materials, AAM and CAM are excluded.
- Energy per kWh of cell:
  - Degen et al. 2023 (Nature Energy): LFP cells need 37.5 kWh of total energy (electricity plus gas) per kWh
    today [S]. In 2040 they need 12.9 kWh (8.2 to 20.1) [S]. Nickel cells need 20 to 29 kWh today [S].
  - Chordia et al. 2025 (J Ind Ecol) summarises Degen's NMC split as 9 to 15 kWh of electricity plus 35 to 60 MJ
    of heat per kWh [S]. It also summarises Knehr et al. 2024 (Argonne, BatPaC 5.1) as about 35 kWh of
    electricity plus 25 MJ of gas per kWh at 5 to 50 GWh plants [S].
  - Real plants, as a cross-check: CATL's total energy use was about 9.6 TWh in 2022 and 10.8 TWh in 2023
    (aggregator figures, search snippet only). Against roughly 0.3 to 0.4 TWh of output, that is about 25 to 30
    kWh per kWh [D]. CATL also reports 2025 energy per unit 28% below 2022 [S, snippet].
- Values used for 2030 to 2035:
  - LFP: 14 kWh of electricity plus 22 MJ of heat per kWh [J].
  - NMC: 11 kWh of electricity plus 18 MJ of heat per kWh [J].
- Driver: dry rooms, electrode coating and drying, and formation.

**LFP CAM** (ICL St Louis scale). The model has no separate LFP precursor stage, so iron phosphate synthesis is
included here. Lithium carbonate is excluded because it is its own stage.
- Electricity: 3,000 kWh/t (2,000 to 4,500) [J]. Anchors:
  - A 2021 Energy Reports inventory lists about 4.91 kWh of electricity per kWh-cell for LFP cathode
    production, roughly 2.5 kWh per kg (search snippet only).
  - Iron phosphate precipitation and calcination adds to that.
- Heat: 10 GJ/t [J].
- Cross-check: Peng et al. (Chem Eng Sci 2026), using 2024 primary data from a Guangdong plant, give 10.5 t
  CO2e/t (9.5 to 11.9) cradle-to-gate, including Li2CO3 and FePO4 inputs. Sintering and upstream materials are
  the hotspots [S, abstract and highlights snippet only].
- Reagent upstream (phosphoric acid, iron salts) is assumed equal in both countries. These inputs are not stages
  in the model.

**NMC CAM.** Lithiation and calcination only. pCAM and LiOH are excluded.
- Dai et al. 2019 (Batteries 5:48; Argonne, industrial data): calcination uses 25.2 MJ (7.0 kWh) of electricity
  per kg of NMC111 [S]. The industrial kiln was oversized.
- Used: 6,000 kWh/t [J], including oxygen supply for high-nickel grades.

**pCAM.** Co-precipitation from metal sulphates. This **excludes** nickel, cobalt and manganese mining and
refining, and sulphate production; those emissions are large and not modelled as a stage (flag).
- Dai et al. 2019: 42.6 MJ of heat per kg of hydroxide, of which 45% is wastewater treatment [S].
- Used:
  - 30 GJ/t of heat [J].
  - 2.5 MWh/t of electricity, including chlor-alkali electricity allocated to about 0.9 t of NaOH [J].
  - About 0.1 t of NH3. Chinese NH3 is coal-based at about 4 t CO2/t; US NH3 is gas-based at about 2.5 t
    CO2/t [J].
- Driver: process steam. China's coal-heavy industrial steam versus US gas gives the largest share of the delta.

**Lithium chemicals.** Cradle-to-gate, because the US integrated plant replaces the whole Chinese chain:
Australian mining, concentration and shipping, then conversion in China.
- China route, about 16 t/t LCE in 2025 [D/J]. Anchors (search snippets only):
  - Keliber's Finnish LCA puts its LiOH.H2O at 9.2 kg/kg, about 40% below Australian spodumene converted in
    China. That implies about 15.3 kg/kg LiOH.H2O, or about 17.4 t/t LCE (× 1.137).
  - Roskill estimated about 9.6 t/t LCE for mineral-route producers, with refining 70 to 80% of the total.
  - Benchmark (2023): the Chinese grid is 27% of LiOH-from-spodumene emissions; concentrate production in
    Australia is 29%.
  - The grid share is scaled to the 2030 and 2035 China grids: 15.1 and 14.3 t/t [D].
- US: SW Arkansas DLE (DOE/EA-2304 Final EA, May 2026, primary document) [S]:
  - The plant self-generates power from natural gas. There is no grid connection "at this time".
  - Gas use is 3,000 MMscf/yr, which gives 165 kt CO2/yr, or 7.3 t/t on 22.5 kt [D].
  - The permit potential-to-emit is 290,000 short tons CO2e/yr, or 11.7 t/t, which is a ceiling [S/D].
  - Adding upstream gas (about 1.5) and reagents (soda ash, HCl, NaOH, lime: about 1) gives about 10 t/t
    (8 to 14) [J].
  - Argonne's Iyer & Kelly 2024 place alternative-source US lithium between Salar brine and spodumene (snippet).
- The range spans negative values. A grid-connected or Chinese-brine comparator would shift the delta
  substantially. Jiangxi lepidolite, by contrast, would raise the Chinese figure.

**Natural-graphite AAM** (Syrah Vidalia). Spheroidisation, purification and coating only. Mining and flotation
are excluded.
- Engels et al. 2022, from 2019 primary data at a Chinese producer: 9.6 kg CO2e/kg cradle-to-gate [S]. Total
  energy is about 11 kWh/kg; coating is the hotspot at about 4.5 kWh/kg; spheroidisation yield is about 40% [S]
  (read via Pushpendra et al. 2026).
- Syrah's integrated chain, from Balama to the customer, Scope 1 to 3: 7.3 kg/kg [S].
- Used:
  - 8 kWh/kg of electricity for the in-scope steps [J].
  - 2.5 t/t of non-electric emissions (acid reagents, coating pitch), equal in both countries [J].

**Synthetic-graphite AAM** (Novonix Chattanooga). Whole route: coke calcination, graphitisation, milling and
coating. Feedstocks are not a separate stage.
- Graphitisation needs 8 to 16 kWh/kg [S]: Wang et al. 8 to 13; Carrère et al. 16; Epsilon 13.
- Published carbon footprints [S, all via Pushpendra et al. 2026]:
  - Chinese plants (Wang et al.): 6.8 to 12.9 kg/kg.
  - Surovtseva 2022: 13.8 kg/kg.
  - Carrère et al.: 42.2 kg/kg.
  - Epsilon's planned US plant: 8.7 kg/kg.
- Novonix and Minviro (company releases, snippets) claim about 60% lower GWP than Inner Mongolia synthetic
  graphite. Their furnace technology may lower US energy use, which would widen the gap.
- Used:
  - 18 kWh/kg of electricity [J].
  - 4 t/t of non-electric emissions, equal in both countries [J].

## 4. TAF-style metrics: illustrative, one plant, 2030 delta held for 20 years

Capex and capacity are taken from `battery_chain.yml` and `graphite_plants.yml` (utilisation 0.8, or 0.85 for
cells and lithium).

| Plant | Avoided kt CO2e/yr | Mt per $bn capex (20 yr) |
|---|---|---|
| LFP cells 10 GWh ($1.0bn) | 13 | 0.27 |
| LFP CAM 30 kt ($494m), US-average grid | 11 (-10 on the Missouri grid) | 0.43 |
| NMC CAM 30 kt ($720m) | 12 | 0.32 |
| pCAM 30 kt ($480m) | 23 | 0.95 |
| Lithium DLE 22.5 kt ($1.45bn) | 98 | 1.35 |
| Natural graphite 33.75 kt ($445m) | 43 | 1.95 |
| Synthetic graphite 31.5 kt ($944m) | 110 | 2.34 |

These figures overstate the benefit. The delta shrinks after 2030, so a declining delta path (2030 then 2035
values, interpolated) is better. To follow the TAF definition, count only the incremental output: the plant's
output above the baseline pipeline. The metrics also assume each tonne made in the US displaces one tonne made in
China, with no leakage. If Chinese output is sold elsewhere instead, the global avoided emissions are lower.

## 5. Caveats

- **Location-based accounting.** CATL says its core operations became carbon-neutral in 2025 through green
  electricity [S, press]. On a market-based basis, Chinese cell emissions from contracted-green plants approach
  zero, and the cell delta would turn negative.
- **Equal-intensity assumption.** Chinese plants' scale and learning would lower their energy per unit, which
  shrinks the deltas.
- **US grid path after the 2025 credit repeal.** This is uncertain. The 2030 high end of 0.37 is a judgement for
  flat decarbonisation with data-centre load.
- **Shipping is not in the deltas.** China to the US adds about 0.12 t CO2e per tonne of cargo, about 0.7
  kg/kWh for cells [J]. Add it as a separate term if wanted.
- **Excluded upstream.** Nickel and cobalt intermediates, which are largely Indonesian, Chinese-owned and
  carbon-heavy, and flake graphite mining are outside every stage.
- **GREET.** The ANL GREET 2024/2025 battery module could not be read: greet.anl.gov and publications.anl.gov
  returned Cloudflare 403. Its graphite LCIs now follow Engels and Carrère (per Pushpendra et al. 2026). Its
  cell-assembly and LFP values should be checked against these parameters when access is available.

## Sources (accessed 2026-12-12)

- Degen, Winter, Bendig, Tübke (2023), Nature Energy 8:1284-1295, doi:10.1038/s41560-023-01355-z. KIT open copy https://publikationen.bibliothek.kit.edu/1000169022 (primary, read).
- Chordia et al. (2025), J Ind Ecol 29(6):2039-2052, doi:10.1111/jiec.70125. https://research.chalmers.se/publication/549372 (primary, read; source for the Knehr 2024 and Degen 2023 splits).
- Dai, Kelly, Gaines, Wang (2019), Batteries 5(2):48. https://www.mdpi.com/2313-0105/5/2/48 (primary, read).
- Pushpendra, Vollert, Bresser, Weil (2026), J Energy Storage 161:121887. https://publikationen.bibliothek.kit.edu/1000192012 (primary, read; secondary for Engels, Carrère, Wang, Surovtseva and Epsilon).
- Syrah Resources, Spherical graphite project page. https://www.syrahresources.com.au/spherical-graphite-project (primary, read).
- DOE/EA-2304 SWA Lithium Final EA (May 2026). https://www.netl.doe.gov/sites/default/files/2026-05/SWA%20Lithium_Final%20EA_with%20Appendices.pdf (primary, read: sections 2.4 and 3.3).
- US EPA eGRID2023 summary tables rev2. https://www.epa.gov/system/files/documents/2025-06/summary_tables_rev2.pdf (primary, read).
- Ember data via Our World in Data. https://ourworldindata.org/grapher/carbon-intensity-electricity (CSV, read).
- IEA Electricity 2026, Emissions. https://www.iea.org/reports/electricity-2026/emissions (page returned 403; figures from search snippet).
- Chordia et al. (2022), Resour Conserv Recycl 187:106634. https://research.chalmers.se/publication/532017 (read; qualitative only, figures are in charts).
- Benchmark Mineral Intelligence (2023). https://source.benchmarkminerals.com/article/hard-rock-vs-brine-how-do-their-carbon-curves-compare (read: shares only).
- Roskill via S&P Global and Mining Magazine; Keliber LCA via UTS paper https://opus.lib.uts.edu.au/bitstream/10453/173938/2/ (search snippets only).
- Peng et al. (2026), Chem Eng Sci. https://www.sciencedirect.com/science/article/abs/pii/S0009250926004963 (403; snippet only).
- Novonix/Minviro releases. https://www.novonixgroup.com/?p=6502, https://www.novonixgroup.com/?p=3067 (snippets only).
- CATL energy use and 2025 carbon neutrality. https://www.sustainabilityreports.com/contemporary-amperex-technology/2023/esg-report, https://cnevpost.com/2026/08/17/catl-core-operations-carbon-neutral-supply-chain-next/ (snippets only).

## Verification status

Read in primary form:
- Degen et al. 2023, Chordia et al. 2025, Dai et al. 2019 and Pushpendra et al. 2026.
- The SWA Final EA, the Syrah project page, eGRID2023 and the Ember/OWID CSV.

Search snippets only, not verified:
- IEA Electricity 2026 numbers, Keliber, Roskill, Peng et al., the Energy Reports LFP inventory, CATL energy
  totals and Novonix percentages.

Not obtained:
- GREET 2024/2025 tables, the Kelly et al. 2021 lithium values and the Iyer & Kelly 2024 DLE values.

## Verification

Adversarial check, 2026-12-12. Verdicts are in `production_emissions_verification.csv`.

**How it was checked.**
- `_work/pe_calc.R` was re-run. Every central delta, the 2035 values, the per-plant kt/yr figures and the Mt per $bn
  figures reproduce exactly.
- The saved primary texts were re-read: Degen 2023, Chordia 2025, Pushpendra 2026, the SWA Final EA, eGRID2023 and the
  Ember/OWID CSV.
- Dai et al. 2019 was fetched again from MDPI.
- No Rhodium TAF numbers appear in the note. It names the TAF method only.

**Confirmed against primary text.**
- Degen 2023: LFP cells need 37.5 kWh of production energy per kWh today and 12.9 in 2040.
- Knehr 2024 (via Chordia 2025): about 35 kWh of electricity plus 25 MJ of heat per kWh. Chordia's own estimate is
  about 43 kWh of electricity.
- Dai 2019: calcination uses 25.2 MJ of electricity per kg of NMC111. Co-precipitation uses 42.6 MJ of heat per kg of
  **hydroxide**, which is the right unit for pCAM. The kiln has "considerable excess capacity".
- Engels 2022 (via Pushpendra): 9.6 kg/kg, about 11 kWh/kg in total, coating about 4.5 kWh/kg, from a Chinese producer.
- Pushpendra 2026: Epsilon's planned US plant is 8.7 kg/kg (India 5.2, Finland 4.7). Chinese synthetic-graphite plants
  (Wang et al.) are 6.8 to 12.9 kg/kg. Carrère et al. is 42.2 kg/kg.
- SWA Final EA: 3,000 MMscf/yr of gas, 30 to 40 MW, no grid connection planned, and 290,000 tons CO2e/yr. Those
  give 7.34 and 11.7 t/t on 22.5 kt.
- Ember/OWID: China 525.34, US 384.4, Korea 417.06 and Japan 477.26 g in 2025; US 392.89 g in 2023.

**Corrections and flags.**
1. **Cell ranges are too narrow.** The high ends of 4.5 (LFP) and 3.5 (NMC) use at most 25 kWh/kWh. But the
   bottom-up models the note cites put current plants at 35 to 43 kWh of electricity per kWh (Knehr, Chordia).
   - The note's own high case (CN 0.45 vs US 0.28) with 35 kWh and 40 MJ gives about 6.7 kg/kWh [D].
   - The stated LFP high of 4.5 does not reproduce from its own inputs, which give about 4.7.
   - Raise both highs to about 6.5. The centrals stand as judgement.
   - The cell deltas also use the US-average grid, although the note recommends plant-state factors. A Kentucky or
     Indiana cell plant (0.73 / 0.61 in 2030) would turn the cell delta negative.
2. **Lithium counterfactual.** The 5.1 t/t delta holds only against the China-converted spodumene route. US
   lithium-carbonate imports come mostly from Chile and Argentina brine. Brine footprints are a few t CO2e/t LCE
   (recall; not re-sourced here). Against brine, the SWA delta is about -5 to -7 t/t [J], which is below the stated
   low of -4.
   - The China-route central (about 16) rests entirely on snippets. Roskill's 9.6 alone would put the delta near 0.
   - Treat 5.1 as conditional on what is displaced. Widen the low end to about -7.
3. **Synthetic graphite is probably at the upper end.** The note's China total at the 2030 grid (13.4 kg/kg) is above
   today's Chinese-plant literature (6.8 to 12.9), even though that literature reflects dirtier grids. This suggests
   18 kWh/kg overstates Chinese electricity use.
   - At 13 to 14 kWh/kg (Epsilon, Wang mid-range), the delta is 3.1 to 3.4 t/t [D].
   - A central of about 3.5 is more defensible. Keep 4.4 as a high-central case.
4. **pCAM.** About 0.6 of the 0.95 t/t delta comes from the judgement that the heat emission factor differs by 0.02
   kg/MJ (China 0.08 vs US 0.06). Both factors are per MJ of fuel, not per MJ of steam delivered. Using
   steam-delivered factors would raise both and widen the gap by about 20%. The tag [D/J] is appropriate.
5. **State grids.** The saved `egrid.txt` extraction is column-misaligned: CO2e values sit on the wrong state labels,
   for example 1,454.6 on the WY line.
   - The note's state mapping (MO 1454.6, LA 763.1, TN 661.2, AR 998.4, KY 1747.0) is consistent with known state
     profiles. The US value of 770.9 is verified.
   - Re-check the state rows against the eGRID xlsx before use.
   - The lifecycle uplift computes to 1.12 (392.89 / 349.7), not 1.10. Using 1.10 understates state factors by
     about 2%.
   - Indiana appears in the note but not in the CSV.
6. **Grid paths.** The IEA Electricity 2026 rates remain snippet-only. China 2030 (0.411) and US 2030 (0.326)
   reproduce from those rates.
7. **No double counting across stages.**
   - The cell stage excludes materials.
   - LFP CAM includes FePO4 but excludes lithium.
   - NMC CAM excludes pCAM, and pCAM excludes sulphates.
   - Lithium is the only cradle-to-gate stage.
   - Natural graphite excludes mining.
   - Synthetic graphite is a whole route with no separate feedstock stage.
   - Mt per $bn holds the 2030 delta for 20 years, which overstates the result, as the note says.
