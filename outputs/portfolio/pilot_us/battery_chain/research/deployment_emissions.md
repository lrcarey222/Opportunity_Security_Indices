# Deployment emissions: avoided GHG per kWh of batteries deployed in the US, and a supply cutoff

Research note for the linked battery-chain pilot (`docs/portfolio/BATTERY_CHAIN.md`). Written 2026-12-12.
Parameters: `deployment_emissions_parameters.csv` (same folder). Scratch arithmetic: `_work/deployment_emissions_calc.py`.

Tags: **[S]** sourced, **[D]** derived from sourced inputs, **[J]** judgement.

Licence note: this note follows the *method* of Rhodium's Transition Acceleration Framework (TAF) as the user asked.
That report is licensed to the recipient only. No TAF numbers are used, quoted or calibrated against here. All
inputs are from public sources listed at the end.

## Bottom line

| Parameter | Central | Range | Tag |
|---|---|---|---|
| `avoided_t_per_kwh_ev` (light-duty BEV vs gasoline car, lifetime, net of battery manufacture) | **0.60 t CO2e/kWh** | 0.30 to 0.85 | [D/J] |
| `avoided_t_per_kwh_storage` (grid battery, 15-yr life, net of cell manufacture) | **0.10 t CO2e/kWh** | **-0.20 to 0.45** (can be negative) | [D/J] |
| `ev_share_of_lfp_cells` (2030 / 2035 / mean) | 0.28 / 0.38 / **0.33** | 0.10 to 0.58 | [D] |
| `ev_share_of_nmc_cells` | **0.965** | 0.95 to 0.98 | [D] |
| `lost_share_1yr` (EV) / storage | **0.35** / 0.15 | 0.15-0.55 / 0.05-0.30 | [J] |
| `lost_share_3yr` (EV) / storage | **0.55** / 0.40 | 0.35-0.75 / 0.20-0.60 | [J] |

In model units, 0.60 t/kWh is 0.60 Mt CO2e per GWh of EV cells, and storage is about 0.10 Mt per GWh.
Per GWh, an EV cell avoids roughly six times what a storage cell does, and the EV sign is certain while the storage
sign is not. Because the portfolio's LFP cells go about two-thirds to storage, a weighted LFP cell avoids about
**0.27 t/kWh** (range -0.05 to 0.65) [D]. Most of the portfolio's transition potential therefore comes through the
EV share of cells, and NMC cells (97% EV) carry more avoided emissions per GWh than LFP cells.

## 1. EVs: lifetime avoided GHG per kWh of battery

**Source and method.** The ICCT's July 2024 US brief compares model-year 2024 and 2030 sedans and SUVs. It uses EPA
OMEGA vehicle specifications, GREET for vehicle and battery manufacture, EPA RFS fuel factors, and IEA WEO2023 grid
mixes over the vehicle's life [S]. It reports lifecycle reductions for BEVs against gasoline cars, not tonnes per kWh.
I rebuilt the tonnes per vehicle from its published inputs and divided by the battery size it uses.

Inputs (ICCT 2024 tables; the PDF's table layout extracts out of order, so the row reading below is my
interpretation and was checked against the text) [S]:
- MY2030 fuel economy: ICE sedan 36 mpg, ICE SUV 27 mpg, HEV sedan 48 mpg, HEV SUV 39 mpg. BEV use: sedan 0.25 kWh/mi, SUV 0.31 kWh/mi.
- BEV battery (300-mile range): sedan 80 kWh, SUV 97 kWh in MY2030 (85 / 98 kWh in MY2024).
- Lifetime: about 195,000 mi (sedan) and 209,000 mi (SUV).
- Fuel: E10. Gasoline is 79 kg CO2e/MMBtu at the tailpipe plus 19 upstream. Ethanol is 0.8 plus 77.2.
- Grid, lifetime average for MY2030 vehicles: 161 g CO2e/kWh under STEPS and 116 under APS (189-231 for MY2024).
- Reported results: MY2030 BEVs cut lifecycle GHG by 75% (sedan) and 77% (SUV) on the average grid, and by 85-87% on
  100% renewables. MY2024 cuts are 66-74%. Battery production is roughly 25% of a BEV's lifecycle emissions.
  Argonne's MY2020 cradle-to-grave study found nearly 60% for a BEV300 (as cited by ICCT).

Derived (E10 is about 10.5 kg CO2e/gal; battery manufacture is 65 kg CO2e/kWh, cross-checked against ICCT's 25% share,
which implies about 54 kg/kWh) [D]:

| Case (MY2030) | ICE lifetime t | BEV electricity t | Battery t | Net avoided t | t/kWh |
|---|---|---|---|---|---|
| Sedan, 80 kWh, STEPS grid | 56.8 | 7.8 | 5.2 | 43.8 | 0.55 |
| SUV, 97 kWh, STEPS grid | 81.2 | 10.4 | 6.3 | 64.5 | 0.67 |
| 40/60 sedan/SUV mix | | | | | **0.62 -> 0.60** |
| SUV, APS grid | | | | | 0.70 |
| Low: 150k mi, 300 g/kWh charging, 100 kg/kWh China-made cells | | | | | 0.31-0.36 |
| Low: hybrid is the counterfactual | | | | | 0.37-0.41 |
| High: LFP standard-range pack (60 kWh sedan / 75 kWh SUV) | | | | | 0.76-0.89 |
| ICE stuck at MY2024 efficiency (standards rolled back) | | | | | 0.70 |

The calculation assumes the glider (body and chassis) manufacture is about the same for a BEV and an ICE car [J].
ICCT puts the BEV's glider slightly lighter, which makes the result conservative.

**Central 0.60 t CO2e per kWh of light-duty battery, range 0.30-0.85.** The 60% SUV weighting reflects the US
crossover and SUV mix [J].

Caveats:
- **Dividing by battery size penalises big packs.** The same car with a smaller LFP pack avoids more per kWh. If the
  model wants a value specific to LFP EV cells, use `avoided_t_per_kwh_ev_lfp_pack` = 0.75 [D/J]. The 0.60 central is
  closer to the NMC-dominated fleet.
- **Grid.** WEO2023 STEPS predates the 2025 rollback (tax-credit repeal and phase-downs, delayed coal retirements).
  A lifetime average of 161 g/kWh may be optimistic. Average rather than marginal charging emissions also understate
  the effect of added load. The low case at 300 g/kWh covers both [J].
- **Counterfactual vehicle.** If a buyer who cannot get a BEV buys a hybrid, avoided emissions fall by about 35%.
  ICCT's ICE baseline assumes the MY2030 standards. With those standards weakened, the baseline ICE car is slightly
  dirtier, which cancels out against the HEV risk.
- **Lifetime mileage.** 195-209k miles is ICCT's assumption. Some studies find BEVs are driven less per year, so the
  low case uses 150k miles [J].
- **Where the battery is made.** A China-made cell has a higher embodied footprint than a US-made one (about 100 vs 65
  kg/kWh [J]). That changes the net by only about 0.03 t/kWh. It is not a material climate argument for onshoring.
- **Medium and heavy duty** (not in the pilot's EV segment). An illustrative class-8 tractor (750k mi, 7 mpg diesel,
  2.0 kWh/mi, 600 kWh pack) gives about **1.8 t/kWh** [D/J; inputs are judgement]. Heavy-duty batteries carry more
  utilisation per kWh, but payload and battery-replacement effects cut into that. ICCT's EU tractor-trailer LCA (Feb 2023) found at
  least 63% lifecycle reduction [S, Europe]. The ANL/PNNL medium- and heavy-duty cradle-to-grave study (2026) is the US
  source to use before this number enters the model. It is not used here.

## 2. Stationary storage: emissions effect per kWh of capacity

Storage produces no energy. It shifts when energy is generated and loses 10-20% round trip. Its emissions effect is the
marginal emissions when it discharges minus the marginal emissions when it charges, divided by efficiency. It is near
zero or negative when it charges from coal or gas at night and displaces gas at the peak. It is positive when it
charges from solar that would otherwise be curtailed or from low-cost hours, and displaces gas peakers. The combined
(build) margin adds credit for avoided peaker construction.

Evidence:
- **Hittinger & Azevedo (2015, ES&T 49(5))**: arbitrage storage *increased* emissions in every one of 20 US
  sub-regions. The increase was +104 to +407 kg CO2 per MWh of throughput. The range is from a secondary summary, not
  the paper [S, secondary]. At about 250 cycles a year this is +0.4 to +1.5 t/kWh over 15 years, which is the old,
  coal-marginal grid. It sets the negative tail.
- **Craig, Jaramillo & Hodge (2018, ERL 13 014004; NREL co-authors)**, ERCOT: storage raises CO2 in the 2015 system
  because it shifts gas to coal. It *lowers* CO2 from 2025 to 2045 under both decarbonisation targets, first by
  shifting coal to gas and then by cutting curtailment. Without a CO2 price in dispatch it raises emissions through
  2035 [S, full text read].
- **CPUC SGIP evaluations (Verdant)**, California behind-the-meter storage: net increases in early years, net
  reductions since 2020. The 2022 figures are 9.8 kg CO2 per kWh of capacity per year for all systems and 16 kg for
  residential. Standalone storage that charges overnight still slightly raised emissions. CPUC fixed early-year
  increases by adding a GHG dispatch signal [S, via Utility Dive 2024-08-06; primary reports at cpuc.ca.gov not read].
- **WattTime (Nov 2025)**, a 75 MW / 300 MWh CAISO battery paired with solar, 2024, measured on the combined margin
  [S]:
  - Revenue-maximising dispatch: 7,981 t/yr, or 26.6 kg/kWh-yr [D].
  - CO2-optimised dispatch: 38.5 kg/kWh-yr.
  - Hourly-Scope-2 dispatch: 14.9 kg/kWh-yr. This strategy *raised* emissions relative to the revenue case.
  - Over 15 years undiscounted, revenue dispatch gives 0.40 t/kWh [D]. That is an upper-middle value: the CAISO margin
    gets cleaner every year, and the build margin partly credits avoided peakers.
- **ERCOT today**: a 2024 Tierra Climate analysis found that ERCOT batteries dispatched on price may increase emissions
  [S, search snippet only].

**Central 0.10 t CO2e per kWh of capacity over a 15-year life, net of about 0.06 t/kWh cell manufacture. Range -0.20
to +0.45** [D/J]. The gross operating effect is about 0.15 t/kWh, consistent with SGIP 2022 and half the WattTime
CAISO figure to allow for a cleaner margin over the life.
- **Near zero or negative**: grids where coal or old gas is the night-time marginal unit and storage is dispatched on
  price alone. That covers parts of MISO, SPP, PJM and today's ERCOT, and grids where 2025-26 federal orders keep coal
  plants running.
- **Clearly positive**: CAISO, ERCOT after 2030 and other solar-heavy grids where batteries absorb curtailment and
  displace gas peakers.

Because most US storage is going into ERCOT and CAISO, the 2030-35 sign is more likely positive than not [J].
Do not stack the storage credit on top of credit already claimed for the solar it integrates. The model has no solar
credit, so this is not a problem here.

## 3. Deferral vs loss in a supply cutoff

Recommended use in the model, applied per segment:

```
forgone_avoided = dGWh_seg x [ lost_share + (1 - lost_share) x delay_years / life ] x avoided_t_per_kwh_seg
```

`dGWh_seg` is the cutoff-period cells delivered with the portfolio minus without it, summed over the cutoff years.
Deferred units lose only the years they are delayed. Lost units lose the whole asset life.

| | lost_share | mean delay (yr) | effective share of lifetime avoided [D] |
|---|---|---|---|
| EV, 1-yr cutoff | 0.35 (0.15-0.55) | 1.0 | 0.39 |
| EV, 3-yr cutoff | 0.55 (0.35-0.75) | 2.5 | 0.63 |
| Storage, 1-yr | 0.15 (0.05-0.30) | 1.0 | 0.21 |
| Storage, 3-yr | 0.40 (0.20-0.60) | 2.5 | 0.50 |

The task's simple formula (cells x years x avoided per GWh) assumes every undelivered cell is lost. It overstates
transition potential by about 2.5x (EV) to 4.8x (storage) for a 1-year cutoff and about 1.6x (EV) to 2x (storage)
for a 3-year cutoff [D].

Reasoning [J], with evidence:
- **EV substitution is easy, so loss is high.** A battery-only cutoff leaves ICE and hybrid cars freely available. The
  2021-22 chip shortage hit all vehicles. US sales were 14.9 million in 2021 against about 17 million expected (NADA)
  [S, search snippet], and S&P/IHS said the average vehicle age hit a record 12.1-12.2 years as owners kept old cars
  [S, search snippet]. That was mostly deferral (repair and wait), because there was nothing else to buy. It is an
  upper bound on deferral for a battery cutoff, not an analogue.
- **Buyers are price-sensitive.** EV share fell from 10.5% (Q3 2025) to 5.8% (Q4 2025) when the $7,500 credit ended
  (Cox Automotive) [S, search snippet]. Total light-vehicle sales did not fall that much, so buyers moved to ICE and
  hybrids. A cutoff that raises EV prices or empties inventory would behave like that, and each substituted sale
  locks in an ICE car for about 15 years.
- **Some deferral remains.** Committed buyers, fleets with ZEV mandates or ESG targets, and order backlogs. After a
  year, OEMs re-plan model lines and dealers re-stock ICE, so loss rises with cutoff length.
- **Storage defers more.** Its sites are tied to interconnection positions, offtake contracts and tax-credit windows.
  The closest analogue is UFLPA module detentions plus the AD/CVD probe in 2022. US utility-scale solar fell 31% to
  11.8 GWdc, then rose 77% to a record 22.5 GWdc in 2023, as delayed projects got modules (SEIA/Wood Mackenzie) [S].
  So a 1-year shock is mostly deferral. Over 3 years, resource-adequacy and capacity deadlines get met with gas
  turbines (30-year life) or delayed retirements, and queue positions and contracts lapse. That raises the loss share.
  Its emissions effect is still small per kWh.

## 4. Mapping the TAF concepts (method only, no Rhodium numbers)

| TAF concept | This model |
|---|---|
| Transition potential = avoided emissions in the policy (potential) case minus the baseline case | Avoided emissions with the portfolio minus without it, within a China-cutoff scenario: `sum_seg dGWh_seg x effective_share x avoided_t_per_kwh_seg`. It is zero when there is no cutoff, because Chinese cells would have delivered the same deployment. |
| Transition efficiency = incremental avoided emissions / capex (NPV-based in TAF) | Transition potential / portfolio capex (Mt CO2e per $bn). Discount both on the same basis. Report it per cutoff scenario and weight by cutoff probability, because the potential exists only in cutoff states. |
| Diffusion or tradability weighting (whether the technology and its learning spread globally) | `global_diffusion_factor_us_lfp` = **0 central** [J]. Report it as a note, not a multiplier. |

Why diffusion is about zero for US LFP [J]:
- LFP cells and cathodes are a mature technology made at scale in China, at about $50/kWh for cells (battery_chain.yml
  price note).
- US plants at 10-30 kt scale will not move the global learning curve. Any US cost-down mostly copies existing
  practice and does not create new knowledge.
- The real spillover is **tradability of trusted supply**. Non-Chinese LFP and graphite could serve allied markets that
  restrict Chinese inputs (FEOC-style rules, EU and Indian localisation). That raises deployment abroad only in cutoff
  or restriction states.
- Recommendation: report this qualitatively, or as a capped sensitivity (0-0.1x of US potential). Do not add it to the
  headline.
- Diffusion could also be negative: if trusted US cells cost more than Chinese ones, the same subsidy dollars deploy
  fewer GWh in peacetime. The model's no-cutoff cost-per-GWh comparison already captures that.

Also report the security-only fact plainly: outside a cutoff, the portfolio's transition potential is about zero. The
climate case is conditional, so it should sit next to the probability of a cutoff.

## Sources (accessed 2026-12-12)

- ICCT, *Life-cycle greenhouse gas emissions of U.S. sedans and SUVs with different powertrains and fuel sources*, research brief, July 2024. https://theicct.org/publication/life-cycle-ghg-emissions-of-us-sedans-and-suvs-with-different-powertrains-and-fuel-sources-jul24 ; PDF https://theicct.org/wp-content/uploads/2024/07/ID-180-–-US-GHGs_brief_final.pdf (full text read)
- ANL, *Cradle-to-Grave Lifecycle Analysis of U.S. Light-Duty Vehicle-Fuel Pathways (2020 and 2030-2035)*, ANL-22/27 Rev.1. https://www.osti.gov/biblio/2228291 (abstract only; cited via ICCT)
- Craig, Jaramillo & Hodge (2018), Carbon dioxide emissions effects of grid-scale electricity storage in a decarbonizing power system, *Environ. Res. Lett.* 13 014004. https://par.nsf.gov/servlets/purl/10073102 (full text read)
- Hittinger & Azevedo (2015), Bulk energy storage increases United States electricity system emissions, *ES&T* 49(5):3203-3210 (range from secondary summary; https://par.nsf.gov/servlets/purl/10191800 , https://www.scientificamerican.com/blog/plugged-in/study-indicates-bulk-energy-storage-would-increase-total-u-s-electricity-system-emissions/)
- WattTime, *Measuring the Carbon Impact of Battery Energy Storage Systems*, Nov 2025. https://watttime.org/wp-content/uploads/2025/11/WattTime-Analysis-MeasuringTheCarbonImpactOfBatteryEnergyStorageSystems-202511-vFinal.pdf (full text read)
- Utility Dive, "California program leverages storage to drive significant GHG reductions: Verdant Associates", 2024-08-06. https://utilitydive.com/news/california-self-generation-incentive-program-sgip-energy-storage-ghg-emission-reductions/723499 ; CPUC SGIP evaluations https://www.cpuc.ca.gov/industries-and-topics/electrical-energy/demand-side-management/self-generation-incentive-program/self-generation-incentive-program-evaluation-reports (not read)
- Tierra Climate ERCOT storage-emissions study (2024) — search snippet only.
- SEIA/Wood Mackenzie, *US Solar Market Insight 2022 Year in Review* (https://www.seia.org/research-resources/solar-market-insight-report-2022-year-review) and *2023 Year in Review* (https://www.seia.org/research-resources/solar-market-insight-report-2023-year-review) — figures from search summaries of SEIA pages and the press release.
- NADA 2021 sales analysis (https://www.nada.org/2022/01/11/nada-issues-analysis-of-2021-auto-sales-2022-sales-forecast); S&P Global Mobility / IHS Markit vehicle age (via news coverage) — search snippets.
- Cox Automotive, Q4 2025 EV sales. https://www.coxautoinc.com/insights-hub/q4-2025-ev-sales/ — search snippet.
- ICCT, EU heavy-duty LCA, Feb 2023. https://theicct.org/battery-electric-trucks-emit-63-less-ghg-emissions-than-diesel/ ; PNNL/ANL MHDV cradle-to-grave (2026) https://www.pnnl.gov/publications/cradle-grave-lifecycle-analysis-us-medium-and-heavy-duty-vehicle-fuel-pathways — not read.

## Verification

- Checked the ICCT MY2030 inputs against the brief's text: ICE and BEV sedan efficiency improve slightly and HEV
  efficiency falls (50 to 48 mpg), which matches the row reading. Grid 161/116 g/kWh and mileages are quoted directly.
- Derived lifecycle reductions agree with ICCT's: SUV ICE about 81 t + ~8 t glider vs BEV about 17 t + glider gives
  about 75-77%.
- Model segment shares are recomputed from `config/portfolio/pilot_us/battery_chain.yml` lines 10-11.
- Not verified against primary sources: SGIP numbers (secondary), Hittinger & Azevedo range (secondary), and the chip
  shortage, Cox and SEIA figures (search summaries).

## Verification

Independent adversarial check, 2026-12-12. Per-parameter verdicts are in `deployment_emissions_verification.csv`.

**What was re-derived**
- The ICCT Jul-2024 PDF was re-downloaded and its text extracted with pypdf. The quoted inputs match the primary text:
  - Table 1, MY2030: ICE 36/27 mpg, HEV 48/39 mpg, BEV 0.25/0.31 kWh/mi.
  - Table 3: BEV 80/97 kWh in 2030 and 85/98 kWh in 2024.
  - Grid: 161 (STEPS) and 116 (APS) g CO2e/kWh.
  - Lifetime mileage: about 195,000 mi (sedan) and 209,000 mi (SUV).
  - Lifecycle cuts: -75% (sedan) and -77% (SUV), with 71% for the MY2024 SUV.
  - ICCT also says battery g/kWh falls 15% from 2024 to 2030. That supports a 2030 value below the 2024-implied
    ~54-65 kg/kWh, so 65 is conservative.
- `_work/deployment_emissions_calc.py` was rerun and reproduces every figure in the note. Results: sedan 0.547,
  SUV 0.665, 40/60 mix 0.618, effective shares 0.393, 0.625, 0.207 and 0.500, and segment shares from
  `battery_chain.yml`.
- Units check out. The value is lifetime t per kWh of pack, so 0.60 t/kWh = 0.60 Mt per GWh. E10 comes to
  10.49 kg CO2e/gal, consistent with the 8.89 kg tailpipe gasoline factor plus upstream.
- Cross-check: with an equal glider of 6-10 t, the rebuild implies a 71-74% SUV lifecycle cut against ICCT's 77%. The
  rebuild therefore understates avoided emissions slightly, and 0.60 is conservative, not inflated.

**Problems found**
1. **The storage low bound does not match its cited tail.** The note says Hittinger & Azevedo (2015) "sets the
   negative tail". On the note's own arithmetic that study gives -0.39 to -1.53 t/kWh over 15 years, yet the low is
   -0.20. Fix one of these:
   - widen the low to about -0.40, or
   - state that H&A (a 2010s coal-marginal grid) is excluded and the -0.20 low represents 2030s MISO/PJM price-only
     dispatch [J].

   Two other storage caveats:
   - I could not confirm the 104-407 kg/MWh range in a primary source either. The search confirms only the sign of
     the finding.
   - SGIP 9.8 kg/kWh-yr is confirmed by two secondary sources (Utility Dive; a summary of the Verdant 2021-22
     evaluation), but it is behind-the-meter storage, mostly residential and solar-paired. The WattTime battery is also
     solar-paired. Both lean toward the clean end for utility-scale standalone storage.
2. **The weighted LFP range is not the stated corner combination.** Combining the share bounds with the per-kWh bounds,
   as the CSV says it does, gives -0.15 to 0.68 (0.71 with the LFP-pack value), not -0.05 to 0.65. The central 0.27 is
   correct.
3. **The solar analogue numbers are inconsistent.** SEIA/Wood Mackenzie confirm 22.5 GWdc of utility-scale solar in
   2023, up 77% and nearly 10 GWdc more than 2022. That implies about 12.5-12.7 GWdc in 2022, not 11.8. The "-31% in
   2022" figure was not confirmed in this check. The conclusion (mostly deferral) does not change.
4. **The Cox EV-share evidence is biased toward loss.** Q3-2025 sales were inflated by buyers pulling purchases
   forward before the 30-Sep-2025 credit expiry. Part of the 10.5% to 5.8% drop is timing, not substitution to ICE, so
   it overstates how much demand is lost. The evidence is a search snippet in any case. The lost shares remain pure
   judgement.
5. **The LFP-pack case (0.75) depends on the denominator.** It holds lifetime miles fixed for a shorter-range vehicle
   and trims SUV use from 0.31 to 0.30 kWh/mi without a source. At 0.31 kWh/mi the result is unchanged (0.889). Use
   0.75 only if the model maps LFP EV GWh to more, smaller-pack vehicles. Otherwise it double-counts against the
   0.60 central.
6. **Risk of double counting across stages.** Avoided emissions belong only to delivered cells. Do not credit them
   again to the cathode, pCAM, anode or lithium plants that feed those cells. In a cutoff, credit is due only to cell
   GWh that the binding upstream stage makes possible, counted once per GWh. The note implies this (dGWh_seg is "cells
   delivered") but does not say it outright.

**Licence check.** The note, the parameter CSV and the calc script were searched for "Rhodium" and "TAF". These
appear only in method and licence statements, with no TAF numbers. All numeric inputs trace to ICCT, WattTime,
SGIP/Verdant, Craig et al., H&A, SEIA, NADA and Cox.

Sources for this check (accessed 2026-12-12):
- ICCT PDF (as above, full text extracted).
- https://www.seia.org/research-resources/solar-market-insight-report-2023-year-review (search summary).
- https://utilitydive.com/news/california-self-generation-incentive-program-sgip-energy-storage-ghg-emission-reductions/723499 (search summary).
- https://www.scientificamerican.com/blog/plugged-in/study-indicates-bulk-energy-storage-would-increase-total-u-s-electricity-system-emissions/ (search summary, sign only).
