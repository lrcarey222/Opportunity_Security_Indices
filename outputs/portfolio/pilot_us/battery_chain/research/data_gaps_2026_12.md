# Data gaps: NMC cell plant, Canadian partner supply, LFP and storage demand (2026-12-16)

Parameters (checked): `data_gaps_2026_12_parameters.csv`. Tags: [S] sourced, [D] derived, [J] judgement.

## Adversarial check (final)

## Adversarial check of three research notes: NMC cells, Canada partner, LFP demand (2026-12-16)

Scope: the user asked to "start on 2, competitiveness with a 10% margin". Below I re-check the three notes the workflow handed me, against the cited sources and against the repo files (config, pipeline_plants.csv, naatbatt_*, lithium_ownership.md). I edited no repo files.

### 1. NMC cells (`cells_nmc_us`)
**What changed**
- **China landed price is too low. Corrected to $94/kWh (82-112), up from $88.**
  - The note used TrendForce's NCM pouch price of CNY 0.50/Wh for Nov 2025, published 2025-12-15. The article does not say whether that price includes VAT. Prismatic cells were CNY 0.48.
  - SNE Research (release 2026-04-13, prices "as of 2025") says Korean NCx cells cost 20-30% more than Chinese NCx prismatic. Korean prismatic is $99.8, so Chinese prismatic works out to about $77-83.
  - Ex-works China is therefore $60-83, and I take $70 as central. At the current 30.6% tariff plus $3 freight that lands at about $94. Under the pending 301 excess-capacity tariff (50.6%) it is about $108.
  - **Consequence:** a Chinese import is no cheaper than a Korean one at today's tariffs. The binding benchmark is the Korean landed price of about $95.
- **Capex central raised to $120m/GWh (80-150), from $110m.** The low Ultium figures (~$52m/GWh) are 2021 nominal prices. The builds that match a 2027 investment decision are De Soto ($125m) and HL-GA ($143m). Fixed opex scales with capex, so it becomes $60m/yr.
- **Recomputed cost** (capital recovery factor 0.135, utilization 0.70):

| Component | $/kWh |
|---|---|
| Capital charge | 23.1 |
| Fixed opex | 3.4 |
| Variable cost | 70 |
| **Levelized cost** | **96.6** |
| Price needed for a 10% margin | **106** |

  - The gap to the $95 Korean landed price is about $11 without 45X and about $6 with the 2030-start 45X value (about $5).
  - The plant clears the 10% margin only with a 2028 start (45X worth about $11) together with utilization of about 0.85, or with the excess-capacity tariff in place.
- **Demand room (this is the bigger issue).** `baseline.cells_nmc.pipeline_dom` is 224 GWh, which already exceeds the 182 GWh NMC demand; the config caps domestic share at 0.90. The pipeline also has Ultium Lordstown (C05) and Spring Hill (C06) paused or partly idle.
  - A new 25 GWh NMC plant would have no market in the central case.
  - Expect the MILP to build zero, and expect a CfD to pay out mostly to cover low utilization.
  - Treat `cells_nmc_us` as a scenario plant (high-EV or net-zero cases), not a central-case lever.

**Checks that held:** SNE prices of $93.2 pouch and $99.8 prismatic (the year is right). Units ($/GWh = $/kWh × 1e6). The capital-charge and fixed-opex arithmetic. Labour of about $5/kWh.

### 2. Canada partner supply
**Double counting with what the repo already has**
- **Ultium CAM Bécancour:** already inside `baseline.par.cam_nmc` (the 20-25 kt Canada slice), and it is also the template for `cathode_us` (config line 112). The Canada row must **replace** that slice, not add to it. Its start is still unconfirmed: the late-Oct 2026 date comes from a single Korea Herald report. Retagged S/J.
- **Nemaska:** `lithium_ownership.md` already counts Canadian supply at 14 kt (2030) and 28 kt (2035), against a Canadian need of 15/25. Any surplus already flows through the trusted pool behind `LI_ALLY_OFFTAKE`. Using us_bound 0.5 would count that lithium twice. Corrected: 2030 supply set to 14 (to match), and us_bound set to 0 inside the Canada lever.
- **NextStar cells:** the existing config already has partner LFP of 5 GWh and an NMC partner share of 0.05, about 9 GWh (naatbatt verification row PARTNER_CELLS). These are Canada values, so the new rows replace them.

**Status corrections**
- **EcoPro CAM Canada:** construction was paused in June 2025, after two halts in 2024. BlueOval SK, the intended offtaker, was dissolved in Dec 2025, and one report says Ford withdrew (unverified). Central cut from 10 kt to 0 (range 0-20).
- **NextStar NMC:** LGES is repositioning Windsor as an energy-storage (ESS) hub, and Stellantis's Canadian EV assembly has shrunk. My reading [J] is that Brampton's Compass moved to the US in 2025 (not re-verified). That means less NMC output, but a larger share of it goes to the US. Changed from 15 GWh at 0.4 US-bound to **10 GWh at 0.7**.
- **NextStar LFP:** 15 GWh at 0.75 US-bound (11 GWh to the US) is unsourced and double the prior 5 GWh. LGES now serves the US from its own US ESS lines: Holland, Lansing, Jeffersonville and Spring Hill. Corrected to **12 GWh at 0.6 US-bound, about 7 GWh to the US**.
- **Electra (cobalt):** the model has no cobalt stage, so this row is informational only.

### 3. LFP and storage demand
- **EV LFP share for 2030 cut from 0.20 to 0.15 (0.08-0.25).**
  - The note's "Ford Marshall 35 GWh" was superseded in 2024. It is now about 20 GWh (pipeline row C18, cells shipped Nov 2026).
  - Spring Hill's LFP lines were redirected to ESS, starting Q2 2026 ($70m conversion; Just Auto, 2026-03-18). An EV LFP volume there is unconfirmed.
  - Tesla Sparks (C03) and Ford Kentucky (C15) are ESS lines.
  - That leaves about 20 GWh of EV LFP capacity, plus perhaps Amplify's 21 GWh truck line, against a US share of about 5% in 2025.
- **Storage 2030 at 130 GWh confirmed.** pv magazine (2026-11-30) quotes SEIA/Benchmark's ">129 GWh" annual installs in 2030 and 708 GWh cumulative, both in GWh. The 708 GWh is stated to include behind-the-meter; the article does not give the scope of the annual 129 GWh.
- **Storage 2035 at 150 GWh** rests on a BNEF search snippet (in GW) multiplied by an assumed 4 h. That is fragile.
- **Duration field:** the config has no `duration_h` field, and the model works in GWh only. Duration is therefore informational unless the code is changed.

### What remains weak
- Whether the TrendForce China price includes VAT.
- The NextStar split between LFP and NMC.
- Whether Ultium CAM has actually started, and EcoPro's 2026 status.
- The source behind the 2035 storage figure.
- EV GWh of 220 for 2030: not re-tested after the 30D repeal, and likely high.
- The 45X start-year assumption, which decides whether the NMC plant clears the 10% margin.

Sources:
- SNE Research release 634 (2026-04-13): https://www.sneresearch.com/en/insight/release_view/634/page/0
- TrendForce via I-Connect007 (2025-12-15): https://iconnect007.com/article/148089/chinas-ev-cell-prices-rebound-modest-increase-expected-in-2026/148086/ein
- Spring Hill ESS conversion, Just Auto via Yahoo Finance (2026-03-18): https://finance.yahoo.com/news/lg-gm-lfp-ess-batteries-121648236.html
- EcoPro Bécancour pause (2025): https://constructionreviewonline.com/news/ecopro-halts-1-2-billion-quebec-battery-plant-as-tariffs-weigh-on-ev-market/
- S&P Global, second construction halt: https://autotechinsight.spglobal.com/news/5277539/ford-and-sk-ons-cathode-plant-in-canada-faces-second-construction-halt
- Ultium CAM start date, Korea Herald: https://www.koreaherald.com/article/10597156
- SEIA/Benchmark storage forecast, pv magazine USA (2026-11-30): https://pv-magazine-usa.com/2026/11/30/u-s-energy-storage-capacity-tops-200-gwh-as-third-quarter-installations-hit-14-3-gwh/

## Topic reports (before the check)

---

## P18: US LFP and storage demand drivers for 2030 and 2035

**Bottom line:** the model's current values mostly hold up. I recommend three changes:
- 2030 storage up slightly to 130 GWh.
- 2035 storage up to 150 GWh with a wider high case.
- Storage duration 3.5 h in 2030 and 4.0 h in 2035, instead of a flat 3.8 h.

The EV LFP shares of 0.20 and 0.30 stay, with a lower floor in 2035. Storage LFP stays at 0.95 in 2030 and drops to 0.92 in 2035 to allow for sodium-ion.

I did not modify any repo files. This extends `research/pcam_lfp.md` and `research/net_zero_demand.md`.

### New evidence (2026)
**Storage volumes**
- **SEIA/Benchmark ESMO Q4 2026**, via pv magazine USA, 30 Nov 2026 [S]:
  - Q3 2026 installs were 14.3 GWh, of which 12.2 GWh utility-scale.
  - Jan–Sep 2026 installs were 48.3 GWh, up 20% year on year.
  - Cumulative 2030 capacity was raised 3.7% to 708 GWh, and annual installs exceed 129 GWh in 2030.
  - Benchmark's utility-scale figure is above 110 GWh/yr in 2030 (SEIA ESMO summary snippet).
  - This confirms the 129 GWh figure the earlier note had only from a snippet.
- **Wood Mackenzie Q3 2026** [S]: 207 GW / 715 GWh cumulative by 2031. The Q2 edition had 655 GWh.
- **BNEF, Oct 2026**, via Utility Dive [S]:
  - 213.9 GW cumulative by 2030 and 434.4 GW by 2036.
  - 383 GW of additions over 2026–36, up 34% on May.
  - Data-centre storage: 4.9 GW / 7.4 GWh in 2026, reaching 36 GW / 66 GWh cumulative by 2036. That is about 1.5–1.8 h, so data centres pull average duration **down**, not up.
- **EIA (Aug and Nov 2026)** [S]:
  - 24.3 GW of utility batteries planned for 2026, 26 GW for 2027 and 14 GW for 2028. The 2028 figure is the usual drop-off in reported pipeline.
  - Fleet of 55.7 GW in Sep 2026, and a forecast of 91.7 GW by end-2027.

**Duration**
- 2025 actual: 51 GWh / 18.9 GW = **2.70 h** [S/D] (Wood Mackenzie, Mar 2026).
- Wood Mackenzie's 2031 fleet average is 715 / 207 = **3.45 h** [D]. That includes legacy short-duration plants. Implied 2026–31 additions run about 3.5–3.7 h [D, approximate base].
- Trend [J]: the CAISO and ERCOT shift to 4 h continues, offset by data-centre and ERCOT ancillary-service 1–2 h systems.

**EV LFP**
- IEA GEVO 2026 [S]: the US EV LFP share "almost halved" in 2025 from a low base, to about 5%. LFP is over 55% globally.
- US LFP EV capacity [S]:
  - Ford Marshall: 20 GWh initial, 35 GWh announced. First cells shipped in 2026.
  - GM Spring Hill: LFP conversion, production by end-2027.
  - Tesla Sparks: about 10 GWh LFP, aimed at storage, not EVs.
- About 35–45 GWh of LFP EV cells against 220 GWh of EV demand gives **0.16–0.20** in 2030 [D].
- Competing chemistry [S]: Ford and GM plan to commercialise LMR by 2030 (S&P Global Mobility). LMR competes with LFP for low-cost trucks and SUVs, which caps LFP's 2035 upside.
- Downside risk [J]: foreign-entity-of-concern rules on licensed Chinese technology (Ford's CATL licence).
- External views: McKinsey (undated) has North America near parity with NMC by 2030. S&P has NCM at 69% of North American output in 2030, which is consistent with LFP at about 0.2–0.3.

**Sodium-ion**
- Peak Energy [S]: a 4 GWh/yr Sacramento factory, shipping from Q1 2027, with more than 6 GWh committed to 2030. The Jupiter Power deal is up to 4.75 GWh over 2027–30.
- That is under 2% of 2030 storage [D]. No US sodium-ion share forecast exists.
- Behind-the-meter NMC is already small (Powerwall 3 and Enphase use LFP).

### Derivations [D]
- **2030 storage:**
  - BNEF has about 150 GW of additions over 2026–30 (about 30 GW/yr average, rising), so about 37 GW in 2030 [D/J].
  - 37 GW × 3.5 h = 130 GWh, consistent with SEIA's >129 GWh.
- **2035 storage:**
  - BNEF has (434.4 − 213.9) / 6 = 37 GW/yr over 2031–36.
  - 37–38 GW × 4.0 h = 150 GWh.
  - The 48E storage credit runs through the mid-2030s under P.L. 119-21, so there is no cliff before 2035.
- **Installs vs cell demand:**
  - Installed GWh understates cell GWh by about 5–15% because of oversizing, augmentation and the shipment-to-install lag [J].
  - I left this out of the central case, so treat the high case as covering it.
- **Model check:** 120 GWh at the model's 3.8 h is 31.6 GW. The recommended values are 37 GW × 3.5 h in 2030 and 38 GW × 4.0 h in 2035.

### Recommended values (`segments` format)
```yaml
segments:
  ev:      {gwh: {"2030": {low: 160, central: 220, high: 300, net_zero: 450}, "2035": {low: 200, central: 270, high: 380, net_zero: 1200}},
            lfp_share: {"2030": {default: 0.20, net_zero: 0.30}, "2035": {default: 0.30, net_zero: 0.45}}}  # [D/J] Ford 20-35 + GM Spring Hill ~35-45 GWh / 220; LMR caps 2035
  storage: {gwh: {"2030": {low: 95, central: 130, high: 165, net_zero: 160}, "2035": {low: 100, central: 150, high: 220, net_zero: 230}},
            lfp_share: {"2030": 0.95, "2035": 0.92},          # [S/J] sodium-ion <2% 2030, 3-8% 2035
            duration_h: {"2030": 3.5, "2035": 4.0}}            # [D/J] 2025 actual 2.70 h; WoodMac 2031 fleet 3.45 h
```
In the uncertainty block:
- `ev.lfp_share.2035`: low 0.15, mode 0.30, high 0.45 (was high 0.35).
- `storage.gwh.2030`: 95 / 130 / 165.
- `storage.gwh.2035`: 100 / 150 / 220.

The 2030 `net_zero` storage value of 160 GWh is now barely above the high case. Consider raising it to about 180 GWh (45 GW × 4 h) [J].

### Caveats
- I could not fetch the full SEIA/Benchmark and Wood Mackenzie reports (paywalled or 403). The Utility Dive BNEF numbers come from a search snippet, not the article text.
- BNEF gives GW only, so its GWh figures depend on the duration assumption.
- The end-2025 cumulative base is approximate (EIA utility-scale plus behind-the-meter), so the 3.6 h marginal-duration figure is rough.
- No US-specific 2035 EV LFP forecast was found. The EV shares remain judgements anchored on announced plant capacity.

### Sources
- SEIA ESMO Q4 2026: https://seia.org/research-resources/energy-storage-market-outlook-q4-2026/
- pv magazine USA, 30 Nov 2026: https://pv-magazine-usa.com/2026/11/30/u-s-energy-storage-capacity-tops-200-gwh-as-third-quarter-installations-hit-14-3-gwh/
- Wood Mackenzie 2025 installs (pv magazine, 25 Mar 2026): https://www.pv-magazine.com/2026/03/25/us-installs-record-18-9-gw-of-energy-storage-in-2025/
- Wood Mackenzie forecasts (energy-storage.news): https://www.energy-storage.news/us-energy-storage-installations-will-quadruple-by-2031-wood-mackenzie-forecasts/
- BNEF via Utility Dive, Oct 2026: https://www.utilitydive.com/news/bnef-ups-us-energy-storage-deployment-forecast-by-30/872870
- EIA Today in Energy 67925 (Aug 2026): https://www.eia.gov/todayinenergy/detail.php?id=67925
- EIA Today in Energy 67205 (Feb 2026): https://www.eia.gov/todayinenergy/detail.php?id=67205
- EIA fleet growth (pv magazine, 30 Nov 2026): https://pv-magazine.com/2026/11/30/us-battery-fleet-grows-49-with-18-2-gw-added-in-12-months-says-eia
- IEA GEVO 2026, EV batteries: https://www.iea.org/reports/global-ev-outlook-2026/electric-vehicle-batteries
- Ford, GM and Tesla LFP plans: https://eepower.com/news/gm-ford-and-tesla-make-a-leap-to-lfp-battery-production/
- GM LFP confirmation: https://wardsauto.com/industry/gm-confirms-lfp-batteries-marking-shift-in-ev-strategy
- S&P Global Mobility, LFP market: https://autotechinsight.spglobal.com/news/5273801/shifting-dynamics-in-the-lfp-market-
- Peak Energy / Jupiter Power: https://www.energy-storage.news/us-sodium-ion-startup-peak-energy-deploying-720mwh-bess-for-jupiter-power-with-4gwh-under-reservation/
- Peak Energy factory: https://www.pv-magazine-india.com/2026/07/15/peak-energy-to-build-4-gwh-grid-scale-sodium-ion-bess-factory-in-california/

---

## Domestic NMC/NCA EV cell plant (proposed `plants.cells_nmc_us`, 25 GWh/yr)

I read the config, BATTERY_CHAIN.md, jobs.md, pipeline.md and price_deployment_*. I took the 45X schedule, the tariffs and the China NMC price (65 [J]) from the config, so this note only adds what was missing. No repo files were changed.

### Capex: US 2021-26 announced projects
| Project | $bn | GWh | $m/GWh | Tag |
|---|---|---|---|---|
| Ultium Spring Hill (2021; +$275m in 2022) | 2.58 | ~50 | ~52 | [S] tn.gov 2021-04-16, 2022-12-02 |
| Ultium Lansing | 2.6 | ~50 | ~52 | [S] GM IR |
| Panasonic De Soto (opened Jul 2025) | 4.0 | 32 | 125 | [S] Panasonic 2025-07-14 |
| HL-GA Hyundai-LGES | 4.3 | 30 | 143 | [S] Georgia Gov / Bloomberg 2023-05-26 |
| StarPlus Kokomo, LPO $7.54bn loan (Dec 2024) | loan | 67 | 112 (loan only) | [S] DOE LPO |
| BlueOval SK, LPO $9.63bn loan | loan | >120 | ~80 (loan only) | [S] DOE LPO |
| Toyota NC (2025) | 13.9 | 30 | 463 | [S] Toyota pressroom; excluded (packs, HEV, site) |

The Ultium plants were priced in 2021-22, before construction inflation. LPO loans cover only part of a project, so the loan-only figures understate total capex. **Central $110m/GWh [D]**, range 70-150.

### Other plant parameters
- **Build years: 3 [D].** Lordstown took about 2 years. De Soto took 2.7 years (Nov 2022 to Jul 2025). HL-GA slipped to 2026.
- **Life: 15 [J].**
- **Utilization: 0.70 [D/J].** The Korean makers' 2026 averages were LGES 57% for Q1-Q3 and SK On 36%, and EV lines are being switched to storage (ESS). A new plant with a committed offtaker should do better, but that is judgement.
- **Variable cost ex-capex: US $70/kWh [D/J].** Materials are about $57/kWh: NMC CAM about $40 (from the $25k/t Benchmark figure in research), plus anode, electrolyte, separator and foil. Labour is about $5/kWh (60 jobs/GWh x $85k / 0.7). Energy and scrap add about $8.
  - Korea: about $62/kWh.
  - China: about $50/kWh. TrendForce put Chinese NCM pouch cells at CNY 0.50/Wh in Nov 2025, about $62/kWh ex-VAT (2025-12-15).
- **Fixed opex: 2% of capex [J].** The LFP plant in the config uses 1.5%. I went higher for NMC's larger QA and R&D overhead.
- **Market prices:**
  - Korean NCx pouch: $93.2/kWh; prismatic: $99.8 (SNE Research 2025 prices) [S].
  - Landed in the US (+3.4% MFN + about $3 freight): about $99. Central plant price **$95 [D]**, range 80-110.
  - Chinese NMC: ex-works $62-70. Landed at the 30.6% effective EV-cell tariff: about $88 [D].
  - BNEF (2026-12-01): global pack average $117, up 5%; North America $145, up 16%. In 2025 NMC packs were $128 vs $81 for LFP [S].
- **Price volatility: price_cv 0.20 [J].** Ni, Co and Li pass through, and cell prices swung about ±20% in 2022-25. That is less than LFP's 0.25, because Korean cell supply contracts are indexed to metal prices.
- **45X: $35/kWh at 100% to 2029, then 75/50/25%, nothing from 2033 [S, current_law.md].**
  - With a 3-year build from a 2027 FID, first output is around 2030. That leaves about 1.75 full-year equivalents, worth roughly $5/kWh levelized [D].
  - The plant must meet the prohibited-foreign-entity material-assistance test (60% in 2026, 85% from 2030). Korean or Japanese CAM passes. Chinese graphite anode (about 8-10% of cost) is the binding item [J].
  - In 2026, LGES's AMPC (45X) credits were larger than its whole operating profit in Q2 (KRW 241bn credit vs KRW 113bn profit, Korea Times 2026-07-07) [S].
- **Jobs: 60 per GWh/yr [D], range 30-125.**
  - ICCT 2024: 50/GWh for cells-only plants.
  - Panasonic announced 4,000 jobs at 32 GWh (125/GWh). Spring Hill had about 1,200 staff at about 50 GWh (24/GWh) [S].
  - That gives about 1,500 jobs per 25 GWh plant, before the realisation factor of 0.75.

### Competitiveness at a 10% margin [D]
Assumptions: WACC 10.5% (50% debt at 8%, 50% equity at 13%), 15-year life, CRF 0.135, utilization 0.70.

| Cost component | $/kWh |
|---|---|
| Capital charge | 21.2 |
| Fixed opex | 3.1 |
| Variable cost | 70 |
| **Levelized cost (LCOP)** | **~94** |
| Required price at LCOP x 1.10 | ~104 |

- **Against the $95 Korean landed price:** the gap is about $9/kWh without 45X and about $4 with 45X from a 2030 start. With 45X from a 2028 start (worth about $11/kWh levelized), the plant clears the 10% margin.
- **Against the ~$88 Chinese landed price:** the gap is $16/kWh, or about $11 with 45X.
- **Break-even capex at a 10% margin and $95 price, no 45X:** about $70m/GWh, which is the Ultium-era cost and not a 2026 build.

The scenario that keeps the US plant competitive is low capex, utilization of 0.85 or more, and 45X. The scenario that breaks it is HL-GA-level capex ($143m/GWh) with 0.5 utilization, which gives an LCOP of about $115.

### Is a CfD-style support realistic?
Partly [J].
- **How US NMC cells are bought today:** mostly from OEM-cell maker JVs (Ultium, StarPlus, HL-GA, formerly BlueOval SK) under captive offtake. Cells are OEM-qualified, cost-plus, metal-indexed products with no traded spot price.
- **OEMs are backing away:**
  - Ford and SK On dissolved BlueOval SK in Dec 2025. Ford took the Kentucky plants, SK On took Tennessee, and supply contracts continue [S, TechCrunch 2025-12-11].
  - StarPlus and Ultium lines have been converted to ESS cells [S, Korean press, 2026].
- **Why a plain price CfD fits poorly:** a two-sided CfD needs a reference price. The workable reference is a published China NCM pouch assessment plus tariff (TrendForce/SMM/Benchmark), and that basis risk sits with the producer.
- **What is more realistic:**
  - a volume backstop or take-or-pay top-up with an OEM co-signing;
  - an LPO loan with an OEM sponsor guarantee, as for StarPlus and BlueOval SK;
  - a per-kWh production payment that extends 45X beyond 2032.
- **For the model:** set up `CELLN_DOM_CFD` with a strike of about $104 (LCOP + 10%) against the Korean-landed reference. Expect a small payout per kWh, but a high chance that the plant runs at low utilization.

### Parameter table (config units: $ per plant-year / per GWh; capacity 25 GWh)
| parameter | central | low | high | unit | source | tag |
|---|---|---|---|---|---|---|
| capacity | 25 | 20 | 30 | GWh/yr | typical US NMC plant 30-50 GWh | J |
| capex | 2750000000 | 1750000000 | 3750000000 | $ (110/70/150 $m per GWh) | Ultium, Panasonic, HL-GA, LPO | D |
| build_years | 3 | 2 | 4 | yr | Lordstown, De Soto, HL-GA | D |
| life | 15 | 12 | 20 | yr | cells_lfp_us analog | J |
| utilization | 0.70 | 0.50 | 0.90 | share | LGES 57%, SK On 36% (2026) | D/J |
| var_cost | 70000000 | 62000000 | 80000000 | $/GWh | bottom-up; SNE, TrendForce | D/J |
| fixed_opex | 55000000 | 35000000 | 75000000 | $/yr | 2% capex | J |
| price | 95000000 | 80000000 | 110000000 | $/GWh | SNE 2025 KR pouch $93 + MFN + freight | D |
| price_cv | 0.20 | 0.15 | 0.30 | - | metal pass-through | J |
| china_landed_nmc | 88 | 80 | 98 | $/kWh | TrendForce Nov 2025 x 1.306 + 3 | D |
| 45X | 35 | 0 | 35 | $/kWh (phase-down) | P.L. 119-21 | S |
| jobs per GWh | 60 | 30 | 125 | jobs/GWh/yr | ICCT 2024; Panasonic; Ultium | D |
| CfD strike | 104 | 95 | 115 | $/kWh | LCOP x 1.10 | D |

Caveats: the Korean and Chinese prices come from different sources and years (SNE 2025, TrendForce Nov 2025). The C2ES Apr 2026 PDF did not extract, so I could not get its cell capex ratios. Toyota NC is excluded from the capex range.

### Sources
- https://www.energy.gov/lpo/articles/lpo-announces-754-billion-loan-starplus-energy-construct-lithium-ion-battery-factories
- https://www.energy.gov/edf/articles/doe-announces-963-billion-loan-blueoval-sk-further-expand-us-manufacturing-electric
- https://www.tn.gov/ecd/news/2021/4/16/governor-lee--commissioner-rolfe-announce-general-motors-and-lg-energy-solution-to-invest--2-3-billion-to-build-ultium-cells-manufacturing-plant-in-spring-hill.html
- https://news.panasonic.com/uploads/tmg_block_page_image/file/33906/en250714-6-1.pdf
- https://fortune.com/2023/05/26/hyundai-lg-build-new-43-billion-ev-battery-plant-georgia/
- https://pressroom.toyota.com/toyota-charges-into-u-s-battery-manufacturing/
- https://www.sneresearch.com/en/insight/release_view/634/page/0
- https://iconnect007.com/article/148089/chinas-ev-cell-prices-rebound-modest-increase-expected-in-2026/148086/ein
- https://about.bnef.com/insights/clean-transport/battery-pack-prices-rise-5-to-117-per-kilowatt-hour-as-storage-demand-and-policy-changes-push-up-costs-bloombergnef/
- https://www.koreatimes.co.kr/business/companies/20260707/lg-energy-q2-operating-profit-plunges-77-on-ev-slowdown
- https://www.mt.co.kr/en/industry/2026/11/20/2026112014354645196
- https://techcrunch.com/2025/12/11/ford-and-sk-on-are-ending-their-u-s-battery-joint-venture/
- https://theicct.org/wp-content/uploads/2024/12/ID-255-–-Battery-jobs_working-paper_final.pdf

---

## Canadian partner supply to the US, by stage (as of 16 Dec 2026)

Note on scope: the user's relayed request reads "Start on 2, competitiveness with a 10% margin". The research task computed for this step is the Canada partner lever, so that is what I did. I made no repo edits.

**What the repo already has.** `baseline.par.cam_nmc` already counts 20–25 kt of Canadian cathode (CAM) from Bécancour, so the Canada CAM rows below should replace that slice rather than add to it. `china_content.md` finds Canada's battery-input imports come mostly from the US. `naatbatt.md` already proposes this lever as backlog item P20.

### Status by plant
- **NextStar Windsor (cells, now 100% LGES).** LGES bought Stellantis's 49% for $100, announced 6 Feb 2026. Stellantis stays a customer, and the plant is being repositioned as LGES's North American energy-storage hub. Nameplate is 49.5 GWh. Commercial cell output began in Nov 2025, the LFP storage line also started in Nov 2025, and a pack line was added in Jun 2026. The LFP split of capacity is not disclosed. LGES targets more than 30 GWh of storage capacity across North America by end-2026. [S] stellantis.com 2026-02-06; koreaherald.com/article/10671585; ess-news.com/?p=7264; ctvnews.ca (Jun 2026).
  - **Chinese inputs:** LGES LFP lines buy Chinese LFP cathode, and its NMC lines use Korean cathode with Chinese precursor and lithium. So the same shares as Korean partner cells apply (cells_lfp_cam 0.90, cells_nmc_cam 0.70). [J]
  - **Where output goes:** the US is the storage market and Ontario's is small, so most LFP output is US-bound. NMC cells feed Stellantis Windsor/Brampton (Canada) and US plants. [J]
- **PowerCo St. Thomas (cells).** Up to 90 GWh at full build. Start of production slipped from 2027 to 2029 (announced 25 Sep 2026, EllisDon named general contractor). Phase 1 is not stated; Salzgitter's template is a 20 GWh first stage. [S] electrive.com/2026/09/25; ctvnews.ca. Phase 1 = 20 GWh is [D].
  - **Chinese link:** VW holds about 25% of Gotion, and Salzgitter is Gotion-linked, so there is a FEOC/licensing risk. [J]
- **Honda Alliston:** Honda's own plant, with POSCO Future M as the cathode partner (not LGES). Suspended indefinitely in May 2026. Set to 0. [S] globalnews.ca/news/11849146.
- **Northvolt Six (Québec):** Québec stopped funding in Sep 2025, the parent is bankrupt, and its stake is written off. Set to 0. [S] cbc.ca/1.7626327.
- **Ultium CAM Bécancour (NMC cathode; POSCO Future M 85% / GM 15%).** Phase 1 is 20 kt of high-nickel cathode, scheduled to start late Oct 2026, with all output going to Ultium Cells (US). Phase 2 is paused and Vale cancelled its nickel sulphate plant. A start has not been confirmed. [S] koreaherald.com/article/10597156; gm.ca/ultium-cam; globalnews.ca/news/11481077.
- **EcoPro CAM Canada, Bécancour (45 kt; Ford/SK On).** The 1H-2026 target has no 2026 confirmation. **BASF Bécancour:** paused. **Umicore Loyalist:** halted (pipeline.md). All [J].
- **Nemaska Bécancour (lithium hydroxide; Rio Tinto 53.9% / Québec 46.1%).** 28 kt/yr LCE. Construction is more than 70% complete but was slowed during 2026; first production is still guided for 2028. Feed is its own Whabouchi spodumene, so Chinese input is about 0. [S] riotinto.com 2026 releases (Feb, 13 Mar).
- **Vianode Via Two, St. Thomas (synthetic graphite).** C$3.2bn, 150 kt/yr at full build, with operations starting 2028. Supplies GM from 2027 (early volumes from Norway). [S] electrive.com 2025-11-03; bnnbloomberg 2025-11-20.
  - **Feedstock:** not disclosed. Needle coke is scarce outside China and an ex-China deficit is expected (Benchmark, Argus), so Chinese or China-linked coke dependence is [J] 0.4.
- **NMG Bécancour (natural graphite anode material).** First stage is 13 kt/yr for Panasonic, on a brownfield site bought Feb 2026. The H2-2026 investment decision is unconfirmed; the Matawinie mine reached its decision in May 2026 (106 kt/yr concentrate). GM ended its supply deal on 30 Nov 2025. [S] businesswire 2026-02-25; pm.gc.ca 2026-05-19.
- **Electra cobalt sulphate refinery (Temiskaming).** 5.12 kt/yr contained cobalt (up to 6.5 kt). Partial commissioning Q4 2026, commercial production Q4 2027. Feed is Glencore hydroxide, so Chinese input is about 0. [S] miningweekly 2026-09-04; sustainablebiz.ca.

### Trade treatment, Dec 2026
- **What applies now:**
  - IEEPA tariffs were struck down in Feb 2026.
  - The Section 301 tariff of 10% exempts USMCA-compliant goods.
  - Section 232 tariffs on steel, aluminium and copper apply to Canada. Auto parts are exempt if USMCA-compliant.
  - Section 338 tariffs of 50% (from Aug 2026) and import bans (from 29 Sep: alcohol, dairy, motorcycles) cover about US$20bn of goods. They do not exempt USMCA goods, but batteries and battery inputs are not listed.
  - [S] CRS IF12595, 16 Sep 2026.
- **New risk:** Commerce opened a Section 232 investigation into batteries, storage systems, anodes, cathodes, electrolytes and cells on 11 Dec 2026. No USMCA carve-out has been stated. [S] cp24.com 2026-12-11.
- **USMCA:** in Jul 2026 the US declined to renew, and as of 13 Dec talks are stalled on autos, steel and aluminium. [S] bnnbloomberg 2026-12-13.
- **Rules of origin:** USMCA-compliant Canadian cells most likely enter duty-free today even with Chinese cathode, because tariff-shift rules apply. This is [J]; I did not check the HTS 8507.60 rule.
- **Volume:** Canada supplied 3.5% of US lithium-ion battery imports in H1 2026 (China 64%). [S] S&P Global, 24 Aug 2026.

### Crisis survival judgement
In a China-supply crisis Canada is more aligned and physically closer than Korea or Japan: no shipping risk, integrated plants, and DPA eligibility. The 2026 record, though, shows the risk sits in US–Canada politics: Section 338 tariffs and bans, retaliation of C$27.6bn, and a non-renewed USMCA.

My recommendation [J]: Canada 0.85 (0.60–0.95) against 0.90 for Korea/Japan. The discount is political rather than logistical. Within that, stage risk varies: cells (Chinese cathode) are fragile, while lithium, cobalt and NMG graphite are robust.

### Parameter table

| parameter | central | low | high | unit | source | tag |
|---|---|---|---|---|---|---|
| can.cells_lfp (NextStar) 2030 | 15 | 8 | 25 | GWh/yr | 49.5 nameplate; LFP share undisclosed | J |
| can.cells_lfp us_bound | 0.75 | 0.5 | 0.9 | share | storage market in US | J |
| can.cells_nmc (NextStar) 2030 | 15 | 8 | 30 | GWh/yr | Stellantis offtake | J |
| can.cells_nmc us_bound | 0.4 | 0.2 | 0.7 | share | Canadian assembly | J |
| can.cells (PowerCo) 2030 / 2035 | 5 / 20 | 0 / 0 | 15 / 40 | GWh/yr | SOP 2029; phase 1 about 20 | S/D |
| can.cells us_bound (PowerCo) | 0.6 | 0.3 | 0.9 | share | VW Chattanooga + Canada | J |
| can.cells (Honda, Northvolt) | 0 | 0 | 0 | GWh/yr | suspended / cancelled | S |
| can.cam_nmc (Ultium CAM) 2030 | 18 | 10 | 20 | kt/yr | phase 1 20 kt | S/J |
| can.cam_nmc us_bound (Ultium) | 1.0 | 0.9 | 1.0 | share | offtake to Ultium Cells | S |
| can.cam_nmc (EcoPro) 2030 | 10 | 0 | 40 | kt/yr | 45 kt, status unverified | J |
| can.lithium (Nemaska) 2030 / 2035 | 20 / 28 | 8 / 20 | 28 / 28 | kt LCE | 28 kt, first production 2028 | S/J |
| can.lithium us_bound | 0.5 | 0.3 | 0.8 | share | offtake undisclosed | J |
| can.aam synthetic (Vianode) 2030 | 15 | 5 | 30 | kt/yr | 150 kt full; start 2028 | J |
| can.aam natural (NMG) 2030 | 6 | 0 | 13 | kt/yr | 13 kt, decision pending | S/J |
| can.aam us_bound | 0.9 | 0.7 | 1.0 | share | GM / Panasonic US | J |
| can.cobalt (Electra) 2030 | 5 | 2 | 6.5 | kt Co | 5.12–6.5 kt | S |
| can_china_share.cells_lfp_cam | 0.90 | 0.75 | 1.0 | share | LGES sourcing | J |
| can_china_share.cells_nmc_cam | 0.70 | 0.55 | 0.85 | share | same as KOR | J |
| can_china_share.aam_vianode | 0.4 | 0.2 | 0.7 | share | coke unknown | J |
| can_china_share.li / co / nmg | 0.05 | 0 | 0.15 | share | Whabouchi / Glencore / Matawinie | J |
| crisis_survival_canada | 0.85 | 0.60 | 0.95 | share | CRS Sep 2026; 232 probe | J |
| tariff_canada_battery (232 scenario) | 0 | 0 | 0.25 | ad valorem | 232 battery probe 11 Dec 2026 | J |

### Open gaps
- The NextStar LFP/NMC split.
- PowerCo phase 1 size.
- Vianode's coke source.
- Whether EcoPro Bécancour is operating.
- Whether NMG has reached its investment decision.
- Whether Ultium CAM actually started.

None of these was confirmed after Oct 2026.
