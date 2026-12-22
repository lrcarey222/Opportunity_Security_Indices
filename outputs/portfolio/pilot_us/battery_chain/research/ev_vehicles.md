# Research note: EV vehicle assembly stage (LDV + MHDV) for the US battery-chain portfolio model

Date 2026-12-18. Lane: EV vehicle assembly. Tags: [S] sourced, [D] derived (arithmetic shown), [J] judgement. "Snippet" means I read the figure in a search-engine summary or press coverage, not in the primary document. Nothing here comes from Rhodium TAF. I wrote no files.

## Bottom line for model design
- **US BEV assembly is about 1 million vehicles a year, roughly 90 GWh of packs.** That is about 2025 production [D, below]. US assembly is a smaller, more fragile customer for the cell stage than the 220 GWh 2030 EV demand assumption implies. The current run-rate is about 95 GWh/yr [D: Q3 2026 sales 262,649 × 4 × 90 kWh].
- **The 220 GWh 2030 central is consistent with BNEF EVO 2026.** [D: 17% × ~16M LDV sales = 2.7M EVs. Assume 85% BEV at 90 kWh and 15% PHEV at 20 kWh: 2.7M × (0.85×90 + 0.15×20) = 2.7M × 79.5 kWh ≈ 215 GWh.] This holds only if those EVs are made in the US or use US cells. Imports currently cover about 34-40% of US BEV sales.
- **Assembly has little direct China dependence.** A China cutoff mainly hits assembly through cells and materials already in the model. Two direct links stand out:
  - GM's Fairfax Bolt runs on imported CATL LFP cells. The line is due to end around 15 Jan 2027 [S snippet].
  - Ford's Louisville 2027 truck uses LFP cells from Marshall, built under a CATL licence.
  - Other exposures (magnets, power electronics, connected-vehicle hardware) are not in my lane. They are listed as gaps.
- **The binding constraint on US EV assembly now is demand and policy, not supply.**
  - Federal credits ended 30 Sep 2025.
  - OEMs have taken about $70bn of write-downs and switched assembly plants to ICE or hybrid.
  - A "keep US EV assembly running" policy option is closer to a demand or offtake instrument than a capex grant.
- **Chinese finished EVs are effectively shut out.** The 301 duty of 100% and the 232 duty of 25% apply now. The BIS connected-vehicle rule's software ban starts with MY2027. The trade module should treat finished Chinese LDVs as zero supply, not as a price-elastic source.

## 1. US EV assembly
**Sales and production**
- BEV sales [S, Cox/KBB]:
  - 2024: 1.30M.
  - 2025: about 1.28M (7.8% share).
  - Q3 2025: 365,830 (record, pull-forward before credits ended).
  - Q4 2025: 234,171.
  - Q3 2026: 262,649 (6.4% share; −39.5% y/y).
- EIA [S] (https://www.eia.gov/todayinenergy/detail.php?id=68325, 19 Oct 2026):
  - BEV share of LDV sales: 10% in 3Q25, 6% in 3Q26.
  - PHEV share: 1.8% in 3Q25, 0.7% in 3Q26.
  - Hybrid share: 16% in 3Q26.
- US BEV production is not published by any open source. I derived it from Comtrade units in the repo's `data/raw/comtrade_bulk` (HS6 870380, US reporter, world partner, quantities flagged as estimated):
  - 2024 [D]: 1.30M sales − 471,904 imports + 107,196 exports ≈ 0.94M.
  - 2025 [D]: imports for Jan-Oct were 362,760 and exports 107,416. Annualised (×1.2) that is 435k and 129k. 1.28M − 435k + 129k ≈ 0.97M. This ignores inventory change; Q4 stock build makes it uncertain by roughly ±100k [J].
  - Cross-check: 435k / 1.28M = 34% import share. IEA says "nearly 40%" [S snippet, GEVO 2026 manufacturing chapter, which returned 403].
  - IEA also says North American EV production rose 10% in 2025, led by Korean OEMs moving to US production [S snippet].

**Main assembly plants and status**
- **Tesla**
  - Fremont: Model S/X ended May 2026; the line is being converted to Optimus [S snippet, TechCrunch/Wikipedia]. Model 3/Y continue.
  - Austin: Model Y and Cybertruck.
  - Tesla Semi (Nevada): volume production since late Sep 2026. Installed capacity is 25,000/yr per Tesla's Q3 report, versus "50,000" in press [S snippet, FreightWaves/Electrek].
- **GM**
  - Factory Zero: cut to one shift; layoffs of 1,200 (Jan 2026) and 1,300 (Mar-Apr 2026) [S snippet].
  - Spring Hill: Lyriq and Vistiq.
  - Orion: switched to ICE.
  - Fairfax: Bolt started 12 Nov 2025 and ends about 15 Jan 2027. The planned run is about 35k against 150k capacity [S snippet, auto123/Electrek]. Equinox ICE follows in 2027.
  - Ramos Arizpe (Mexico): Equinox EV and Blazer EV.
- **Ford**
  - F-150 Lightning (Rouge) cancelled Dec 2025, with a $19.5bn write-down [S snippet].
  - BlueOval City (TN): $2.8bn EV-truck assembly scrapped; the site goes to gas trucks [S, WRI].
  - Louisville: about $2bn retool and 2,200 hourly jobs for a ~$30k midsize EV pickup in 2027 [S, Ford "From the Road" Aug 2025; NBC].
  - Mustang Mach-E is built in Mexico.
- **Hyundai/Kia**
  - Metaplant GA (Ioniq 5, Ioniq 9): capacity target 500k by 2028-2031, with hybrids being added [S snippet, AJC].
  - Kia West Point.
- **Others**
  - VW Chattanooga: ID.4 ended mid-April 2026; the line moves to the gas Atlas [S snippet, TheStreet].
  - Nissan Canton: EV plans dropped [S snippet].
  - Honda: cancelled the 0 SUV, 0 Saloon and RSX [S snippet].
  - Stellantis: Ram REV converted to a range-extender; $26bn write-down [S snippet].
  - Rivian: Normal IL operating. Georgia plant has a DOE loan of $6.57bn for up to 400k vehicles [S, https://www.energy.gov/lpo/rivian].
  - Lucid AZ, Scout SC (2027), Toyota KY/IN BEVs, Volvo/Polestar Ridgeville: status not verified this pass.
- **Announced capacity** [S, UMich EV workforce table, undated: https://evworkforce.umich.edu/sites/default/files/2025-10/test.pdf]:

  | Plant | Units/yr |
  |---|---|
  | Tesla Fremont | 650k |
  | Tesla Texas | 1.0M |
  | GM Factory Zero | 270k |
  | GM Spring Hill | 200k |
  | Hyundai Metaplant | 500k |

  These are nameplate targets, far above output.

**Cancellations since 2025**
- WRI: at least $19.9bn of EV manufacturing investment cancelled. Tennessee, Ohio and Indiana lead for assembly cancellations [S, https://www.wri.org/insights/us-state-of-electric-vehicles, 14 Apr 2026].
- E2: more than $21bn each in EV and in battery projects lost in 2025 [S, E2 year-end memo, https://e2.org/wp-content/uploads/2026/02/E2-Clean-Economy-Works-December-Year-End-Analysis-Memo-vfinal.pdf].
- OEM write-downs total about $70bn: Stellantis $26.3bn, Ford $19.5bn, GM $7.6bn, Honda up to $15.7bn [S, WRI].

**MHDV**
- CALSTART: 72,309 zero-emission trucks deployed cumulatively by Dec 2025; 12,996 in H2 2025; ZET share of truck deployments 4.14% in H2 2025 vs 1.32% in H1. Cargo vans dominate; Class 8 is weak [S snippet, https://calstart.org/wp-content/uploads/2026/06/ZIO-ZET-June-2026.pdf].
- Buses: zero-emission transit vehicles grew 16% from 2024 to 2025 [S snippet]. No volume figures for bus makers were collected (New Flyer, Gillig, BYD Lancaster, Blue Bird, Thomas).

**Cell-to-assembly supply links** (cell side from `research/pipeline_plants.csv`; links are [S snippet] unless tagged [J])

| Cell plant | Assembly customer | Note |
|---|---|---|
| Panasonic Sparks NV (C01), Tesla 4680 Austin (C04), Panasonic De Soto KS (C20) | Tesla Fremont, Austin, Semi | |
| Ultium Warren OH (C05) and Spring Hill TN (C06) | GM Factory Zero, Spring Hill, Ramos Arizpe | Both paused Jan 2026. Spring Hill is moving to LFP for storage (since Jun 2026) and LMR by 2028. |
| CATL, China (imported) | GM Fairfax Bolt | Only direct China cell link to a US assembly line. |
| Ford Marshall MI (C18, CATL licence) | Ford Louisville 2027 truck | Prototype cells already shipping. |
| HL-GA Ellabell (C14) and HSAGP Bartow (C13) | Hyundai Metaplant, Kia West Point | |
| Toyota NC (C19) | Toyota KY/IN BEVs and hybrids | [J, not verified] |
| AESC Bowling Green (C25), AESC Florence (C26) | Mercedes / BMW | Chinese-owned, so FEOC exposure. |
| Amplify Byhalia MS (C28, EVE licence) | Daimler Truck, PACCAR | |

Rivian's and Lucid's cell sources were not checked (likely imported).

## 2. Economics
- **Capex per unit of capacity**
  - Rivian GA: $5bn [S snippet, AJC] / 400k = **$12.5k per vehicle/yr** [D]. DOE loan basis: $6.57bn / 400k = $16.4k [D].
  - Ford Louisville retool: $2bn [S]. Capacity is undisclosed, so no per-unit figure.
  - Range: new greenfield plant $10-17k per vehicle/yr; retool $3-8k [J].
- **Value added per vehicle**
  - BEA value added for NAICS 3361-3363 was $185.9bn in 2024 [S, FRED USMVEHMANNGSP].
  - US light-vehicle production of about 10M [J: about two-thirds of the 15.2M North American total; S&P figure is a snippet].
  - So ≈ **$18k value added per vehicle**, assembly plus parts plus bodies [D/J]. No EV-specific value-added figure exists.
- **Jobs per 1,000 vehicles/yr**
  - Rivian GA: 7,500 jobs / 400k = **19** [D].
  - Range 15-20 for steady-state assembly [J].
  - Weng et al. (Nature Communications, 2024): BEV ramp-up labour intensity is more than 10× ICE. One site was still about 3× after a decade [S snippet, https://doaj.org/article/493073a38ffa4182b15a5463327b02b2].
  - Ford claims EVs need about 30% fewer labour hours per unit [S, USITC brief].
- **Battery share of vehicle cost**
  - BNEF 2025 pack prices [S, https://about.bnef.com/insights/clean-energy/lithium-ion-battery-pack-prices-fall-to-108-per-kilowatt-hour-despite-rising-metal-prices-bloombergnef/]: average $108/kWh; BEV packs $99; China $84; North America 44% above China; LFP $81; NMC $128.
  - North American pack price: $84 × 1.44 = $121/kWh [D].
  - US average BEV battery: 90 kWh [S snippet, IEA GEVO 2026 batteries chapter].
  - Pack cost: 90 × $121 = $10.9k [D]. Divided by ATP of $56.2k = **19%** [D]. Using the global BEV pack price ($99/kWh) gives 16%.
- **Average transaction price**
  - New EV ATP: $56,221 in Oct 2026 (−2.9% y/y; year shown only in an undated snippet, so not confirmed) and $58,124 in Sep 2025 [S snippet, Cox/KBB].

## 3. Trade
- **US imports by HS6** [S, Comtrade bulk in repo]

  | HS6 | Period | Units | Value |
  |---|---|---|---|
  | 870380 BEV | 2024 | 471,904 | $23.0bn |
  | 870380 BEV | Jan-Oct 2025 | 362,760 | $14.4bn |
  | 870360 PHEV (petrol) | 2024 | 191,265 | $8.45bn |
  | 870360 PHEV (petrol) | Jan-Oct 2025 | 174,359 | $6.6bn |
  | 870370 PHEV (diesel) | any | negligible | |

  - BEV import unit value: $48.8k in 2024 → $39.7k in 2025 [D].
  - The repo extract has a World partner only, so it gives no origin split.
- **Origin shares 2025** [S snippet, IEA GEVO 2026]: Mexico more than one-third; EU about 30%; Japan plus Korea about 30%.
- **Origin 2024 values** [S snippet, worldstopexports]: Mexico $8.2bn, Germany $5.7bn, Korea $4.6bn, Japan $2.6bn.
- **Chinese EV duty**
  - 301 duty 100% + 232 duty 25% + MFN 2.5% ≈ **127.5% ad valorem** [D; that the 232 duty stacks on 301 is my reading (J), not verified against HTS chapter 99].
  - IEEPA duties were struck down on 20 Feb 2026 [S, DLA Piper; White & Case]. The Section 122 10% surcharge exempts autos [S snippet].
- **Section 232 autos 25%**
  - Japan and EU: 15% all-in [S, CRS IN12545].
  - Korea: 15% per CRS (May 2026); the effective date was unclear in what I read.
  - USMCA-qualifying vehicles pay 232 only on non-US content. USMCA-compliant parts are exempt [S, CRS IF12082 (Jun 2026)].
- **USMCA rules of origin**
  - 75% regional value content for vehicles and core parts. For EVs the battery is a core part that must itself originate [S, CRS IF12082].
  - The US is pushing for 82% and battery-specific rules.
  - At the 1 Jul 2026 joint review the US declined to extend, so reviews are now annual; current rules are unchanged [S, White & Case; GT Law].
- **Connected-vehicle ICTS rule (BIS)**
  - In force 17 Mar 2025 [S, https://www.bis.gov/connected-vehicles].
  - MY2027: software ban, and a ban on sales by China/Russia-nexus manufacturers **even if built in the US**.
  - Hardware: MY2030 or 1 Jan 2029.
  - Covers vehicles under 10,001 lb only. No MHDV rule found.
  - Effect: Chinese OEMs are closed out of the US market, including US-assembled vehicles [J].

## 4. Demand
- **After 30D ended**
  - Q4 2025 sales were −46% q/q. Shares recovered from 5.8% (Q2 2026) to 6.4% (Q3 2026).
  - Cox expected about 8% share for 2026 (made at the start of 2026); the actual is running at 6-6.5% [S].
  - Argonne: plug-in share 9.1% of 2025 sales vs 9.9% in 2024 [S snippet, ANL].
- **Forecasts**
  - BNEF EVO 2026 (16 Jun 2026): US 2030 EV share about **17%**, down from 27% a year earlier [S, press coverage; full report paywalled].
  - EIA AEO2026 (8 Apr 2026): BEV share of LDV *stock* in 2050 is 40-46% with EPA standards and about 18% without [S snippet]. The 2035 sales share was not retrieved; it is in the AEO tables.
  - IEA GEVO 2026: US 2025 EV share just below 10%. The 2030 US STEPS figure was not retrieved (the page returned 403).
- **kWh per vehicle**
  - LDV BEV 90 kWh; PHEV under 20 kWh [S snippet, IEA GEVO 2026 batteries chapter]. Recurrent gives 92.6 kWh for MY2025 [S snippet].
  - MHDV [J, no open sales-weighted source]:

    | Segment | kWh |
    |---|---|
    | Cargo van | 70-100 |
    | Class 4-6 | 150-300 |
    | Class 8 | 400-900 |
    | Transit bus | 400-700 |
    | School bus | 150-250 |

  - MHDV battery demand ≈ 26k/yr × 150 kWh ≈ **4 GWh** [D/J], small next to LDV.

## Parameter table
| Parameter | Value (range) | Tag | Source | Licence |
|---|---|---|---|---|
| US BEV sales 2025 | 1.28M | S | Cox/KBB Q4 2025 report (coxautoinc.com/insights/q4-2025-ev-sales) | Free web, proprietary |
| US BEV sales Q3 2026 | 262,649 (6.4%) | S | coxautoinc.com/market-insights/q3-2026-ev-sales | Free web, proprietary |
| BEV share of LDV sales 3Q25 / 3Q26 | 10% / 6% | S | EIA TIE 68325 | Public domain |
| US BEV production 2025 | 0.97M (0.85-1.05M) | D | Sales − Comtrade imports + exports, annualised | Comtrade terms (free, attribution) |
| US BEV imports 2024 | 471,904 units / $23.0bn | S | Comtrade HS 870380 (repo bulk) | Comtrade terms |
| Import share of BEV sales 2025 | 34% (34-40%) | D/S | Comtrade; IEA GEVO 2026 | IEA: CC BY 4.0 [J, check] |
| US avg BEV / PHEV pack | 90 / <20 kWh | S | IEA GEVO 2026 batteries chapter | CC BY 4.0 [J] |
| MHDV avg pack | 150 kWh (70-900) | J | — | — |
| ZET deployments H2 2025 | 12,996 (4.14% share) | S | CALSTART ZIO-ZET Jun 2026 | Free, copyright |
| NA pack price 2025 | $121/kWh | D | BNEF $84 China × 1.44 | BNEF press release free; data paywalled |
| Battery share of EV price | 19% (16-20%) | D | 90 × $121 / $56.2k | — |
| EV ATP | $56.2k (Oct 2026) | S snippet | Cox/KBB | Proprietary |
| Capex, new plant | $12.5k per veh/yr ($10-17k) | D | Rivian GA $5bn / 400k; DOE LPO | Public domain (DOE) |
| Capex, retool | $3-8k per veh/yr | J | Ford Louisville $2bn, capacity undisclosed | — |
| Value added per vehicle | ~$18k | D/J | BEA $185.9bn / ~10M | Public domain |
| Jobs per 1,000 veh/yr | 19 (15-20) | D/J | Rivian 7,500 / 400k | Public |
| US 2030 EV sales share | 17% | S | BNEF EVO 2026 press | Paywalled report |
| EV GWh 2030 implied | ~215 | D | 2.7M × 79.5 kWh | — |
| Chinese EV duty | ~127.5% + MY2027 sales ban | D/S | USTR 301; 232 proclamation; BIS rule | Public domain |
| 232 autos for JP / EU / KR | 15% all-in | S | CRS IN12545 | Public domain |
| USMCA RVC | 75%; battery is a core part | S | CRS IF12082 | Public domain |
| Cancelled EV manufacturing investment | ≥$19.9bn | S | WRI Apr 2026 | WRI site terms (licence not stated) |

## Open gaps
1. **No open US EV production by plant or OEM.** Wards and S&P are paywalled. The 0.97M figure is derived, and I have no per-plant output.
2. **EV imports by origin by HS6 for 2025-2026.** The repo Comtrade extract has World partner only. Census USA Trade Online needs a key, which this session did not have. Next step: a Census API pull (HS 870380 and 870360 by CTY_CODE) once the user supplies a key.
3. **EIA AEO2026 2035 BEV sales share and IEA GEVO 2026 US 2030 projection** not retrieved (AEO tables; IEA page returned 403).
4. **Retool capex per unit and EV-specific value added**: no systematic open dataset; only one-off announcements.
5. **MHDV**: no open sales-weighted kWh. Bus OEM volumes not collected. The BIS connected-vehicle rule has no truck or MHDV counterpart yet.
6. **Supply links** not verified for Rivian, Lucid, Toyota KY/IN, BMW/Mercedes, Mach-E, or Ramos Arizpe cell sourcing.
7. **Tariff stacking**: whether 232 stacks on 301 for Chinese EVs needs checking against HTS chapter 99. Korea's 15% effective date also needs checking.
8. **Volvo and Polestar under the BIS rule**: these Geely-owned brands assemble at Ridgeville, SC, and may fall under the MY2027 China-nexus sales ban. How they are treated is unverified.
9. **Non-cell China exposure of assembly** is out of my lane: NdFeB magnets, power electronics and connected-vehicle hardware. It could stop US lines even if the cell supply is secure. For example, Ford reportedly halted a line in 2025 over rare-earth magnet shortages [J, not verified].
10. **Licence checks**: confirm the IEA GEVO 2026 licence (CC BY 4.0 assumed) and the WRI page licence.


## Verification (adversarial check, 2026-12-18)

Corrections below override the figures above where they conflict.

I checked 16 claims. Ten hold, four need corrections, one is wrong and one could not be verified.

**Wrong:**
- **Rivian Georgia.** The DOE loan was cut in April 2026 from $6.57bn to $4.5bn. Phase-1 capacity is now 300k (up from 200k), and phase 2 is no longer covered by the loan. The cited energy.gov/lpo/rivian page now returns 404. The note's capex figure ($12.5k per vehicle/yr) and jobs figure (19 per 1,000) both rest on the old 400k basis, so they need rebasing or a "superseded" flag.

**Corrected:**
- **Value added.** FRED USMVEHMANNGSP for 2024 is $190.9bn, not $185.9bn ($186.1bn is the 2023 value). That makes about $19.1k per vehicle, not $18k.
- **Tariff status is stale.** The Section 122 surcharge expired on 24 Jul 2026. Section 301 forced-labor tariffs of 10% or 12.5% on 60 economies replaced it. I could not confirm whether those new tariffs exempt autos.
- **Korea's 15% auto rate** applies retroactively from 1 Nov 2025 (Federal Register, 4 Dec 2025).
- **IEA licence.** The GEVO 2026 report text is CC BY 4.0, but its data product is under "Terms of Use for Non-CC Material". The IEA's "nearly 40%" import share covers BEVs and PHEVs together, so it is not directly comparable with the note's BEV-only 34%.

**Not verified:**
- **Chinese EV tariff stacking.** The 100% Section 301 duty is confirmed. Whether the 25% Section 232 duty stacks on top rests only on secondary sources; I did not find the CBP notice or HTS chapter 99 text. It matters little for the model, because the BIS rule already bars China-nexus manufacturers.

**Confirmed, with caveats:**
- **EIA shares** (BEV 10% to 6%, PHEV 1.8% to 0.7%, hybrids 16%).
- **Cox Q3 2026 sales of 262,649.** Cox's page has a correction note, and some outlets report 266,630.
- **BNEF pack prices** ($108 average, $99 BEV, $84 China, 44% North America premium, $81 LFP, $128 NMC).
- **BNEF's 17% US EV share in 2030.** BNEF also expects 8.4% in 2026, above the actual 6-6.5% run-rate.
- **BIS connected-vehicle rule details.** I found no final rule for trucks or buses.
- **GM Fairfax Bolt ending about 15 Jan 2027.** This rests on anonymous sources and GM has not confirmed it. Bolt sales were only 8,090 in the first nine months of 2026.
- **Ford's $19.5bn charge.** About $6bn of it comes from dissolving the SK On battery joint venture. The Lightning is replaced by a range-extender, not dropped outright.
- **WRI figures.** Honda's $15.7bn is a projected cost, not a booked write-down. The WRI page states no licence.
- **CALSTART truck deployments.** About 89% are cargo vans; only 2,509 heavy-duty trucks were deployed from 2017 to 2025.
- **Tesla Semi capacity.** Treat 25k as installed and 50k as design capacity.
- **Ultium plants.** Both paused in Jan 2026. Spring Hill now makes LFP storage cells; Warren is still idle. "LMR by 2028" was not verified.
- **VW Chattanooga.** ID.4 production ended in mid-April 2026.

**Not checked:** the 2025 Cox annual total, the Comtrade-derived production figures, the Hyundai Metaplant, Honda and Stellantis status, the CRS USMCA notes, the UMich capacity table, and the Louisville figures.

- [confirmed] EIA TIE 68325 (19 Oct 2026): BEV share 10% in 3Q25 and 6% in 3Q26; PHEV 1.8% and 0.7%; hybrid 16% in 3Q26 |  | https://www.eia.gov/todayinenergy/detail.php?id=68325 (fetched)
- [confirmed] Cox/KBB Q3 2026 US EV sales 262,649, 6.4% share, -39.5% y/y, share up from 5.8% in Q2 | Confirmed on the current Cox page. The page carries an editor's correction note, and CBT News and Electrek cite 266,630 (+7.7% q/q), probably the figure before the correction. Use 262,649 and note the revision. The annualised run-rate (262,649 x 4 x 90 kWh = 94.6 GWh) holds arithmetically. | https://www.coxautoinc.com/market-insights/q3-2026-ev-sales/ (fetched)
- [confirmed] BNEF 2025 pack prices: $108/kWh average, BEV $99, China $84, North America 44% above China, LFP $81, NMC $128 | All figures match. $121/kWh North America is derived ($84 x 1.44), not stated by BNEF, so the [D] tag is correct. | https://about.bnef.com/insights/clean-energy/lithium-ion-battery-pack-prices-fall-to-108-per-kilowatt-hour-despite-rising-metal-prices-bloombergnef/ (9 Dec 2025, fetched)
- [confirmed] BNEF EVO 2026 (16 Jun 2026): US 2030 EV share ~17%, down from 27% | Coverage confirms 17% of US passenger vehicle sales in 2030, down from 27%. BNEF also puts the plug-in share at 8.4% in 2026 and 9% in 2027. Note that the Cox 6-6.5% run-rate is below BNEF's 2026 figure. The full report is paywalled. | BNEF EVO 2026 press release https://about.bnef.com/insights/clean-transport/bloombergnefs-electric-vehicle-outlook-2026-global-ev-sales-set-for-another-record-breaking-year-but-growth-in-some-major-markets-slows/ ; InsideEVs coverage
- [wrong] Rivian Georgia: DOE loan $6.57bn for up to 400k vehicles/yr, 7,500 jobs; capex $5bn/400k = $12.5k per vehicle/yr; jobs 19 per 1,000 veh/yr | The loan closed Jan 2025 at $6.57bn but was amended in Apr 2026 to $4.5bn (about $4.0bn principal plus $494m capitalised interest). Phase-1 capacity rose from 200k to 300k, and phase 2 is no longer loan-covered. First draw is expected early 2027 and production by end-2028. The cited DOE URL 404s. Rework the capex/unit and jobs/unit figures on the 300k phase-1 basis, or flag the 400k basis as superseded. The 7,500 jobs figure dates from the 2024 announcement and has not been updated. | TechCrunch 30 Apr 2026 https://techcrunch.com/2026/04/30/rivian-downsizes-doe-loan-to-4-5b-while-boosting-capacity-of-georgia-factory/ ; AJC Apr 2026; energy.gov/lpo/rivian now returns 404
- [corrected] BEA/FRED USMVEHMANNGSP value added NAICS 3361-3363 = $185.9bn in 2024, giving ~$18k per vehicle | FRED shows $190.9bn for 2024 ($186.1bn is the 2023 value). Value added per vehicle becomes ~$19.1k [D: 190,890 / ~10M]. The 10M US production denominator is still [J]. | https://fred.stlouisfed.org/series/USMVEHMANNGSP (fetched)
- [corrected] IEEPA tariffs struck down 20 Feb 2026; Section 122 10% surcharge exempts autos | The ruling (Learning Resources v. Trump, 20 Feb 2026) and the auto exemption from Section 122 are confirmed. But the note is stale. Section 122 ran 24 Feb to 24 Jul 2026 and expired. It was replaced from 24 Jul 2026 by Section 301 (forced-labor determination) tariffs of 10% or 12.5% on 60 economies. Other 301 probes (China Phase 1, structural excess capacity, 16 economies) were ongoing as of Oct 2026. Whether the new 301 tariffs exempt 232-covered autos is unverified and needs checking. | DLA Piper Feb 2026; ABA Procurement Lawyer Fall 2026; Morgan Lewis Jul 2026; CRS R49481 (Oct 2026)
- [unverified] Chinese EVs face 301 100% + 232 25% + MFN 2.5% = ~127.5% | The 100% Section 301 duty is confirmed. Secondary 2025 sources say China 301 stacks on top of 232 autos (9903.94.01), but I did not find the primary CBP CSMS or HTS ch. 99 note. Keep the stacking as [J] pending the HTS check. For the model this hardly matters, because the BIS rule bars China-nexus OEMs anyway. | White House fact sheet May 2024 / USTR 301 FRN Sep 2024 (100% confirmed); law-firm and trade-blog summaries on stacking
- [corrected] Section 232 autos: Japan/EU 15% all-in; Korea 15% with unclear effective date | Korea's 15% auto rate is retroactive to entries on or after 1 Nov 2025, per the FR notice published 4 Dec 2025. Mechanics: if MFN/KORUS duty is below 15%, the total is brought to 15%. Japan/EU 15% per CRS IN12545 was not re-checked. | Federal Register 90 FR (4 Dec 2025) doc 2025-21940 https://www.govinfo.gov/content/pkg/FR-2025-12-04/html/2025-21940.htm
- [confirmed] BIS connected-vehicle rule: effective 17 Mar 2025; software ban MY2027; China/Russia-nexus OEMs barred from selling even US-built vehicles from MY2027; hardware MY2030 or 1 Jan 2029; vehicles under 10,001 lb only; no MHDV rule | All elements confirmed. BIS said a commercial-vehicle rule would follow, and I found no final MHDV rule as of this check. Volvo/Polestar (Geely) treatment remains unverified. | https://www.bis.gov/connected-vehicles ; BIS press release Jan 2025; Gibson Dunn; DLA Piper Apr 2026
- [confirmed] GM Fairfax Bolt: started Nov 2025, ends ~15 Jan 2027, uses CATL LFP cells; Equinox ICE follows | The end date rests on anonymous sources (GMAuthority) and GM has not confirmed it, so keep it as [S snippet]. CATL sourcing comes from earlier reporting, not re-confirmed. Equinox ICE starts mid-2027. Bolt US sales were only 8,090 through 9M 2026, so the planned ~35k run is likely well above actual output. | Electrek 2 Dec 2026 https://electrek.co/2026/12/02/30k-chevy-bolt-ev-about-to-disappear-production-reportedly-ends-next-month/ ; auto123
- [confirmed] Ford: F-150 Lightning cancelled Dec 2025 with $19.5bn charge; BlueOval City $2.8bn EV truck plan scrapped, site to gas trucks | The charge is confirmed. It includes about $6bn from dissolving the SK On battery JV, so not all of it is assembly. The Lightning is replaced by an EREV at Rouge, not cancelled outright. The Tennessee plant builds gas trucks from 2029. | Fortune / MarketWatch 15 Dec 2025; WRI https://www.wri.org/insights/us-state-of-electric-vehicles
- [confirmed] WRI: >= $19.9bn EV manufacturing investment cancelled; TN/OH/IN lead assembly cancellations; OEM write-downs ~$70bn (Stellantis 26.3, Ford 19.5, GM 7.6, Honda up to 15.7) | Honda's 15.7bn is a projected cost, not a booked write-down. The page states no licence (free access only), so record it as WRI site terms. | https://www.wri.org/insights/us-state-of-electric-vehicles (published 14 Apr 2026, modified 21 Oct 2026; fetched)
- [confirmed] CALSTART ZIO-ZET Jun 2026: 72,309 cumulative ZETs by Dec 2025; 12,996 in H2 2025; 4.14% share H2 vs 1.32% H1; cargo vans dominate | Add: cargo vans are 64,209 of 72,309 (~89%), and only 2,509 heavy-duty ZETs were deployed 2017-2025. These are cumulative deployments, not US production. | https://calstart.org/wp-content/uploads/2026/06/ZIO-ZET-June-2026.pdf via CCJ, Charged EVs, Truck Parts & Service
- [confirmed] Tesla Semi: volume production since late Sep 2026; installed capacity 25,000/yr per Q3 report vs 50,000 in press | Treat 50k as design capacity and 25k as installed. Actual output was not disclosed. | FreightWaves; Electrek 25 Sep 2026
- [corrected] IEA GEVO 2026: US avg BEV 90 kWh, PHEV <20 kWh; imports nearly 40% of US EV sales; licence CC BY 4.0 | The figures are confirmed. The report text is CC BY 4.0, but the GEVO 2026 data product is under 'Terms of Use for Non-CC Material'. The 'nearly 40%' covers all electric cars (BEV+PHEV), so it is not directly comparable with the note's BEV-only Comtrade 34%. | https://www.iea.org/reports/global-ev-outlook-2026/electric-vehicle-batteries ; /manufacturing-and-trade ; IEA data product page
- [confirmed] Ultium Warren and Spring Hill paused Jan 2026; Spring Hill moving to LFP for storage | Spring Hill was retooled for about $70m to make LGES JF2 LFP ESS cells. Warren is still idle with an uncertain restart. 'LMR by 2028' was not verified. | Electrek 18 Mar 2026; Automotive World; Yahoo/Tennessean
- [confirmed] VW Chattanooga ID.4 production ended mid-April 2026; line moves to gas Atlas | VW promises a 'future ID.4' for North America, timing unspecified. | TechCrunch 9 Apr 2026; WardsAuto
