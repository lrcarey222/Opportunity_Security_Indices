# Research note: rebasing EV cell demand to US-assembled EVs, including exports (2026-12-18)

Lane: the `segments.ev.gwh` driver in `config/portfolio/pilot_us/battery_chain.yml`. The current values are 2030 low/central/high/net-zero 160/220/300/450 and 2035 200/270/380/1,200.

User decision: rebase to **cells needed by US-assembled EVs, including exports of US-built EVs**. Imported EVs bring their own packs, so they are not US cell demand.

Tags:
- **[S]** sourced. "Snippet" means I read the figure only in a search summary or press coverage, not in the primary document.
- **[D]** derived, with the arithmetic shown.
- **[J]** judgement.

Scope and inputs:
- No Rhodium TAF numbers are used.
- Builds on `ev_vehicles.md`; its Verification section was applied. Also builds on `net_zero_demand.md` and `data_gaps_2026_12.md`.
- Where this note corrects `ev_vehicles.md`, it says so.

## Bottom line

- **Central US-assembled EV cell demand is about 150 GWh in 2030 and about 230 GWh in 2035** (LDV plus MHDV), against 220/270 in the yml now [D, §6]. The cut in 2030 comes from two things:
  - A lower EV share: 15% plug-in, not the 17% × 16M behind 220.
  - About 25% of BEVs sold being imported.
  - Exports add back only about 13 GWh.
- **Proposed new values** (GWh):

  | Year | Low | Central | High | Net zero |
  |---|---|---|---|---|
  | 2030 | 65 | 150 | 270 | 370 |
  | 2035 | 75 | 230 | 460 | 810 |

  An **export-opportunity sensitivity** on the central case (high exports, central everything else) gives about **165 / 255 GWh**.
- **The BEV import share is falling fast** [D, Comtrade]: 36% of BEV sales in 2024, 32% in 2025, and about 24% in Jan-Sep 2026.
  - Korean imports collapsed as Hyundai/Kia localised at Metaplant: 109k units in 2024, 15k in 2025.
  - Mexican BEV imports fell from 251k (2025) to 52k (Jan-Sep 2026), as GM's Ramos Arizpe EV output dropped.
  - Japan is now the largest BEV origin in 2026, with 68k units in Jan-Sep.
- **Exports of US-built BEVs peaked at about 130k units ($7.3bn) in 2023.** They fell to 107k ($5.5bn) in 2024 and an estimated about 75k ($3.75bn) in 2025 [S/D]. Canada was the largest market: 49% of 2024 BEV export units.
- **Correction to `ev_vehicles.md`.** Its 2025 export figure (107k for Jan-Oct, 129k annualised) uses Comtrade *estimated* quantities, which are imputed at about $27k per unit. A value-based estimate is about 75k. The derived 2025 US BEV production is therefore about 0.94M, not 0.97M.
- **The largest swing factor after EV share is the long-run import share.**
  - About half of all US LDV sales are imported [D: HS 8703 imports 7.7M in 2024 against ~16M sales, before pickups].
  - In a high-EV world, the EV import share should converge toward the all-vehicle share unless policy holds production onshore.
  - That is why net-zero 2035 is 810 GWh, not 1,200: 95% EV × 72 kWh × (1 − 0.38 import share).

## 1. US LDV sales and EV share

### 1.1 Recent actuals

| Item | Value | Tag / source |
|---|---|---|
| BEV sales 2024 / 2025 | 1.30M / 1.28M (7.8%) | [S] Cox/KBB (via `ev_vehicles.md`) |
| BEV sales Q1 / Q2 / Q3 2026 | ~215.5k (revised) / 247,226 / 262,649 | [S] Cox Q2 2026 (https://www.coxautoinc.com/market-insights/q2-2026-ev-sales/, fetched); Q1 revised value backed out from the +14.7% q/q [D]; Q3 per `ev_vehicles.md` |
| BEV share 2026 | 5.8% (Q1, Q2), 6.4% (Q3) | [S] Cox |
| Jan-Sep 2026 BEV sales | ≈ 725k | [D] 215.5 + 247.2 + 262.6 |
| LDV market size | ≈ 16.0-16.4M/yr | [D] 262,649 / 0.064 = 4.10M a quarter. Note: EIA counts only vehicles under 8,501 lb, giving 15.0M in 2025 (AEO Table 38) |
| PHEV share | 1.8% (3Q25), 0.7% (3Q26) | [S] EIA TIE 68325 |

### 1.2 Projections (EV = BEV + PHEV unless stated)

| Source | 2030 | 2035 | Notes / tag |
|---|---|---|---|
| **EIA AEO2026, Counterfactual Baseline** (`cb2026`; enforces the 2024 EPA MY2027-32 GHG standards) | BEV 6.04M = **38.9%**, PHEV 1.50M = **9.7%**, of 15.53M | BEV 8.82M = **55.0%**, PHEV 1.55M = **9.7%**, of 16.04M | [S] AEO2026 Table 38 "Light-Duty Vehicle Sales by Technology Type", rows "Total Sales, Cars and Light Trucks: Electric / Plug-in Electric Hybrid / Total Vehicles Sales". From https://www.eia.gov/outlooks/aeo/supplement/excel/suptab_38.xlsx and the EIA API v2 (`aeo/2026`, tableId 48). Shares are [D]. Not a forecast of the current-law world, because EPA standards are no longer enforced. AEO's 2026 BEV value (11.5%) is already far above the actual ~6%. |
| **EIA AEO2026, Alternative Transportation** (`alttrnp`; standards not enforced) | BEV 2.37M = **14.9%**, PHEV 0.43M = **2.7%**, of 15.94M | BEV 2.97M = **17.9%**, PHEV 0.37M = **2.2%**, of 16.57M | [S] API, same table. The Alt Electricity + Alt Transportation combination is almost identical (14.8% / 18.0%). AEO's 2026 value of 11.0% is still about twice the actual. |
| AEO2026 Low/High ZTC cases | = cb2026 (38.9% / 55.0%) | | [S] API. Technology cost barely moves the LDV results. |
| **BNEF EVO 2026** (16 Jun 2026), Economic Transition Scenario | **17%** | not stated in open text | [S] EVO 2026 Executive Summary PDF (https://assets.bbhub.io/professional/sites/44/EVO2026-Executive-Summary.pdf). Text: US passenger EV adoption is **57% by 2040** (71% previously); US 8.4% in 2026 and 9% in 2027 (press). Interpolating 17% → 57% puts 2035 at **~35-37%** [D/J]. |
| **IEA GEVO 2026**, STEPS | ≈ **13-14%** [D] | "around **one-fifth** of car sales" | [S] GEVO 2026 ch. 9, p. 203: STEPS US electric car sales grow ~7%/yr from 2025 to 2035. 2030 [D]: ~1.55M in 2025 × 1.07⁵ ≈ 2.2M ≈ 13.5% of ~16M. Also: "production increasing on average around 25% per year to the end of the decade". |
| IEA GEVO 2026, CPS | < 10% | < 10% | [S] same page: "EV sales share across all modes ... remains less than 10% throughout the projection window" |
| IEA GEVO 2026, OEM declarations | 25% to ~70% | 35-85% | [S] p. ~213: range of OEM targets for US 2030 (not a forecast) |
| Harvard Salata Institute (Jul 2026), all Trump policy changes | **30.6%** | — | [S snippet] https://salatainstitute.harvard.edu/wp-content/uploads/2026/07/Simulating-Trump-EV-Policy-Change-Impacts_July-2026.pdf. A policy simulation (48.0% → 39.4% from the OBBBA credit loss alone), not a market forecast. |
| S&P Global Commodity Insights (Sep 2025) | 21% | — | [S snippet] spglobal.com infographic, 11 Sep 2025 |
| J.D. Power, Cox, ICCT 2030 | not found | | ICCT reports H1 2026 at ~7% EV [S snippet]. No post-30D 2030 figure found from J.D. Power or Cox. |

**Case choice [J]** (BEV + PHEV share of LDV sales):

| Case | 2030 | 2035 | Basis |
|---|---|---|---|
| Low | 9% (BEV 7, PHEV 2) | 11% (9 + 2) | IEA CPS: stagnation near today's 6-7% |
| Central | **15% (12.5 + 2.5)** | **25% (20 + 5)** | Between IEA STEPS (13.5% / 20%), AEO alt-transport (17.6% / 20.1%) and BNEF (17% / ~36%) |
| High | 22% (18 + 4) | 38% (32 + 6) | S&P 21% and Salata 30.6% in 2030; BNEF interpolation in 2035 |
| Net zero | 40% (34 + 6) | 95% (90 + 5) | Unchanged from `net_zero_demand.md`. AEO with EPA standards enforced gives 48.6% / 64.7%, so a policy reversal alone gets most of the way in 2030. |

**PHEV/EREV share [J].** Central PHEV rises from 2.5% to 5% because extended-range EVs are being added to US truck/SUV line-ups:
- Ram, Ford Lightning EREV, Scout Harvester. Per `ev_vehicles.md`, Scout production starts late 2027 [S snippet, Electrek / SC Daily Gazette, Nov 2026].
- IEA: "around 20 automaker groups" are launching models, "especially EREVs" [S, GEVO p. 203].
- AEO's alt-transport case has PHEV *falling* to 2.2%. That is a low-side check.

**Sales level [J]:**
- 2030: low 15.0M, central 15.8M, high 16.3M.
- 2035: 15.0 / 16.0 / 16.5M.
- AEO ranges 15.5-16.6M on its narrower definition.

## 2. kWh per vehicle

| Item | Value | Tag |
|---|---|---|
| US BEV average 2025 | **90 kWh** | [S] IEA GEVO 2026 p. 93: "reaching 90 kWh for battery electric cars and less than 20 kWh for plug-in hybrid electric cars". Grew ~5%/yr. |
| US PHEV 2025 | **< 20 kWh** | [S] same |
| Reference designs | medium car 78 kWh; pickup 125 kWh | [S] BNEF EVO 2026 exec summary, TCO note |
| EREVs | 40-90+ kWh (Ram REV/Ramcharger class) | [J], no sales-weighted source |
| US model mix | over 85% of US electric models are large cars/SUVs | [S] GEVO p. 35 |

**Trajectory [J]:**
- BEV packs drift down as cheaper LFP models arrive (Bolt-class ~65 kWh, Ford's ~$30k Louisville pickup). Trucks hold the average up.
- PHEV packs rise as EREVs gain share.

| Case | BEV 2030 / 2035 (kWh) | PHEV/EREV 2030 / 2035 (kWh) |
|---|---|---|
| Low | 80 / 75 | 22 / 25 |
| Central | **85 / 80** | **30 / 35** |
| High | 90 / 85 | 35 / 40 |
| Net zero | 78 / 72 | 25 / 25 |

Net zero follows `net_zero_demand.md`: mass-market mix, few EREVs.

## 3. Import share of US EV sales

### 3.1 Data [S: UN Comtrade API, US reporter, HS 870380 BEV / 870360 PHEV]

| Year | BEV imports, units ($bn) | Main origins (units) | BEV import share of sales [D] |
|---|---|---|---|
| 2023 | 387,725 ($19.0bn) | — | ~33% (387.7k / ~1.19M [J sales]) |
| 2024 | 471,904 ($23.0bn) | Mexico 168,942 (36%); Korea 108,718 (23%); Germany 94,089 (20%); Japan 63,321 (13%) | **36%** (471.9 / 1,300) |
| 2025 | **410,269** ($16.0bn) | Mexico 250,963 (61%); Germany 76,725 (19%); Japan 44,233 (11%); Korea 14,552 (4%) | **32%** (410.3 / 1,280) |
| Jan-Sep 2026 | 176,160 ($6.8bn) | **Japan 68,074**; Mexico 52,471; Germany 30,603; Korea 9,045 | **~24%** (176.2 / ~725) |

- Quantities for 2024 and 2025 are reported, not estimated. Two 2026 months (Jul, Aug) are estimated.
- Import timing does not equal sales timing; inventory build makes the 2026 figure ±3 percentage points [J].

**Correction:** `ev_vehicles.md` annualised Jan-Oct 2025 imports to 435k. The full-year figure is 410k.

**PHEV imports (HS 870360)** [S]:
- 2024: 191,265 (Japan 44%, Sweden 20%, Korea 12%).
- 2025: 208,276 (Japan 62%).
- Jan-Sep 2026: 138,577 (Japan 98k).

These exceed or nearly equal plausible US PHEV *sales*. EIA has PHEV at 0.7% of sales in 3Q26, about 85k for 9 months. A PHEV import share therefore **cannot be derived reliably**. Possible causes are misclassification of non-plug hybrids into 870360, or inventory. Treat it as a gap.

**Judgement:** PHEV import share is currently 70-90% [J]. PHEV is under 5% of the GWh in the central case, so this matters little.

### 3.2 Policy facts (Dec 2026)

- **Section 232 autos.** 15% all-in for Japan and the EU; 15% for Korea, retroactive to 1 Nov 2025 [S, `ev_vehicles.md` Verification; FR 2025-21940]. USMCA-qualifying vehicles pay 232 only on non-US content [S, CRS IF12082].
- **USMCA.** The 1 Jul 2026 joint review was not extended; there are now annual reviews and the rules of origin are unchanged [S, `ev_vehicles.md`].
- **Chinese EVs.** Effectively zero: 301 duty at 100%, plus the BIS connected-vehicle rule from MY2027 [S, `ev_vehicles.md`].

### 3.3 Onshoring and offshoring signals

**Onshoring:**
- Hyundai Metaplant GA builds Ioniq 5 and Ioniq 9; target 500k EV + hybrid capacity by 2028 [S snippet, Electrek Feb 2026].
- IEA: NA EV production +10% in 2025, "mainly driven by Korean carmakers ramping up their US production to avoid recent tariff hikes" [S, GEVO ch. 7].
- Scout (SC): production late 2027, deliveries 2028, 80-100k a year initially and 200k at full rate, largely EREV [S snippet, Electrek 17 Nov 2026; SC Daily Gazette 13 Nov 2026].
- Rivian GA: phase 1 of 300k by end-2028 [S, `ev_vehicles.md` Verification].
- Ford Louisville: midsize EV pickup in 2027 [S].
- Toyota KY three-row BEV and Honda Ohio: status not found in this pass. Honda cancelled its 0-Series US plans [S snippet, `ev_vehicles.md`].

**Offshoring / exits:**
- Mach-E stays in Mexico.
- GM Ramos Arizpe Equinox EV output fell ~82% (38,995 → 7,185) and Blazer EV ~80% [S snippet, Mexico Business News; period not stated].
- VW ID.4 Chattanooga ended Apr 2026 [S].
- Tesla Model S/X (Fremont) ended May 2026 [S].

**New import growth** comes from Japan: Toyota/Subaru/Nissan/Lexus BEVs at the 15% 232 rate [D from the 2026 Comtrade origin shift; model attribution J].

### 3.4 Case choice [J], BEV import share of US BEV sales (units)

| Case | 2030 | 2035 | Rationale |
|---|---|---|---|
| Low (offshoring) | 35% | 38% | Back to the 2024 level, then drifting toward the all-LDV import share |
| Central | **25%** | **28%** | 2026 run-rate (~24%) holds as Metaplant, Scout and Rivian ramp. Rises slowly as mainstream Japanese/Mexican models electrify. |
| High (onshoring) | 18% | 20% | Metaplant at scale, Toyota KY, Rivian GA, Scout, Ford Louisville |
| Net zero | 30% | 38% | At 90%+ EV share, EV imports converge on the all-LDV import share |

All-LDV import share is about half of sales [D]:
- HS 8703 imports were 7.69M units in 2024 and 7.17M in 2025 [S, Comtrade API].
- Light-vehicle sales were about 16M, of which about 3M are mostly US-built pickups under HS 8704 [J].

PHEV/EREV import share [J]:

| Case | 2030 | 2035 |
|---|---|---|
| Low | 80% | 70% |
| Central | 70% | 50% |
| High | 60% | 40% |
| Net zero | 65% | 45% |

It falls because the EREV trucks (Ram, Scout, Ford) are US-built.

## 4. Exports of US-assembled EVs

### 4.1 Data [S: UN Comtrade API, US reporter, partner detail; repo bulk file `data/raw/comtrade_bulk/comtrade_bulk_monthly_hs92_selected_reporters.csv` (World only) for monthly totals]

**BEV (HS 870380), US exports:**

| Year | Units | Value | Top destinations (units, $) |
|---|---|---|---|
| 2022 | 107,852 | $5.78bn | — |
| 2023 | 132,191 | $7.26bn | Canada 51,910 ($2.06bn); Germany 21,854 ($1.53bn); China 9,804 ($0.80bn); Belgium 7,268; Korea 6,793; Netherlands 3,548; Japan 2,544 |
| 2024 | 107,196 | $5.52bn | Canada 52,341 ($2.28bn, 49% of units); Germany 13,091 ($1.05bn); Taiwan ("Other Asia nes") 8,371; China 3,333; Belgium 2,963 |
| 2025 | 109,354 *(estimated qty)* → **~75k [D]** | $3.75bn | Value: Canada $1.02bn; Germany $0.75bn; Belgium $0.42bn; Sweden $0.23bn; Norway $0.12bn |
| Jan-Sep 2026 | 77,153 *(mostly estimated)* → **~50k [D]** | $2.57bn | Value: Canada $0.57bn; Germany $0.39bn; Mexico $0.21bn; Belgium $0.21bn |

**PHEV (HS 870360), US exports:**

| Year | Units | Value | Notes |
|---|---|---|---|
| 2023 | 151,124 | $4.79bn | Germany, Belgium, Canada, China, UK |
| 2024 | 127,551 | $3.99bn | Germany 20,029 ($1.17bn); Belgium 10,451; Canada 11,042; UK 5,855 |
| 2025 | 123,557 | $3.47bn | Germany 22,605 ($1.30bn, $58k/unit) |
| Jan-Sep 2026 | 73,521 | $2.08bn | |

**Quantity caveats [D/J]:**
- **2025-26 BEV quantities are Comtrade estimates.** They are imputed at a flat ~$27-35k per unit; months with reported quantities run $46-55k.
- I re-estimated from value [D]: 2025 $3.75bn / ~$50k (2024 reported average $51.5k) ≈ **75k** (range 65-85k). Jan-Sep 2026 $2.57bn / $50k ≈ 51k, about **70k annualised**.
- **Correction:** the repo bulk monthly file sums 2024 BEV exports to 156,834 because 9 months have estimated quantities. The annual reported figure is 107,196. `ev_vehicles.md`'s 2025 exports (107k Jan-Oct, 129k annualised) are inflated the same way.
- **Used vehicles are in these HS lines.** Destinations with unit values of $7-17k (UAE, Georgia, Dominican Republic, Lithuania) are used/salvage exports. They make up about 35-45k of PHEV units a year and about 5-7k of BEV.
- New PHEV exports are therefore about **75-85k a year** [D/J].

**Main exporters [J, from unit values and destinations; not confirmed by OEM data]:**
- **BEV to Canada ($34-44k):** Tesla Model 3/Y (Fremont/Austin). Hyundai Ioniq 5 from Metaplant from 2025. Also GM Cadillac (Spring Hill), Rivian, Lucid.
- **BEV to Germany/Belgium/Netherlands/Nordics ($70-80k in 2023-24):** Mercedes EQS/EQE SUV (Tuscaloosa), Tesla Model S/X (Fremont, ended May 2026), Lucid Air, and Cybertruck from 2025.
- **BEV to China (2023):** Tesla S/X; near zero after 2024.
- **PHEV to Germany/Belgium/UK/Korea ($55-61k):** BMW X5 xDrive50e (Spartanburg) and Mercedes GLE PHEV (Tuscaloosa).

**IEA cross-check** [S, GEVO 2026 ch. 7]: in 2025 the US supplied "almost half" of Canada's EV demand, equal to "more than 40% of US total exports". Consistent with Comtrade's 49% of 2024 BEV units.

**Why 2025-26 exports fell [J, supported by S snippets]:**
- Canada's 25% counter-tariff on non-CUSMA-compliant US vehicles, with a remission quota tied to Canadian assembly [S snippet, DesRosiers via advisor.ca]. Tesla supplied Canada from overseas plants.
- Canada's EV Availability Standard 2026 target was paused in Sep 2025 for review; no outcome found [S snippet, CBC / Electric Autonomy].
- The end of Tesla S/X production.
- Weaker premium EV demand in Europe.

### 4.2 Trade-policy facts for the export case (Dec 2026)

- **EU.** The EU-US framework regulation removes EU duties on US industrial goods, vehicles included, from mid-2026 until **31 Dec 2029**.
  - Parliament and Council agreed on 20 May 2026 [S, EP press release 20260518IPR43407; Commission 20 May 2026].
  - In force from about 1 Jul 2026 [S snippet, Thomson Reuters "EU-US tariff framework takes effect", Jul 2026]. The regulation number was given as (EU) 2026/1455 in a snippet only.
  - The Sullivan & Cromwell memo (Jun 2026, fetched) confirms that "vehicles" are covered, the 31 Dec 2029 end date and a broad suspension clause. It does not reproduce the Annex I CN list.
  - The prior EU duty on cars was 10% MFN [J, well-known CET rate, not re-checked].
  - The Commission can suspend the cuts if the US keeps steel/aluminium derivative tariffs above 15% after 31 Dec 2026 [S snippet].
  - **The zero tariff is temporary and conditional.**
- **Canada.**
  - 25% counter-tariff on non-CUSMA US vehicles; US-Canada talks collapsed on 21 Aug 2026 [S snippet, GoodCarBadCar 28 Aug 2026].
  - Chinese EV quota: 49,000 a year at the 6.1% MFN rate from 1 Mar 2026, half reserved for vehicles under C$35k [S snippet, Global Affairs Canada page (fetch failed, ECONNRESET); CBT News].
  - Canada's EV market: about 15% share in 2024 on about 1.9M sales ≈ 280k [S snippet / J].
- **Korea and Japan.** KORUS 0% on cars [J]. Japan has 0% car tariffs [J]. Both markets are small for US BEVs (2-4k units a year).

### 4.3 Export cases [J]

Historical BEV exports were 11-14% of derived US BEV production in 2023-24 [D: 2024: 107k / (1.30M − 0.47M + 0.107M = 0.94M) = 11%]. They are about 8% now (~70k / ~0.8M).

| Case | BEV exports 2030 / 2035 | PHEV exports 2030 / 2035 | Basis |
|---|---|---|---|
| Low | 50k / 50k | 50k / 50k | Canada counter-tariffs persist; EU zero tariff lapses after 2029; Mercedes/Tesla premium exports keep shrinking |
| Central | **125k / 200k** | **75k / 75k** | ~8% of US BEV output. About Canada at 2024 volume plus EU premium SUVs. |
| High (export opportunity) | 300k / 500k | 100k / 100k | ~11% of output, the 2024 ratio. Canada normalised: 20-30% EV share × ~1.9M × ~45% US supply ≈ 170-255k. EU zero tariff extended plus Hyundai/BMW/Mercedes US-built EV SUVs ≈ 100-200k. Middle East/Korea/other ≈ 30-50k. |
| Net zero | 300k / 500k | 100k / 50k | Same as high: allied markets electrify faster too |

US vehicle exports overall are large: HS 8703 exports were 2.45M units ($59bn) in 2024 including used [S, Comtrade API]. A 300-500k EV export case is therefore within the existing export channel.

## 5. MHDV (small line item)

**Actuals:**
- US electric truck sales of 17,000 in 2025, +25% [S, GEVO 2026 ch. 3]:
  - over 95% are medium freight trucks;
  - Rivian sold about 10k delivery vans (>3.5 t).
- About 12,000 electric trucks were *produced* in the US in 2025, with exports down 20%, mostly to Canada [S, GEVO ch. 7].
- CALSTART [S, `ev_vehicles.md`]: 12,996 ZETs deployed in H2 2025; 89% cargo vans.
- Tesla Semi: volume production since Sep 2026; 25k installed and 50k design capacity [S].
- BNEF: US truck electrification stays under 12% of sales by 2030 [S, EVO exec summary].

**Regulation:** the EPA repealed the GHG standards; California's ACT was revoked [S, GEVO].

**Pack sizes [J]:** vans/MFT 120-200 kWh; Semi ~800-900 kWh (IEA's TCO illustration uses an 800 kWh class 8 tractor [S, GEVO Annex]).

No ICCT, CALSTART, NACFE or BNEF US MHDV battery GWh projection was found in open sources.

| Case | 2030 GWh | 2035 GWh | Arithmetic [D/J] |
|---|---|---|---|
| Low | 4 | 5 | 20k × 150 kWh + 1k Semi × 0.85 MWh (2030); 25k × 150 + 2k × 0.8 (2035) |
| Central | **8** | **15** | 30k × 180 kWh + 3k Semi × 0.85 = 5.4 + 2.6 (2030); 45k × 200 + 8k × 0.8 = 9 + 6.4 (2035) |
| High | 14 | 32 | 40k × 180 + 8k × 0.85 (2030); 60k × 200 + 25k × 0.8 (2035) |
| Net zero | 40 | 120 | Unchanged from `net_zero_demand.md` |

US-built share is assumed to be ~100% (domestic OEMs; exports to Canada roughly offset imports) [J].

## 6. Derivation: US-assembled EV cell demand

**Formula:**

GWh = [S × s_BEV × (1 − m_BEV) + X_BEV] × kWh_BEV + [S × s_PHEV × (1 − m_PHEV) + X_PHEV] × kWh_PHEV + MHDV

where S = LDV sales (M), s = sales shares, m = import shares, X = exports (M units). Units × kWh gives GWh.

### 2030

| Case | Domestic BEV (M) | Domestic PHEV (M) | US BEV output (M) | US PHEV output (M) | BEV GWh | PHEV GWh | LDV | +MHDV | **Total** |
|---|---|---|---|---|---|---|---|---|---|
| Low | 15.0 × 0.07 × 0.65 = 0.68 | 15.0 × 0.02 × 0.20 = 0.06 | 0.68 + 0.05 = 0.73 | 0.06 + 0.05 = 0.11 | 0.73 × 80 = 59 | 0.11 × 22 = 2.4 | 61 | 4 | **65** |
| Central | 15.8 × 0.125 × 0.75 = 1.48 | 15.8 × 0.025 × 0.30 = 0.12 | 1.48 + 0.125 = 1.61 | 0.12 + 0.075 = 0.19 | 1.61 × 85 = 137 | 0.19 × 30 = 5.8 | 142 | 8 | **150** |
| High | 16.3 × 0.18 × 0.82 = 2.41 | 16.3 × 0.04 × 0.40 = 0.26 | 2.41 + 0.30 = 2.71 | 0.26 + 0.10 = 0.36 | 2.71 × 90 = 244 | 0.36 × 35 = 12.6 | 256 | 14 | **270** |
| Net zero | 15.8 × 0.34 × 0.70 = 3.76 | 15.8 × 0.06 × 0.35 = 0.33 | 3.76 + 0.30 = 4.06 | 0.33 + 0.10 = 0.43 | 4.06 × 78 = 317 | 0.43 × 25 = 10.8 | 328 | 40 | **368** |

### 2035

| Case | Domestic BEV (M) | Domestic PHEV (M) | US BEV output (M) | US PHEV output (M) | BEV GWh | PHEV GWh | LDV | +MHDV | **Total** |
|---|---|---|---|---|---|---|---|---|---|
| Low | 15.0 × 0.09 × 0.62 = 0.84 | 15.0 × 0.02 × 0.30 = 0.09 | 0.89 | 0.14 | 0.89 × 75 = 67 | 0.14 × 25 = 3.5 | 70 | 5 | **75** |
| Central | 16.0 × 0.20 × 0.72 = 2.30 | 16.0 × 0.05 × 0.50 = 0.40 | 2.30 + 0.20 = 2.50 | 0.40 + 0.075 = 0.475 | 2.50 × 80 = 200 | 0.475 × 35 = 16.6 | 217 | 15 | **232** |
| High | 16.5 × 0.32 × 0.80 = 4.22 | 16.5 × 0.06 × 0.60 = 0.59 | 4.22 + 0.50 = 4.72 | 0.59 + 0.10 = 0.69 | 4.72 × 85 = 402 | 0.69 × 40 = 27.8 | 429 | 32 | **461** |
| Net zero | 16.0 × 0.90 × 0.62 = 8.93 | 16.0 × 0.05 × 0.55 = 0.44 | 8.93 + 0.50 = 9.43 | 0.44 + 0.05 = 0.49 | 9.43 × 72 = 679 | 0.49 × 25 = 12.3 | 691 | 120 | **811** |

### Comparison with the current yml (GWh)

| | 2030 old → new | 2035 old → new | Main driver of the change |
|---|---|---|---|
| Low | 160 → **65** | 200 → **75** | IEA CPS stagnation plus 35-38% imports. The new low is below the 2025 actual (~87 GWh [D: 0.94M × 90 + ~0.12M PHEV × 20]) and near the 2026 run-rate (~72 GWh [D]). |
| Central | 220 → **150** | 270 → **230** | 15% EV not 17%; 25-28% of BEVs imported; smaller packs. Exports add 13 / 19 GWh. |
| High | 300 → **270** | 380 → **460** | 2035: 38% EV share, 20% imports, 500k BEV exports |
| Net zero | 450 → **370** | 1,200 → **810** | Import share (30% / 38%) removed; MHDV kept |

**Notes on the derivation:**
- **Sales-basis cross-check** [D] (same cases, zero imports and zero exports, LDV only): 2030 = 91 / 180 / 287 / 443; 2035 = 109 / 284 / 488 / 1,057. The old yml numbers track this sales basis closely. That confirms the old driver was US *sales*.
- **Export-opportunity sensitivity** [D] (central case with high-case exports):
  - 2030: (0.30 − 0.125)M × 85 + (0.10 − 0.075)M × 30 = +15.6 → **~165 GWh**.
  - 2035: (0.50 − 0.20) × 80 + 0.025 × 35 = +24.9 → **~257 GWh**.
- **Growth check** [D]: central 2030 needs US BEV output of 1.61M, against ~0.94M (2025) and ~0.80M (2026 annualised: 725k sales − 176k imports + ~50k exports = 0.60M × 4/3). That is about 19%/yr for 2026-30, below the IEA's ~25%/yr production rebound.
- **Not included** [J]:
  - US cells shipped to Mexican or Canadian assembly. IEA STEPS has US cell exports to Mexico [S, GEVO ch. 9]. This could add 5-20 GWh if Ramos Arizpe or Ontario lines source US cells. It can be added as a separate `ev_usmca` line if wanted.
  - Pack-level imports for US assembly (cells imported into US packs) do count as US cell *demand*. Whether that demand is met by US or partner cells is the model's supply question, not this driver.

## 7. Proposed parameter table (for `battery_chain.yml`)

| Case × year | LDV sales (M) | EV share | BEV / PHEV | kWh BEV / PHEV | BEV import share (PHEV) | Exports BEV / PHEV (k) | MHDV GWh | **GWh** |
|---|---|---|---|---|---|---|---|---|
| low 2030 | 15.0 | 9% | 7 / 2 | 80 / 22 | 35% (80%) | 50 / 50 | 4 | **65** |
| central 2030 | 15.8 | 15% | 12.5 / 2.5 | 85 / 30 | 25% (70%) | 125 / 75 | 8 | **150** |
| high 2030 | 16.3 | 22% | 18 / 4 | 90 / 35 | 18% (60%) | 300 / 100 | 14 | **270** |
| net_zero 2030 | 15.8 | 40% | 34 / 6 | 78 / 25 | 30% (65%) | 300 / 100 | 40 | **370** |
| low 2035 | 15.0 | 11% | 9 / 2 | 75 / 25 | 38% (70%) | 50 / 50 | 5 | **75** |
| central 2035 | 16.0 | 25% | 20 / 5 | 80 / 35 | 28% (50%) | 200 / 75 | 15 | **230** |
| high 2035 | 16.5 | 38% | 32 / 6 | 85 / 40 | 20% (40%) | 500 / 100 | 32 | **460** |
| net_zero 2035 | 16.0 | 95% | 90 / 5 | 72 / 25 | 38% (45%) | 500 / 50 | 120 | **810** |

**Knock-on for the model [J]:**
- The EV LFP shares (0.15 / 0.30) were set against 220 / 270 GWh. With about 35-45 GWh of LFP EV capacity, 2030 LFP could rise to ~0.25 at 150 GWh.
- The pipeline's 224 GWh trusted NMC output (`baseline.cells_nmc`) now exceeds central NMC demand (~125 GWh) by a wide margin. The 90% cap and utilisation assumptions should be re-checked.

## 8. Licences

| Source | Licence / terms |
|---|---|
| EIA AEO2026 (xlsx and API v2) | US public domain. The API was queried with EIA's public `DEMO_KEY`, which hit a rate limit for two cases (hm2026, lm2026 not retrieved). |
| IEA GEVO 2026 | Report text and figures CC BY 4.0 (marked on each page). The Global EV Data Explorer is under IEA non-CC terms. PDF via https://www.cleanenergyministerial.org/content/uploads/2026/05/globalevoutlook2026.pdf (IEA report, CEM-hosted). |
| BNEF EVO 2026 Executive Summary | © Bloomberg Finance L.P. "No portion ... may be reproduced ... or used as the basis of derivative works without prior written consent". Only headline numbers are cited here; do not republish charts or tables. |
| UN Comtrade | Comtrade terms of use (free with attribution; API via the user's subscription key). 2025-26 BEV export quantities are Comtrade estimates. |
| Cox/KBB | Proprietary, free web |
| Salata / S&P / press snippets | Copyright; cited as figures only |
| EP and Commission press releases | Reuse with attribution |
| CRS | Public domain |

Rhodium TAF: not used.

## 9. Open gaps

1. **PHEV import share and PHEV sales are inconsistent.** HS 870360 imports (208k in 2025; 139k Jan-Sep 2026) are close to or above plausible PHEV sales. A Census HTS-10 pull (needs a Census API key, not available in this session) would separate genuine plug-ins.
2. **Export quantities for 2025-26 are estimated.** A Census Schedule B 10-digit pull (8703.80.0010 new vs used) would fix both the units and the used-vehicle share.
3. **BNEF's 2035 US share** is not in open text; ~36% is interpolated.
4. **No open US MHDV battery GWh projection** exists; the MHDV figures are judgement.
5. **Toyota KY, Honda Ohio and Mercedes Tuscaloosa EQ status** for 2026 were not verified.
6. **Exporter attribution** comes from unit values. It is not confirmed by OEM shipment data.
7. **The EU zero tariff ends 31 Dec 2029** and can be suspended. The 2030-35 export cases assume extension (central) or not (low).

## Verification (second-source re-check of the 8 most important numbers)

1. **AEO2026 Table 38, 2030/2035 BEV + PHEV shares** (cb2026 38.9% + 9.7% / 55.0% + 9.7%; alttrnp 14.9% + 2.7% / 17.9% + 2.2%). **Confirmed** for cb2026: the xlsx (suptab_38) and the API give identical values. For alttrnp, the API is the only table source. The direction is confirmed by the AEO narrative (EV stock 40-46% with standards vs ~18% without in 2050; GCN coverage) and by Narrative_Figures.xlsx (alt-transport BEV stock share 15.2% vs 23.4% in 2030). **Confirmed (alttrnp: single table source).**
2. **BNEF EVO 2026: US 17% EV in 2030, 57% in 2040.** 17% is in the exec summary PDF and in InsideEVs, Bloomberg Government and Design News coverage. 57% / 2040 is in the exec summary text only. **Confirmed (2030); 2040 single primary source.**
3. **IEA GEVO 2026 STEPS: US ~one-fifth of car sales in 2035; CPS <10%.** Read in the IEA report PDF (p. 203). Second source: only a search summary of the IEA web chapter. **Confirmed in primary; second source is a snippet only.** The 2030 STEPS figure (~13.5%) is my derivation, not an IEA number.
4. **US BEV imports 2025 = 410,269 units; 36% / 32% / ~24% import share (2024 / 2025 / Jan-Sep 2026).** The Comtrade API annual figure agrees with the repo bulk monthly file (Jan-Oct 362,760; the Nov-Dec implied 47.5k matches the monthly run-rate). The IEA's "nearly 40%" covers BEV + PHEV: (410k + 208k) / (1.28M + ~0.3M) ≈ 39% [D]. **Confirmed; corrects `ev_vehicles.md`'s 435k annualised.**
5. **US BEV exports: 2023 132,191; 2024 107,196; 2025 ~75k.** 2023-24 annual reported quantities agree in the API and the repo annual file. The repo *monthly* file gives 156,834 for 2024 (estimated quantities). 2025 is value-based. **Corrected:** the 2024 monthly-sum and the `ev_vehicles.md` 2025 figures (107k Jan-Oct / 129k annualised) are overstated.
6. **Canada is the main BEV export market (49% of 2024 units).** Comtrade partner data agrees with the IEA GEVO 2026 ("more than 40% of US total exports" went to Canada). **Confirmed.**
7. **Mexico is the largest BEV import origin in 2025 (61% of BEV units); Japan leads in Jan-Sep 2026.** IEA: Mexico was "more than one-third" of US electric car imports in 2025. Comtrade BEV + PHEV gives 251k / 618k = 41% [D], consistent. The Japan 2026 lead rests on Comtrade only. **Confirmed (2025); 2026 single source.**
8. **US BEV pack averages 90 kWh, PHEV <20 kWh (2025).** Read in GEVO 2026 PDF p. 93. Recurrent gives MY2025 at 92.6 kWh [S snippet, `ev_vehicles.md`]. **Confirmed.**

**Also checked:**
- **Cox Q2 2026 at 247,226 (5.8%):** confirmed on the Cox page (fetched). The Q1 revised value is backed out, not published.
- **EU zero tariff on US industrial goods including vehicles until 31 Dec 2029:** confirmed by the Sullivan & Cromwell memo (fetched) and the EP/Commission press (snippets). The regulation number "2026/1455" and the start date of about 1 Jul 2026 are snippet-only, so **unverified**.
- **Canada's 49k Chinese EV quota at 6.1%:** two snippets (Global Affairs Canada page, CBT News). The fetch of the GAC page failed, so this is **unverified in primary**.
