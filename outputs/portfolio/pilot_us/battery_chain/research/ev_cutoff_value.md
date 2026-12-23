# Research note: what a cell cutoff does to US vehicle production, and how to value it

Lane: propagation, valuation, and vehicle-stage policy levers. Date 2026-12-18.
Tags: [S] sourced, [D] derived (arithmetic shown), [J] judgement.
I found most numbers through web search and read only one source in full (the Fed FEDS note). Treat the rest as snippet-level until someone opens the primary page. I used no Rhodium TAF numbers.

## 1. How input shortages reach vehicle output

**2021-23 semiconductor shortage (the best-documented case)**
- **US units lost:** more than 2 million light vehicles over 2021-22, measured against 2020Q4 output [S].
  - Output fell about 20% below 2020Q4 by 2021Q3 and did not recover until early 2023 [S].
  - Microcontroller lead times doubled, from 15 to 30 weeks [S].
  - Source: Fed FEDS Note "When the Chips Went Down", 2026-09-28, text and Figures 1-2. https://www.federalreserve.gov/econres/notes/feds-notes/when-the-chips-went-down-motor-vehicle-production-and-the-2021-2022-semiconductor-shortages-20260928.html (public domain)
- **How automakers cushioned it** (same note, Figures 3-5) [S]:
  - They shifted production toward high-margin trims; the share of low-MSRP output ran below trend from H2 2021 to mid-2023.
  - They removed features: infotainment take-up fell about 6 percentage points below trend for model year 2022.
  - Without the feature removal, the note estimates another 100-200k units would have been lost.
  - Takeaway: when an input is scarce, it goes to the highest-margin vehicles first. The note gives no elasticity of output to the input.
- **Global units and revenue:**
  - AlixPartners forecast 7.7M units and $210B of revenue lost in 2021 (September 2021 forecast; May was 3.9M / $110B) [S]. https://www.alixpartners.com/media-center/press-releases/press-release-shortages-related-to-semiconductors-to-cost-the-auto-industry-210-billion-in-revenues-this-year-says-new-alixpartners-forecast/ (press release; proprietary estimate, free to read)
  - That implies about $27k of revenue per lost unit: 210 / 7.7 [D].
- **GDP effect:**
  - In BEA's third estimate, motor vehicle output fell 38.4% (annualized) in 2021Q3 and subtracted 1.26 percentage points from real GDP growth of 2.3% [S]. https://apps.bea.gov/scb/issues/2022/01-january/0122-gdp-economy.htm (public domain)
  - The Fed industrial production release (G.17) shows motor vehicle and parts output down 6.6% in June 2021 and 7.2% in September 2021, attributed to chip shortages [S] (public domain).
  - Prices: the Cleveland Fed (EC 2021-17) linked the shortage to accelerating new-car prices and falling inventories [S], but gives no percentage in the snippet I saw. https://www.clevelandfed.org/publications/economic-commentary/2021/ec-202117-semiconductor-shortages-vehicle-production-prices

**2025 Nexperia chip disruption**
- Honda halted its Celaya, Mexico plant from 2025-10-28 (about 200k units a year of capacity, HR-V, mostly sold in North America). It halved output at Alliston, Ontario from 2025-10-27 [S]. https://mexicobusiness.news/automotive/news/honda-halts-mexico-production-after-losing-nexperia-chip-supply
- Honda attributed a 110k-unit cut in its FY to March 2026 to the shortage, with about ¥150B (about $1B) of operating profit impact [S] (Reuters via MarketScreener: https://www.marketscreener.com/news/honda-motor-cuts-guidance-on-nexperia-chip-shortage-ce7d5cd3d08ef424).
  - That is about $9k of private profit per lost unit: 1.0B / 110k [D].
- Honda's China plants stayed idle until 2026-01-19 [S] (Automotive World).
- Toyota reported limited impact. Nissan booked a ¥25B provision [S].

**2025 rare-earth magnet export controls**
- Ford idled Chicago Assembly (Explorer) for about one week in May 2025 after a supplier ran out of Chinese magnets [S]. https://fortune.com/2025/06/13/ford-ceo-says-rare-earth-supply-is-day-to-day-after-plant-halt/
  - Ford says it moved planned downtime forward, so the net loss is close to zero [S].
  - CEO Farley described supply as "hand-to-mouth", which suggests magnet buffers of days, not weeks [S/J].
- No US-wide unit-loss estimate exists.

**2025 Novelis aluminium fire (an analogue for a single-source input)**
- A fire at Novelis's Oswego plant on 2025-09-16 constrained F-Series output and led to suspension of the F-150 Lightning [S].
- Reported impact is about 100k trucks lost in 2025 and $1.5-2B, with Ford planning to recover more than 50k units in 2026 [S]. Sources disagree between "$1B in 2025" and "$1.5-2B through 2026". https://www.automotivelogistics.media/tier-suppliers/novelis-to-restart-oswego-aluminium-plant-early-after-fire-ford-to-increase-fseries-production-to-recover-up-to-1-billion-loss/2130548
  - That is $15-20k of profit per lost truck [D].
- Lesson: a single-source input with about 3-6 months of outage costs a large share of a model's output, and catch-up production recovers only part of it [J].

**Battery-specific stoppages**
These are older and smaller, and all are supplier-quality or ramp problems, not trade cutoffs:
- Jaguar I-Pace (Graz): one week in 2020, LG pack delivery [S]. https://electrek.co/2020/02/10/jaguar-pauses-i-pace-production-due-to-battery-shortages/
- Audi e-tron: 2020, battery supply bottleneck [S].
- GM Orion (Bolt): idled for weeks in 2021 after an LG cell defect recall [S].
- Rivian: in 2022 planned 25k units against more than 50k of equipment capacity because of supply constraints, mostly components; it switched the Standard pack to LFP to widen cell supply [S]. https://www.cnbc.com/2022/03/10/rivian-changing-battery-cells-to-lfp-following-tesla-and-high-nickel.html
- Stellantis and ACC (France): plant stoppages for lack of long-range batteries [S, date unclear].
- No US example exists of EV output lost to a cut in Chinese cell or material supply.

**Conversion factors for the model**

| Quantity | Value | Tag / basis |
|---|---|---|
| US average BEV pack | 90 kWh (2025) | [S] IEA GEVO 2026, EV batteries chapter (CC BY 4.0); config already uses 89 kWh (ICCT) |
| BEVs per GWh of cells | ≈ 11,100 | [D] 1e6 / 90 |
| PHEV pack | < 20 kWh | [S] IEA GEVO 2026 |
| PHEVs per GWh | ≥ 50,000 | [D] 1e6 / 20 |
| MD/HD battery truck pack | 200-600 kWh | [J], no source found; gives 1,700-5,000 trucks per GWh |
| Cell buffer at pack and assembly plants | about 3-14 days | [J]; no published data |
| Buffer of upstream materials at US cell plants | weeks to about 2 months | [J]; no published data |
| Share of a cell shortfall that becomes lost vehicles in year 1 | 0.6-0.9 | [J]: chip case shows reallocation to high-margin models and partial catch-up; FEDS note cushioning was about 5-10% of losses |
| Share of lost-BEV buyers who buy ICE/hybrid instead | 0.5-0.8 | [J], indirect evidence only: after credits ended, EV share fell from 10.5% (2025Q3) to 5.8% (2025Q4) while the total market held up, per Cox https://www.coxautoinc.com/insights/q4-2025-ev-sales/ (free to read, proprietary) |
| Days before a cell cutoff stops lines | buffer days plus transit (about 30-45 days from Asia by sea) | [J] |

**Scale check**
- US EV sales in 2025 were about 1.30M (7.8% share); Q4 was 234k (5.8%) [S] (Cox/KBB).
- That implies cells of roughly 1.3M × about 70-90 kWh ≈ 90-115 GWh [D], with the mix of BEV and PHEV assumed [J]. This is below the model's 220 GWh EV demand for 2030.
- MD/HD: 2,375 zero-emission vehicles were registered in 2025 out of 460,299 MHDVs (0.52%) [S]. ICCT US HDV market spotlight Q1-Q4 2025, https://theicct.org/wp-content/uploads/2026/04/ID-583-–-US-HDV-Q1–Q4-2025_market-spotlight_final.pdf (licence to confirm).
  - That is about 0.5-1.4 GWh a year [D] (2,375 × 200-600 kWh).
  - So MD/HD EV assembly is too small to change cutoff costs before 2030. Model it as a light-duty-only stage plus a small MD/HD line item [J].

## 2. The value of a lost vehicle to the US

**Gross measures**
- **Value added, NAICS 3361-3363** (vehicles, bodies and trailers, parts), 2024: $185.9B nominal [S]. https://fred.stlouisfed.org/series/USMVEHMANNGSP (BEA, public domain)
  - This comes from BEA's state GDP release; the national GDP-by-industry table may differ slightly.
- **US production:** autos plus light trucks averaged 9.92M at a seasonally adjusted annual rate in 2025 [S] (G.17 Table 3, January 2026 release). MD/HD trucks were 0.25M.
- **Value added per vehicle** ≈ $18-19k [D] (185.9B / 9.92M).
  - This is an upper bound for "assembly plus tier suppliers", because 3363 includes parts for export and aftermarket.
  - Value added for assembly alone (3361): no figure found.
- **Revenue:** about $27k per lost unit globally in 2021 [D, AlixPartners]. A lost US BEV is worth about $55k at transaction price [J; KBB average transaction price not checked].
- **Employment and wages (NAICS 3361):** about 286-298k jobs in 2024-25, with average hourly earnings of $39.49 [S]. https://www.bls.gov/iag/tgs/iagauto.htm (public domain)
  - Wage bill ≈ 290k × 2,000 h × $39.49 ≈ $23B, or about $2.3k per vehicle [D]. This counts only production and nonsupervisory hours, so it is low.
- **Multipliers:**
  - CAR's "Economic Contribution of the US Automotive Industry" (July 2024) gives about 3.37M total jobs including indirect and induced [S], via Wards. It is free to read and copyrighted; I did not open the PDF to get the multiplier per assembly job.
  - A University of Michigan study gives "4 jobs per auto job" [S, year not confirmed].
  - BEA RIMS II: $520 per region or $160 per industry; the May 2026 vintage uses 2017 benchmark I-O tables; BEA says it is shareable with attribution [S]. https://apps.bea.gov/regional/rims/rimsii/
  - BEA's national I-O total requirements tables are free (public domain) and should be used for the national supplier share. I did not extract the 3361 coefficient.

**Real social loss versus transfers**
The model counts national cost [J].
- **Real loss:**
  - Value added that goes unproduced, at the assembler and at domestic suppliers (indirect), while labour and capital sit idle.
  - Over a 1-3 year cutoff, most value added is real loss. Plants cannot be re-tooled to ICE quickly, except flexible lines, and catch-up is partial.
  - Use value added × (1 − catch-up share) × (1 − share of resources redeployed). Suggested 0.4-0.7 of gross value added in year 1, falling in year 3 as lines convert to ICE/hybrid [J].
- **Consumer side:**
  - Lost consumer surplus on EVs not bought. The price-deployment module already applies a Harberger triangle.
  - Plus extra emissions from ICE substitution, already in the emissions module. Do not count these twice.
- **Transfers** (exclude from national cost):
  - Federal and state taxes lost.
  - Unemployment insurance.
  - The wage share of value added, if workers find other jobs. For temporary layoffs it is part of the lost value added; do not add it again.
  - Induced multiplier effects (household spending). OMB Circular A-4 practice excludes secondary or multiplier effects at full employment [J; I have not checked which A-4 version currently applies].
  - Manufacturer profit losses (Ford Novelis $15-20k per truck, Honda Nexperia about $9k per unit) are part of value added, not an extra item.
- **Federal fiscal effect:** if the objective stays "federal PV cost", lost federal tax receipts from idle plants are a real cost to the Treasury but not to the nation. Report them as a separate line rather than in the objective [J].

## 3. Policy levers at the module, pack and vehicle stage

| Lever | Status at 2026-12 | Cost per unit | Tag / source / licence |
|---|---|---|---|
| 45X battery module | $10/kWh ($45/kWh if the module has no cells); module must be ≥7 kWh and, under OBBBA, include "all other essential equipment" | about $900 per 90 kWh BEV pack [D]; cells add $35/kWh = $3,150 [D]; together $4,050 per BEV, falling to 75% in 2030 ($3,038), 50% in 2031, 25% in 2032, 0 after 2032 [S/D] | [S] 26 USC 45X(b)(1)(K)-(L), (b)(3), (c)(5)(B)(iii) https://www.law.cornell.edu/uscode/text/26/45X (public domain) |
| 45X integrated-component rule | For tax years beginning after 2026-12-31, a stacked cell-plus-module claim needs both made in the same facility, with the secondary component ≥65% of direct material cost | Makes pack-only plants using imported cells lose stacking | [S] 45X(d)(4) as amended |
| 45X FEOC / material assistance | Applies to components sold after 2025-12-31; battery-component cost-ratio threshold 60% in 2026, rising (secondary sources say 85% by 2030) | Binary: credit lost if the ratio is below threshold | [S] IRS Notice 2026-15 https://www.irs.gov/newsroom/treasury-irs-provide-guidance-for-certain-energy-tax-credits-regarding-material-assistance-provided-by-prohibited-foreign-entities-under-the-one-big-beautiful-bill ; Treasury safe-harbor tables due 2026-12-31; year-by-year schedule not checked against 26 USC 7701(a)(52) |
| 30D / 45W | Ended for vehicles acquired after 2025-09-30 (OBBBA) | Was up to $7,500; early point-of-sale average $6,900 per sale [S] | White & Case OBBBA table; Treasury featured story (2024). History: 30D battery-component FEOC ban from 2024 and mineral FEOC ban from 2025 drove North American sourcing [S, statute] |
| DOE domestic manufacturing conversion grants (IRA §50143) | $1.7B selected for 11 plants (July 2024), 2,900 new and 15,000 retained jobs [S]. In October 2025 DOE weighed revoking about $1.1B; GM Lansing's $500M was restructured for hybrids; Stellantis $585M "under review" [S] | ≈ $95k per job created or retained; ≈ $590k per new job [D] (1.7B / 17,900; 1.7B / 2,900) | https://www.energy.gov/node/4842622 ; Wards / ESG Dive (public domain or free to read) |
| ATVM / LPO loans | BlueOval SK up to $9.63B (closed December 2024, 7,500 jobs; Ford and SK reportedly split the JV in late 2025 [unverified]); Rivian Georgia $6.57B (January 2025, 7,500 jobs, Phase 1 in 2028) [S] | Loan per job $1.28M and $0.88M [D]. Federal cost is the credit subsidy, not principal: 5-15% of principal [J] gives about $65-190k per job [D] | https://www.energy.gov/lpo/blueoval-sk ; https://www.energy.gov/lpo/rivian (public domain) |
| Section 232 tariffs and offset | 25% on imported autos and parts; 25% on MHDV from 2025-11-01; the 3.75%-of-MSRP offset on US-assembled vehicles is extended to 2030 [S] | Offset is a non-cash credit against parts-tariff liability: a transfer, not a federal outlay | https://www.trade.gov/section-232-tariff-offset-program-autos-mhdvs-and-engines (public domain) |
| State incentives | Hyundai Metaplant (Georgia): $1.8B rising to about $2.1B, for 8,100-8,500 jobs | ≈ $228k per job [S], or $250k on the $2.1B total [D] | AP / AJC / GPB (free to read). State money is not federal cost; treat as context |

**Federal levers that could keep lines running during a cutoff** [J]:
1. A module/pack 45X adder, or keeping cell-plus-module stacking for allied-cell packs.
2. A cell stockpile or allied offtake sized in days of assembly. 1 GWh ≈ 11k BEVs ≈ about 4 days of all US BEV output at about 1M a year [D: 1e6 / 250 working days ≈ 4k per day].
3. Conversion grants for flexible ICE/hybrid/EV lines. These turn lost output into substitution and cut real loss more than they save EV units.
4. ATVM for pack lines co-located with cell plants.

## 4. Suggested stage parameters (first pass)

| Parameter | Central | Range | Tag |
|---|---|---|---|
| kWh per light-duty BEV | 90 | 75-95 | [S] IEA GEVO 2026; ICCT 89 |
| Value added per lost vehicle, gross (assembly plus domestic parts) | $18.7k | $12-19k | [D] BEA/FRED value added / G.17 units; lower end [J] adjusts for parts exports |
| Social-loss share of value added, year 1 / year 3 | 0.6 / 0.3 | 0.4-0.8 / 0.1-0.5 | [J] |
| Federal tax per lost vehicle (separate fiscal line) | not estimated | — | gap |
| Cell buffer (days) | 10 | 3-30 | [J] |
| Catch-up share of lost units | 0.3 | 0-0.5 | [J]; Novelis ≈ 50k/100k [D] is a ceiling for a short outage |
| ICE/hybrid substitution share of lost BEV sales | 0.65 | 0.5-0.8 | [J] |

## 5. Open gaps (no data found)
- **Buffer days:** no published cell or pack days-on-hand for any US OEM. Only finished-vehicle days' supply exists (about 80 days industry-wide; EVs about 91 at one point, Cox).
- **Battery elasticity:** no estimate of vehicles lost per GWh of cells lost from a real event. Only the pack-size arithmetic above, plus chip-case evidence on reallocation.
- **US EV production:** 2025 EV production by plant and chemistry. Sales are known; production and the imported-cell share (for example CATL LFP in Ford and Tesla) are not. Wards/Omdia and S&P are paywalled.
- **Assembly value added:** BEA national value added for NAICS 3361 alone, and its I-O supplier share. Both are free from BEA but not yet extracted.
- **Treasury data:** full-year 30D/45W claims for 2024-25, and 45X module claims (no IRS Statistics of Income release found).
- **Grant and loan status:** final status of the DOE conversion awards and the BlueOval SK loan after the JV split. LPO credit subsidy rates are not public per loan.
- **MD/HD:** battery truck pack sizes and US BEV truck production. Only registrations (ICCT) and S&P projections behind a paywall (about 5k electric medium-duty units in 2025, via EPI).
- **FEOC schedule:** exact cost-ratio thresholds by year for battery components; check 26 USC 7701(a)(52) and the Treasury safe-harbor tables due 2026-12-31.
- **Fed GDP effect:** the FEDS note does not estimate a GDP effect. The BEA contribution of −1.26 pp in 2021Q3 is the only official number found.

## Licences
- Public domain (US government): BEA, BLS, Fed (G.17 and the FEDS note), FRED re-publication of BEA, DOE/LPO, IRS, Commerce/ITA, USC.
- IEA GEVO: CC BY 4.0.
- ICCT: free to read; licence to confirm.
- Free to read but proprietary (cite only, do not redistribute data): AlixPartners, Cox/KBB, CAR, news outlets.
- Paywalled: Omdia/Wards, S&P Global Mobility.
- RIMS II: purchased, BEA says it can be shared with attribution.
- Rhodium TAF: not used.


## Verification (adversarial check, 2026-12-18)

Corrections below override the figures above where they conflict.

I checked 17 claims: 7 confirmed, 9 corrected, and 1 batch of minor multipliers left unverified. The note's core sourced numbers hold up: the FEDS chip-shortage note (including the >2M units lost), BEA's −1.26 pp GDP effect in 2021Q3, the 45X module and cell amounts and phase-down, the end of 30D/45W after 2025-09-30, Cox's 2025 EV sales, IEA's 90 kWh BEV pack, ICCT's 2,375 ZE MHDVs, and Honda's Nexperia numbers.

Corrections that matter for the model:
1. The 45X integrated-component rule (from 2027) requires that 65% of a pack's direct material cost come from US-made primary components, made in the same facility. Packs using allied cells therefore lose stacking by statute. The note's "keep stacking for allied-cell packs" lever would need a change in law.
2. FEOC battery thresholds: 60% in 2026 and 85% in 2030 are confirmed, but sources conflict on 2027-2029. The '2026-12-31 safe-harbor tables' deadline is unverified.
3. The BlueOval SK JV was dissolved in December 2025 and DOE is reducing the $9.63B loan; Ford reportedly assumed about $3.8B, which is unconfirmed.
4. The Rivian loan was cut to about $4.5B in April 2026, and Phase 2 is outside its scope.
5. The DOE conversion grants were restructured toward hybrid/ICE, not revoked (GM Lansing, Stellantis $584.8M). The original award was 11 facilities in 8 states; a later DOE page says 13 facilities.
6. Section 232: 25% on MHDVs and 10% on buses from 2025-11-01. Autos are 15% for Japan and the EU (and reportedly Korea), not a flat 25%. The offset is the lesser of 3.75% of vehicle value and the parts-tariff liability, through 2030-04-30 for autos and 2030-10-31 for MHDVs. The rates actually in force in December 2026 are unconfirmed.
7. FRED's 2024 value added for NAICS 3361-3363 is now $190.9B, not $185.9B, so value added per vehicle is about $19.2k.
8. Novelis: no source supports '100k trucks lost'. The reported impact is up to $1B (Q3 2025), with a later $2B figure. The more-than-50k-unit 2026 recovery is confirmed.

Still unverified: the IEA GEVO 2026 and ICCT licences, the G.17 9.92M production figure, and the CAR and University of Michigan multipliers.

- [confirmed] FEDS Note 'When the Chips Went Down' (2026-09-28): more than 2M US light vehicles lost over 2021-22 against 2020Q4 output; output about 20% below 2020Q4 by 2021Q3; microcontroller lead times went from 15 to 30 weeks; infotainment take-up about 6 pp below trend for MY2022; feature removal avoided another 100-200k lost units | Caveat: the 100-200k figure is the note's own back-of-the-envelope estimate (roughly 10% of output was high-exposure, with the observed 20% loss rate applied to it). It should not be presented as an estimated cushioning share. | https://www.federalreserve.gov/econres/notes/feds-notes/when-the-chips-went-down-motor-vehicle-production-and-the-2021-2022-semiconductor-shortages-20260928.html (fetched)
- [confirmed] BEA third estimate: motor vehicle output fell 38.4% (annualized) in 2021Q3 and subtracted 1.26 pp from real GDP growth of 2.3% |  | https://apps.bea.gov/scb/issues/2022/01-january/0122-gdp-economy.htm, Table 1 line 33 (fetched)
- [corrected] Value added for NAICS 3361-3363 in 2024 was $185.9B nominal (FRED USMVEHMANNGSP), giving about $18.7k of value added per vehicle (185.9B / 9.92M) | The current FRED vintage shows $190.89B for 2024 (millions of dollars, NSA), not $185.9B. The value added per vehicle becomes about $19.2k [D: 190.89B / 9.92M]. The 9.92M G.17 production figure was not checked. Also note that 3361-3363 includes parts made for export and the aftermarket, so the result is an upper bound, as the note says. | https://fred.stlouisfed.org/series/USMVEHMANNGSP (fetched 2026-12-18)
- [confirmed] 45X: battery module $10/kWh ($45/kWh with no cells); cell $35/kWh; module must be at least 7 kWh and include all other essential equipment; phase-down to 75% in 2030, 50% in 2031, 25% in 2032 and 0 after 2032 | Add the (b)(4) cap: the capacity-to-power ratio is limited to 100:1. It does not bind for EV packs. The dollar arithmetic ($900 + $3,150 = $4,050 per 90 kWh pack) holds only when cell and module are stacked. See the integrated-component row for when stacking is still allowed after 2026. | 26 USC 45X(b)(1)(K)-(L), (b)(3), (c)(5)(B)(iii), https://www.law.cornell.edu/uscode/text/26/45X (fetched)
- [corrected] 45X integrated-component rule: for tax years beginning after 2026-12-31, a stacked claim needs both components made in the same facility, with the secondary component at least 65% of direct material cost | The 65% test is not about the secondary component's own share of cost. At least 65% of the secondary component's total direct material costs must come from primary components mined, produced or manufactured in the United States, and the primary component must be integrated in the same facility. A pack plant using imported (including allied) cells therefore fails stacking twice. Allied-cell packs lose the stacked credit by statute, so 'keeping stacking for allied-cell packs' would need a change in law. | 26 USC 45X(d)(4) as amended by OBBBA, https://www.law.cornell.edu/uscode/text/26/45X (fetched)
- [corrected] 45X FEOC/material-assistance cost-ratio threshold for battery components is 60% in 2026, rising to 85% by 2030; guidance is IRS Notice 2026-15 | 60% in 2026 and 85% in 2030 are confirmed by several law-firm summaries. The intermediate years conflict: some summaries say +5 pp a year (65/70/75), while McGuireWoods lists 65/70/80 for 2027-2029. Read 7701(a)(52) directly before coding the schedule. Notice 2026-15 was issued 2026-02-12 and is interim guidance. It lets taxpayers use the 2023-2025 domestic-content safe-harbor tables, with an identification safe harbor, a cost-percentage safe harbor and a certification safe harbor. Proposed regulations are still pending. I found no evidence of new 'safe-harbor tables due 2026-12-31', so treat that date as unverified. | Notice 2026-15 summaries: KPMG https://kpmg.com/us/en/taxnewsflash/news/2026/02/notice-2026-15-guidance-energy-tax-credits-material-assistance-prohibited-foreign-entities.html ; McGuireWoods https://www.mcguirewoods.com/client-resources/alerts/2026/3/irs-releases-initial-feoc-guidance-answers-key-questions-leaves-others-unanswered/ ; Miller & Chevalier; 26 USC 7701(a)(52)(D)
- [confirmed] 30D/45W ended for vehicles acquired after 2025-09-30 (OBBBA) | The $6,900 average point-of-sale figure was not checked. | OBBBA (P.L. 119-21) termination of 30D/25E/45W for vehicles acquired after 2025-09-30; consistent with Cox Q4 2025 commentary on the post-credit sales drop
- [confirmed] US EV sales 2025 about 1.30M (7.8% share); Q3 2025 share 10.5%; Q4 2025 234k (5.8%) | This was confirmed through search snippets, not by opening the full page. Cox projects about an 8% share in 2026. | Cox Automotive https://www.coxautoinc.com/insights/q4-2025-ev-sales/ (via search snippets: full year just under 1.3M, 7.8% versus 8.1% in 2024, Q4 234k down 46% quarter on quarter)
- [confirmed] IEA GEVO 2026: US average BEV pack 90 kWh (2025), PHEV under 20 kWh; licence CC BY 4.0 | Both figures are confirmed (about 5% growth in 2025). The CC BY 4.0 licence was not checked for the 2026 edition. Check the report's terms page; some IEA products are CC BY-NC-SA. | https://www.iea.org/reports/global-ev-outlook-2026/electric-vehicle-batteries
- [confirmed] ICCT: 2,375 ZE MHDVs registered in 2025 out of 460,299 (0.52%) | Add that ZE registrations were down 15.5% from 2024, that buses were 37.5% of ZE MHDVs, and that ZE heavy-duty trucks numbered only 875. Truck-only ZE volume is therefore even smaller than the note implies. Licence still not confirmed. | https://theicct.org/wp-content/uploads/2026/04/ID-583-–-US-HDV-Q1–Q4-2025_market-spotlight_final.pdf
- [corrected] Section 232: 25% on imported autos and parts; 25% on MHDV from 2025-11-01; 3.75%-of-MSRP offset extended to 2030 | The offset is the lesser of 3.75% of the value of eligible US-assembled vehicles and the manufacturer's 232 parts liability. It runs to 2030-04-30 for autos and engines and to 2030-10-31 for MHDVs. MHDVs and key MHDV parts are at 25% from 2025-11-01, and buses at 10% (the note omits buses). '25% on autos and parts' overstates current rates: under the framework deals, Japan and the EU (and reportedly Korea) are at 15% total on autos, and USMCA-qualifying content has separate treatment. I found no source confirming the rates in force in December 2026, so 'rates as of 2026-12' is unverified. | https://www.trade.gov/section-232-tariff-offset-program-autos-mhdvs-and-engines (fetched); Proclamation 10984 (2025-10-17); C.H. Robinson and S&P summaries
- [corrected] BlueOval SK ATVM loan up to $9.63B (closed December 2024, 7,500 jobs); Ford and SK reportedly split the JV in late 2025 [unverified in note] | The JV split is confirmed: announced December 2025, with SK On taking Tennessee and Ford taking both Kentucky plants. DOE said it would reduce the loan. One unofficial source says Ford assumed about $3.805B at 4.814%, with interest-only payments to January 2030 and maturity in 2040. That reduced amount is unconfirmed by DOE. Do not use $9.63B or loan per job ($1.28M) as current. | https://www.energy.gov/lpo/blueoval-sk ; Bloomberg 2025-12-11; Utility Dive/Wards https://www.utilitydive.com/news/ford-skon-dissolving-blueoval-sk-ev-battery-joint-venture/808012/ ; CBT News 'US DOE trims $9.6B loan'
- [corrected] Rivian Georgia ATVM loan $6.57B (January 2025, 7,500 jobs, Phase 1 in 2028) | In April 2026 the loan was amended down to about $4.5B (just over $4.0B principal plus $494M capitalized interest), from $6.57B ($5.975B principal plus $592M interest). Phase 2 is now outside the loan scope, and the first draw is expected in early 2027. The loan-per-job arithmetic must be redone, and the 7,500-job figure may no longer apply. | TechCrunch 2026-04-30 https://techcrunch.com/2026/04/30/rivian-downsizes-doe-loan-to-4-5b-while-boosting-capacity-of-georgia-factory/ ; AJC April 2026
- [corrected] DOE domestic manufacturing conversion grants: $1.7B for 11 plants (July 2024), 2,900 new and 15,000 retained jobs; October 2025 DOE weighed revoking about $1.1B; GM Lansing $500M restructured for hybrids; Stellantis $585M under review | The July 2024 figures are confirmed (11 facilities, 8 states, 2,900 jobs created, 15,000 retained). A later DOE page cites over $1.8B for 13 facilities in 10 states. The programme was restructured rather than revoked wholesale: GM Lansing went to hybrids (confirmed), and Stellantis's $584.8M (Belvidere and Kokomo) is being modified toward non-EV operations, with no funds received yet. In practice the grants now fund ICE and hybrid conversion, which supports lever 3 but weakens 'EV conversion' cost per job as a benchmark. | DOE 2024-07-11 announcement (via Utility Dive, Electrek, EnergyTech); Wards/ESG Dive on GM and Stellantis; Free Beacon on restructuring; TechCrunch 2025-10-20 on DOE cancelling over $700M of manufacturing grants
- [confirmed] Honda Nexperia: 110k-unit cut in FY to March 2026 and about ¥150B (about $1B) operating-profit impact, giving about $9k of private profit per lost unit | Wards attributes the 110k units to North America specifically. The ¥150B chip impact is separate from the overall forecast cut (¥700B to ¥550B), which also reflects EV one-offs and weak Asian demand. The figures are from 2025-11-07 guidance, and later revisions were not checked. | Reuters via MarketScreener https://www.marketscreener.com/news/honda-motor-cuts-guidance-on-nexperia-chip-shortage-ce7d5cd3d08ef424 ; Wards https://www.wardsauto.com/news/honda-fy2026-first-half-2025-financial-results/804980/
- [corrected] Novelis Oswego fire (2025-09-16): about 100k trucks lost in 2025 and $1.5-2B, with Ford recovering more than 50k units in 2026; $15-20k profit per lost truck | The more-than-50k-unit 2026 recovery and the fire date are confirmed. A second fire hit the same area, and the hot mill restarted around 2026-06-08. No source found supports '100k trucks lost'. The impact was reported as up to $1B (Q3 2025), with a later report of $2B. Treat the 100k units and the $15-20k per truck as unverified. The catch-up ceiling of about 0.5 depends on the 100k figure. | https://www.automotivelogistics.media/tier-suppliers/novelis-to-restart-oswego-aluminium-plant-early-after-fire-ford-to-increase-fseries-production-to-recover-up-to-1-billion-loss/2130548 ; S&P AutoTechInsight; CBT News
- [confirmed] BLS NAICS 3361: about 286-298k jobs in 2024-25; average hourly earnings $39.49 | $39.49 is the 2025 annual average for production and nonsupervisory workers in 3361 (3361-3363 combined is $32.80, with about 597k employees). The table columns were garbled in the snippet, so the 285.8-297.4k range should be pulled directly from the CES series. | https://www.bls.gov/iag/tgs/iagauto.htm (search snippet)
- [unverified] Uncited multipliers: CAR 3.37M total jobs; University of Michigan '4 jobs per auto job'; BEA G.17 2025 autos plus light trucks 9.92M SAAR | None of these were checked against primary sources. Do not use the University of Michigan multiplier. Pull the 9.92M figure from G.17 Table 3 directly. | not checked in this pass
