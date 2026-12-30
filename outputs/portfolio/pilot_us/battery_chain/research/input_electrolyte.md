# Electrolyte and LiPF6 salt: do they limit US cells in a one-year China cutoff?

Accessed 2026-12-28 unless stated. [S] sourced, [D] derived, [J] judgement. "Snippet" means I read a search summary, not the page.

**Answer.** The mixing plants are close to enough. The salt is not. US and allied salt would support about 43% of the electrolyte needed for all 380 GWh in 2035 if shared evenly. If NMC cells are served first, because they use less electrolyte per GWh, it supports about 219 GWh (58% of demand). Both are below the 80% target. The salt is likely to be a binding input.

## Values for the model (2035)

| Quantity | Low | Middle | High | Tag |
|---|---|---|---|---|
| Electrolyte per GWh, NMC cells (kt) | 0.35 | 0.50 | 0.80 | [D/J] |
| Electrolyte per GWh, LFP cells (kt) | 0.95 | 1.15 | 1.45 | [D/J] |
| Salt per tonne of electrolyte (t) | 0.115 | 0.13 | 0.15 | [D] |
| Trusted US electrolyte (kt/yr) | 150 | 255 | 325 | [D/J] |
| Allied electrolyte to US plants (kt/yr) | 10 | 30 | 70 | [J] |
| Trusted US salt (kt/yr) | 3 | 7 | 13.5 | [D/J] |
| Allied salt to US plants (kt/yr) | 2 | 10 | 22 | [J] |
| China share, salt used by Korean and Japanese electrolyte makers | 0.55 | 0.75 | 0.90 | [D/J] |
| China share, electrolyte used by Korean and Japanese cell makers, including Chinese salt inside it | 0.57 | 0.79 | 0.93 | [D/J] |

High intensity is adverse. High China share is adverse. Low supply is adverse.

US needs [D]: 325 kt of electrolyte (range 257-439) and 42 kt of salt (30-66) for 380 GWh. At 80% of demand: 260 kt and 34 kt.

## 1. Intensity

| Evidence | NMC, kg/kWh | LFP, kg/kWh |
|---|---|---|
| Pack teardowns, no losses (gdp_jobs_recipes.md) | 0.33 | 0.95-1.18 |
| Pouch-cell filling ratio (same file) | 0.27 | - |
| Argonne GREET 2018 battery recipes [D from mass shares; the table extracts badly] | about 0.75 (NMC111) | about 1.4 |
| Middle used here, with losses | 0.50 | 1.15 |

- The house note's corrected NMC figure is about 0.45. I use 0.50 because US plants also make cylindrical and larger-format cells [J].
- Salt share: Sunyes Zhongning's 5 kt of LiPF6 is said to make about 35 kt of electrolyte, or 14% [S]. A commercial audit gives 12.3% (snippet).

## 2. US plants

The full list is in `input_electrolyte_plants.csv`.

- **Electrolyte.** Six Korean- or Japanese-owned plants are listed as operating, with 273 kt of nameplate (corrected from 253: Enchem Georgia is 40 kt, not 20). At 80% utilisation [J] that is 218 kt. Anthro adds 8 kt and the rest of Enchem's Georgia expansion (130 kt at 0.30) 31 kt. Low uses 65% utilisation, no new plants and no Soulbrain Kokomo, whose start is not confirmed. High uses 90% and a 0.60 chance of the expansion.
- **Left out:** Tinci (200 kt) and Capchem (300 kt), both Chinese-controlled.
- **Salt.** One real project: Orbia, St. Gabriel, Louisiana. DOE's assessment gives 10 kt a year. DOE cleared it in June 2026. One trade report says ground was broken on 10 December 2026 and no start date was given (snippet). Low uses a 0.50 chance and 60% utilisation. High adds half of a 10 kt Enchem plant.

**Where US mixing plants get their salt**

- Orbia's lawyers say China has over 96% of the US market and about 95% of world output [S, but an interested party].
- US imports under HS 2826.90, the code that holds LiPF6, were 9.2 kt from China in 2025, 0.21 kt from Korea and at most 0.2 kt from Japan [S, Comtrade; the code also holds other fluorine salts].
- Dongwha buys from PGT (Korea) for regulated markets and signed an exclusive deal with a Chinese salt maker in May 2026 for others [S].
- Enchem plans a China-free chain from 2027 based on its Saemangeum plant. That plant is now 40% built, cut to 10 kt, and due in 2028 [S].
- I found no disclosure for Soulbrain, Duksan or MU Ionic. **Gap.** Soulbrain's parent has a planned salt venture with China's Do-Fluoride, and a purchase memorandum with PGT [S].

## 3. Allied salt for US buyers

| Step | kt/yr |
|---|---|
| Expected 2035 output of Korean, Japanese and Indian plants [D/J] | 22 |
| Less salt for cells made in Korea and Japan: about 140 GWh [J] | -12 |
| Left for US buyers | about 10 |

- This leaves out salt already inside allied electrolyte and allied cells.
- Actual 2025 flows from Korea and Japan were under 0.5 kt. The 10 kt depends on plants that are new or unfinished.
- Low (2 kt) assumes the Saemangeum plant fails and Chinese hydrogen fluoride is cut off. High (22 kt) assumes the new plants run and Korea and Japan send most output to the US.

## 4. Chinese dependence further up

**Partner share of salt from China, 2025 [D].** Korea about 0.87: 4.87 kt from China, against 5.57 kt used. Japan about 0.67. Weighted 60/40, that is 0.79. I use 0.75 after working stocks, as the house file does for graphite. Korean and Japanese salt output (1.5 and 2.5 kt) is my judgement.

**Partner cells.** I assume 15% of the electrolyte bought by Korean and Japanese cell makers is Chinese-made [J]. With Chinese salt in the rest: 1 - 0.85 x 0.25 = 0.79. That is slightly above graphite (0.75), so the salt could replace graphite as the tightest input for partner cells. The difference is smaller than the error.

**Hydrogen fluoride: the hidden problem.** LiPF6 is made from it.

| Importer, HS 2811.11, 2025 | China share of tonnes |
|---|---|
| Korea | 79% |
| Japan | 97% |
| United States | China not among the top five; Mexico 76% |

- So "non-Chinese" Korean and Japanese salt can still stop in a cutoff. Korea has roughly 23 kt from other sources, but chipmakers need it too.
- The model has no link for this. If it halves allied salt to 5 kt, the electrolyte supported falls from about 43% to 31% of need. **Run this as a sensitivity.**
- Orbia is better placed because North America has its own hydrogen fluoride supply.

**Solvents and additives.** Yes, a further dependence, but less certain.

- Solvents are about 85% of electrolyte. China supplied 45% by weight of US imports in the broad code that holds EC, DMC and EMC (HS 2920.90) in 2025, 75% of Japan's and 90% of Korea's [S].
- UBE's Louisiana plant (100 kt DMC, 40 kt EMC made from it) was due to start in November 2026. I could not confirm that it did.
- I found no US battery-grade EC capacity figure.
- VC and FEC are a few percent of electrolyte, but LFP cells need VC. The large makers I found are Chinese. I found no trustworthy share. **Gap.**

## 5. China's share, stockpiling, substitutes

- **World share:** about 95% of LiPF6 capacity (371 of 390 kt at end 2024, EVTank, snippet).
- **Salt stockpile:** workable. It is a solid that must stay sealed, dry and cool. I found no maker's shelf life; assume about a year with rotation [J]. Filling the central gap at 80% of demand takes about 17 kt. At $10-20/kg [J] that is $170-340m, before storage. The Chinese price was about $13/kg in November 2026 (SunSirs, snippet).
- **Electrolyte stockpile:** poor. It degrades faster and is a flammable liquid.
- **Substitutes:** LiFSI can replace part of the salt, but China leads there too. Nippon Shokubai's 3 kt Japanese plant is due in 2028. Solid or sodium-based cells are not a 2035 answer at this scale.

## Foreign-entity rules

- US-made cells need 60% non-prohibited material cost in 2026, rising to 85% from 2030 (current_law.md). Electrolyte is a small cost share, so a cell can contain Chinese salt and still pass. The rule encourages non-Chinese salt but does not force it.
- The cell credit ends after 2032, so it gives no direct push in 2035. The storage investment credit lasts for projects started through 2033, with reductions after.
- Korean press says most North American customers will restrict Chinese salt from 2027 (snippet).
- Orbia's trade case against Chinese LiPF6 was filed in March 2026 and withdrawn in April. No duties came from it.

## 6. What would change the answer

1. **Orbia's start date and signed customers.** It is almost all of the US salt figure.
2. **Whether Saemangeum gets financed.** It is a fifth of expected allied output.
3. **Salt origin by US mixing plant.** Customs records or a supplier survey would settle it.
4. **Where Korean and Japanese salt makers get hydrogen fluoride.**
5. **Measured electrolyte per GWh in US storage cells.** LFP is about 73% of electrolyte demand.

## Weakest numbers

1. **Allied salt to the US (10 kt).** A subtraction of two rough numbers. Current trade is under 0.5 kt.
2. **Kanto Denka's extra 2.6 kt.** The 5.4 kt is now confirmed by the company. The step to 8 kt waits on demand.
3. **Allied electrolyte to the US (30 kt).** Judgement only. The trade code is too broad to check it.
4. **Partner China shares.** They rest on assumed domestic output and a mixed trade code.
5. **US electrolyte nameplates.** From NAATBatt; Soulbrain's notes there are plainly mis-copied between rows.
6. **The 80% utilisation.** What plants could run at if cells were built, not what they run at now.

## Sources

- DOE environmental assessment EA-2236: https://www.energy.gov/sites/default/files/2026-06/final-ea-2236-mexichem-2026-06.pdf
- Orbia groundbreaking (snippet; page refused): https://constructionreviewonline.com/orbia-breaks-ground-on-400m-lipf6-battery-materials-plant-in-louisiana/
- Trade case start: https://www.federalregister.gov/documents/2026/03/10/2026-04617/lithium-hexafluorophosphate-from-china-institution-of-antidumping-and-countervailing-duty ; end (snippet): https://www.federalregister.gov/documents/2026/04/23/2026-07875/lithium-hexafluorophosphate-from-china
- Orbia's lawyers, market shares: https://www.wiley.law/pressrelease-Wiley-Files-Trade-Petitions-on-Behalf-of-Orbia-to-Address-Unfair-Dumping-and-Subsidies-of-Lithium-Hexafluorophosphate-from-China
- UN Comtrade API, HS 2826.90, 2920.90, 2811.11, imports 2023-25: https://comtradeapi.un.org/data/v1/get/C/A/HS
- PGT and Dongwha: https://www.fastmarkets.com/insights/south-korean-battery-suppliers-expand-as-us-buyers-seek-china-alternatives/ ; https://www.news2day.co.kr/article/20261208500261 ; https://news2day.co.kr/article/20261214500192
- Dongwha's Chinese deal: https://www.koreatimes.co.kr/amp/business/companies/20260514/dongwha-electrolyte-secures-exclusive-lithium-salt-supply-deal-with-chinese-producer
- Saemangeum plant: https://dealsite.co.kr/articles/166492 ; Enchem's 2027 plan: https://view.asiae.co.kr/en/article/2025122909313870979
- Enchem customers restricting Chinese salt (snippet; the search did not say which of its results held this): https://www.fnnews.com/news/202602020955313392
- Korean hydrogen fluoride: https://www.trendforce.com/news/2026/05/19/news-anhydrous-hydrogen-fluoride-supply-tightens-raising-concerns-across-semiconductor-materials-chain/
- World capacity (snippet): https://metal.com/en/newscontent/103222503
- Battery recipes: https://greet.anl.gov/files/update_bom_cm ; salt share audit (snippet): https://energy-solutions.co/supply-chain/batteries/lipf6-electrolyte-salt-and-solvent-concentration
- UBE: https://ube.com/ube/en/news/2025/0217.html (snippet)
- Japan cell output of 80 GWh (snippet): https://www.asiae.co.kr/en/article/2024090610215960349
- Repository (read only): naatbatt_components.csv, naatbatt.md, gdp_jobs_recipes.md, china_content.md, current_law.md, battery_chain.yml

## Verification (second reader, 2026-12-28)

**Result.** Salt still limits cells. Even if every tonne of expected allied salt came to the US (22 kt) on top of US output (7 kt), the 29 kt would be below the 34 kt needed at the 80% target. Mixing capacity is a little better than first stated. Figures above are already corrected.

| Figure | Verdict | What was found |
|---|---|---|
| Orbia 10 kt/yr | Confirmed | DOE assessment text, opened locally. It also gives 31 months to build, so output before mid-2029 is unlikely. It should not be counted in full for 2030 |
| Orbia groundbreaking, 10 December 2026 | Unverified | One trade site (snippet). No company statement found |
| China over 96% of US market, about 95% of world | Confirmed as a claim | Law firm page opened. They are the petitioner's estimates |
| Kanto Denka 5.4 kt | Confirmed, source upgraded | Company results presentation, slide 20. It shows a step to 8.0 kt, with start timing "decided by demand". Extra 2.6 kt added at 0.80 x 0.80 [J]: +1.7 kt |
| Allied salt to the US, 9 kt | Corrected to 10 (2 / 10 / 22) | 21.8 less 11.8. The earlier 1 kt rounding-up is dropped |
| Japanese salt output 2.5 kt | Supported | Read off the Kanto Denka chart (slide 25): own sales roughly 2 to 2.5 kt in 2024-25 |
| Foosung 4 kt | Confirmed | Broker note opened: 2 kt line expected at full use from Q2 2026, second 2 kt line due in 2026. It says a new process could more than double output from 2027; not counted |
| PGT 5 kt, 1.19 kt in 2026, 3.25 kt in 2027 | Confirmed | Fastmarkets page opened |
| Saemangeum 10 kt, 40% built, 2028 | Confirmed, wording corrected | The article calls 10 kt a first stage, not a cut. Older plan was 50 kt. Financing still under negotiation |
| Nippon Shokubai 3 kt, July 2028 | Date corrected | METI's revised approval says December 2028 and 21.4 GWh/yr equivalent (snippet). No effect on 2035 |
| Chunbo LiFSI, Korea | Omission | Pilot production since Q1 2026, low use, first US sales (page opened). Tonnage not found; not counted, supports the high case |
| Stella Chemifa, Morita, Central Glass salt in Japan | Gap | No capacity found |
| Enchem Georgia 20 kt | Corrected to 40 | Asiae, January 2024 (snippet). A 2025 article gives 150 kt without saying for which sites. NAATBatt's 20 kt row dates from 2023 |
| Dongwha 86 kt | Confirmed | Fastmarkets page opened. Commercial ramp only since H2 2026 (snippet) |
| Duksan 60 kt | Confirmed (snippet) | Another snippet says 100 kt. At least 10 kt over 2025-27 is contract work for Tinci of China; it ends before 2035 |
| Soulbrain Kokomo 40 kt | Unverified | No capacity or start date found outside NAATBatt. Removed from the low case |
| Trusted US electrolyte 245 kt | Corrected to 255 (150 / 255 / 325) | 273 x 0.80 + 7.7 + 130 x 0.30 x 0.80 = 257 |
| UBE Louisiana solvent start | Unverified | Planned for November 2026; no report of a start |
| Trade figures for salt, hydrogen fluoride and solvents | Confirmed | Recalculated from the saved Comtrade pull |
| Partner China share of salt, 0.79 cut to 0.75 | Arithmetic confirmed | Korea 0.87, Japan 0.67. The trade code also holds other salts |

**Cautions for the model builder**

1. **The two allied assumptions pull against each other.** The allied figure sets aside 12 kt so that Korean and Japanese cells need no Chinese salt. The partner share (0.75) then assumes they lose three quarters of it. If partners really keep only a quarter, about 19 kt could go to the US and cover would rise from 0.43 to about 0.64. Salt still limits cells. Run it as a sensitivity.
2. **The partner share is a 2025 figure used for 2035.** New allied plants would lower it.
3. **A share of 0.79 would replace graphite (0.75) as the tightest input for partner cells.** The house survival figure of 0.25 was set to match graphite. Do not let a judgement this rough move it without saying so.
4. **Lithium fluoride is another hidden link.** Orbia needs about 2.2 kt a year, delivered in sea containers; the origin is not stated. China supplied 55% by weight of US imports in the code that holds it (HS 2826.19) in 2025.

Added sources: Kanto Denka results presentation (company presentation; link not recorded); https://stock.pstatic.net/stock-research/company/63/20260423_company_271446000.pdf (opened); https://news.mtn.co.kr/article/2026122116065271830 (opened); https://www.asiae.co.kr/en/article/2024012508342937399 (snippet); https://www.meti.go.jp/policy/economy/economic_security/battery/battery_20_1.pdf (snippet; which METI file holds the revised date was not checked); https://www.sunsirs.com/uk/detail_news-37598.html (snippet).
