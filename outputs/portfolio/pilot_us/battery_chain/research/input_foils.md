# Battery foils: US_CU_FOIL and US_AL_FOIL (screen inputs)

Prepared 2026-12-28. All web sources accessed 2026-12-28. Tags: [S] sourced, [D] derived, [J] judgement. "Snippet" means the figure rests on a search summary; the page itself was not opened. Units: kt/yr of battery-grade foil.

## Answer

- **Copper foil limits US cell output in the central case.** Trusted supply in 2035 is about 89 kt: 4 domestic and 85 from allies. Full demand (173 GWh NMC, 207 GWh LFP) needs about 149 kt, so cover is about 60%. At the 80% target the need is about 119 kt, and cover is about 75%. [D]
- **Aluminium foil does not limit output centrally, with a thin margin.** Trusted supply is about 84 kt (29 domestic, 55 allied) against a need of 74 kt. It does limit output in the low-supply case (33 kt, about 44% cover). [D]
- **The copper gap is a shortage of allied and US plants, not a loss of Chinese imports.** Less than 1% of US imports of plain copper foil came from China in 2025 [S]. The gap appears because US cell output is assumed to grow faster than trusted foil capacity. More Korean-owned capacity in Malaysia, Poland or Quebec would close it.
- **None of the four odd NAATBatt "operating" rows is confirmed.** Redwood has stopped, Chang Chun has no plant that could be found, Lotte is still commissioning, and Granges gives no battery-foil tonnage. The US has no confirmed volume producer of battery copper foil today.

## 1. Values for the engine

| Input | Item | Low | Central | High | Tag |
|---|---|---|---|---|---|
| Copper foil | kt per GWh, NMC cells | 0.19 | 0.26 | 0.36 | D/J |
| | kt per GWh, LFP cells | 0.35 | 0.50 | 0.63 | D/J |
| | Trusted US output 2035, kt | 0 | 4 | 15 | J |
| | Allied supply to the US 2035, kt | 40 | 85 | 160 | J |
| | Partner China share, NMC / LFP cells | 0.05 / 0.06 | 0.15 / 0.18 | 0.30 / 0.35 | D/J |
| Aluminium foil | kt per GWh, NMC cells | 0.10 | 0.13 | 0.19 | D/J |
| | kt per GWh, LFP cells | 0.19 | 0.25 | 0.33 | D/J |
| | Trusted US output 2035, kt | 8 | 29 | 46 | D/J |
| | Allied supply to the US 2035, kt | 25 | 55 | 95 | J |
| | Partner China share, NMC / LFP cells | 0.25 / 0.35 | 0.46 / 0.60 | 0.70 / 0.85 | J |

Low, central and high are the size of the number. High is adverse for intensity and China share. Low is adverse for supply.

| Cover of full 2035 demand [D] | Need, kt | Trusted supply, kt | Cover |
|---|---|---|---|
| Copper, central | 149 | 89 | 0.60 |
| Copper, low supply, central need | 149 | 40 | 0.27 |
| Copper, high supply, central need | 149 | 175 | 1.18 |
| Aluminium, central | 74 | 84 | 1.13 |
| Aluminium, low supply, central need | 74 | 33 | 0.44 |
| Aluminium, high supply, central need | 74 | 141 | 1.90 |

## 2. Intensity

| Method | Copper NMC | Copper LFP | Aluminium NMC | Aluminium LFP | Tag |
|---|---|---|---|---|---|
| Argonne BatPaC model, vehicle cells [1] | 0.25 (NMC811), 0.32 (NMC622) | 0.55 | 0.11, 0.14 | 0.24 | S, read through a secondary page |
| Argonne supply report, LFP/NMC811 average [2] | 0.446 | same | 0.193 | same | S |
| Geometry, 6 / 8 micron copper, 12.5 micron aluminium, 17% for edges and scrap | 0.19 / 0.26 | 0.36 / 0.49 | 0.12 | 0.23 | D/J |
| Pack teardown already in `gdp_jobs_recipes.md` | n/a | 0.277 before losses | n/a | 0.187 before losses | S |
| Top-down, 2025 world copper foil shipments / world cell shipments [3][4] | 0.57 all chemistries | same | | | D |
| Top-down, China battery aluminium foil / Chinese cell shipments [5][4] | | | 0.30-0.32 all chemistries | same | D |

- Geometry assumes areal capacity per side of 2.7 mAh/cm2 (LFP) and 4.5 (NMC). [J]
- The top-down figures sit above the others. They include foil scrapped in cell plants, foil added to stock and consumer cells. The aluminium one also includes exported foil. They argue against the low teardown value, so the LFP central is 0.50.
- One trade article quotes Lotte at about 700 t of aluminium foil per GWh [6]. It is more than twice every other source and is not used.

## 3. US plants

Detail is in `input_foils_plants.csv`. House rates apply (0.80 under construction, 0.30 announced, 0.20 paused) except where noted.

| Plant | NAATBatt says | What was found | Counted, 2035 |
|---|---|---|---|
| Redwood, Nevada (copper) | 72 kt, operating | 72 kt was the announced plan [2]. Foil output stopped by November 2025 and the South Carolina foil plan was dropped [7, snippet; 8] | 1.3 kt |
| Chang Chun (copper) | 50 kt, operating, Wexford PA | No plant found. Argonne listed it as announced in February 2024 [2]. In 2026 the firm described US battery foil as under consideration [snippet] | 1.1 kt |
| Addionics (copper) | 13.4 kt, operating, Cupertino CA | An office address. No public US plant site as of mid-2026 [9, snippet] | 0.9 kt |
| Lotte Energy Materials (copper) | not listed | 2023 plan, no progress found | 1.1 kt |
| Denkai, Augusta (copper) | 6.7 kt, under construction | Dropped after the parent's insolvency [10] | 0 |
| Camden Copper, ex Denkai (copper) | 4 kt, operating | Real, but makes defence-grade circuit foil [11, snippet] | 0 for batteries |
| Lotte Aluminium Materials, Kentucky (aluminium) | 36 kt, operating | Commissioning and customer testing in October 2026 [12]. Volume output not confirmed | 23.0 kt |
| Granges, Newport (aluminium) | 20 kt, operating | Argonne lists 10 kt [2]. The 2025 annual report gives no Newport battery-foil tonnage [13]. The site also supplies other foil markets | 5.6 kt |

- Redwood, Chang Chun, Addionics and Lotte Energy Materials use probabilities of 0.03 to 0.10, below the house rates. None has a live, sited project. [J]
- House rates with the NAATBatt nameplates would have shown a large US copper foil industry that does not exist.

## 4. Allied supply

**Copper.**

| Step | kt | Tag |
|---|---|---|
| Probability-weighted allied-owned output, 2035, at 85% use | 216 | D |
| Less allied cell makers' own needs outside the US: about 250 GWh x 0.38 | -95 | J |
| Less a further 10% of output moved to circuit foil | -22 | J |
| Less 15% for qualification and competing buyers | about -15 | J |
| Available to US buyers | about 85 | J |

- Main plants: SK Nexilis Malaysia 58 kt, above 90% use [14]; Lotte Malaysia 60 kt [snippet]; Solus Hungary 38 kt [15, snippet], of which plant 1 (15 kt) is under a stop order; Volta Quebec 25 kt from 2027, planned to reach 63 kt [16][17]; SK Nexilis Poland 50 kt, built but not started [25].
- Korea itself is shrinking: Jeongeup fell from about 50 to 5 kt [18], and about 20 kt at Iksan is moving to circuit foil [snippet].
- **Floor check.** US imports of plain refined copper foil (7410.11) were 33.5 kt in 2025: Malaysia 8.6, Korea 7.2, Taiwan 6.1, Japan 2.4, China 0.2 [19]. This includes circuit-board foil.
- Malaysian plants are Korean-owned and count as trusted under the house ownership rule. If Malaysia is not treated as an ally, the central allied figure falls to roughly zero, because Malaysia carries about 100 kt of expected output.

**Aluminium.**

| Step | kt | Tag |
|---|---|---|
| Probability-weighted allied output, 2035, at 80% use | 148 | D/J |
| Less allied cell makers' own needs outside the US: about 250 GWh x 0.18 | -45 | J |
| Available before frictions | about 103 | D |
| After a haircut of about 45% for replacing Chinese foil, foil stock and qualification | about 55 | J |

- Korean capacity is about 134 kt including Lotte Hungary [20][21][snippet]. Japanese and other European battery-grade tonnage (60 kt) is judgement.
- **Floor check.** Korea shipped 28.1 kt of plain rolled foil (7607.11) to the US in 2025 at about $5.5/kg [19]. Not all is battery grade.
- Thai foil is the largest US import source (45.7 kt [19]) but is not counted: it is mostly not battery foil and part is Chinese-owned. [J]

**No double count.** Both figures remove foil used in allied cells first. Foil is not inside allied cathode or precursor.

**US tariffs.** Foil under both headings faces a 50% duty since April 2026 [12][22, snippet]. This raises cost and weakens the case for allied suppliers, but does not stop supply. The estimates above do not adjust for it.

## 5. What partners take from China

| | Korea | Japan | Weights | Result |
|---|---|---|---|---|
| Copper foil | about 0.18 | about 0.10 | 0.6 / 0.4 | 0.15 NMC. LFP uses Korea only: 0.18 |
| Aluminium foil | about 0.60 | about 0.25 [J] | 0.6 / 0.4 | 0.46 NMC. LFP uses Korea only: 0.60 |

- **Copper.** China supplied 4.1 of Korea's 20.5 kt of imports (20%) and 2.1 of Japan's 18.7 kt (11%) in 2025 [19]. China reports a higher 7.0 kt to Korea. The codes include circuit foil. Domestic battery foil lowers the share, but the Jeongeup and Iksan cuts will raise it unless Malaysia fills the gap.
- **Aluminium.** China supplied 54.3 of Korea's 55.0 kt of plain foil imports (99%) and 42.4 of Japan's 45.5 kt (93%) [19]. Those totals include packaging foil. For battery foil, a September 2023 article says Korean cell makers met about 40% of need at home and imported the rest, including from China [20]. That is the only direct figure found, and it covers their global demand.
- **Neither input becomes the tightest one for partner cells in the central case.** Graphite is already at 0.75. Aluminium passes it only at the high end for LFP.

**Hidden Chinese dependence in trusted plants.**
- Aluminium: Korean foil mills need foil stock. China supplied 182 of 242 kt of Korea's imports of alloyed aluminium plate and sheet (7606.12) in 2025 [19]. Korean mills such as Choil also supply it, so the foil-stock share is unknown. The Kentucky plant's coil source was not confirmed.
- Copper: feed is refined copper or scrap. Korea buys mostly from Congo and Chile [19], so there is no first-order Chinese dependence. Titanium drums and spare parts come from Japan and China; the split was not found.

## 6. China's share, storage and substitutes

| | Copper foil | Aluminium foil |
|---|---|---|
| China's world share | 83% of battery foil shipments, 2025 [3] | About 85% [D]: 573-600 kt [5] over about 690 kt implied world use. Market reports say 60-65% of capacity [snippet] |
| Stockpile | Partly. Suppliers quote about 6 months of shelf life for rolled battery foils [23, snippet]. Thin copper oxidises. Needs sealed, rotated stock of the right width and grade. A year's cover is possible only by rotation | Easier: more stable, but coated and cell-specific grades still need rotation |
| Substitute | None at scale for lithium-ion anodes. Thicker 8-12 micron foil works with an energy and cost penalty, so some circuit-foil lines could switch. Sodium-ion cells use aluminium on both sides | None for cathodes. Other rolling mills could switch, after months of qualification |
| Time to add supply | Two to three years for a plant; less for idle Polish lines [J] | About one to three years [J] |

## 7. How to read a binding result

- US buyers already avoid Chinese copper foil. A cutoff hits through allied buyers bidding for the same non-Chinese foil, not through lost US imports.
- Non-Chinese makers ran at only 30-50% in late 2025 and about 70% in early 2026 [24]. Capacity is price-responsive, so a fixed 2035 number probably overstates the limit if US demand is visible early.
- If China cut off only the US, foil would hardly bind: allies could keep using Chinese foil at home and send their own to the US. [J]

## 8. Weakest numbers

1. **Allied copper foil available to the US (40 / 85 / 160).** It is the difference between two large uncertain numbers. The 250 GWh of allied demand elsewhere and the Polish restart move it most.
2. **LFP copper intensity (0.35 / 0.50 / 0.63).** Thinner 4.5-5 micron foil lowers it; the market totals say it is higher. It moves the need by about 30 kt either way.
3. **Partner China share for aluminium (0.46 / 0.60).** One 2023 press figure for Korea and pure judgement for Japan.
4. **Granges Newport.** No public evidence of battery-foil tonnage.
5. **Redwood.** The stop rests on press summaries. No company statement was found.
6. **Japanese, Taiwanese and European battery-grade tonnage.** Judgement.

**What would change the answer most:** a firm start date and customers for SK Nexilis Poland; a decision on Volta's expansion to 63 kt; a statement of Kentucky's first commercial shipments; Korean customs data at ten digits for battery foil by origin; and one cell maker's actual foil use per GWh for LFP storage cells.

**Not reached:** the SEC filing of Londian Wason (Chinese foil maker that names Korean cell makers as customers) refused automated access, as did Mining.com, Taiwan News and the Post and Courier. The Census ten-digit trade API needs a key. None was worked around.

## Sources

1. ANL/CSE-24/1, https://publications.anl.gov/anlpubs/2024/01/187177.pdf, as reported at https://ev.guru/wiki/en/battery-raw-materials/
2. Argonne, Quantification of Commercially Planned Battery Component Supply, 2024, section 4.4 and Table 11, https://publications.anl.gov/anlpubs/2024/03/187735.pdf (opened)
3. EVTank via Metalnomist, https://www.metalnomist.com/2026/07/lithium-ion-battery-copper-foil.html (opened)
4. EVTank, 2,280.5 GWh world and 1,888.6 GWh China in 2025, http://www.evtank.cn/NewsDetail.aspx?ID=665 (snippet)
5. SMM, 573 kt, https://news.metal.com/newscontent/104202229-smm-supply-demand-balance-and-price-outlook-for-aluminum-platesheet-strip-and-foil-processing-fees-for-popular-aluminum-platesheet-and-strip-products-expected-to-remain-stable-with-an-upward-trend-in-the-long-term ; industry association, 600 kt, https://www.mysteel.net/news/5104832-chinas-aluminum-foil-exports-stay-strong-via-rerouted-trade-domestic-consumption-poised-to-grow-24-alongside (snippets; which page gives which figure was not checked)
6. AlCircle, https://www.alcircle.com/news/south-koreas-aluminium-foil-imports-hit-five-year-high-at-57kt-in-ytd-july-2026-as-china-drives-96-of-new-volume-121428 (opened)
7. https://www.mining.com/web/tesla-co-founders-critical-minerals-plant-starts-production/ (snippet; page refused)
8. https://www.insidedeeptech.com/redwood-materials-battery-recycling-redwood-energy-full-guide/ (opened; gives no source for the foil stop)
9. https://www.eiceu.com/report/addionics-eic-accelerator-3d-current-collectors (snippet)
10. https://iconnect007.com/article/143388/sayonara-to-the-last-standing-copper-foil-plant-in-north-america/143385/pcb (opened; it appears to confuse the working Camden plant with the unbuilt Augusta one)
11. https://www.war.gov/News/Releases/Release/Article/4587107/american-made-american-owned-dow-revitalizes-domestic-copper-foil-production-to/ (snippet)
12. The Guru, 24 October 2026, citing KOTRA, https://www.theguru.co.kr/news/article.html?no=108719 (opened)
13. Granges annual report 2025, https://storage.mfn.se/776af2a1-6db4-4cbd-ae22-99ceda29c7b9/granges-annual-and-sustainability-report-2025.pdf (text searched)
14. https://zdnet.co.kr/view/?no=20261028155804 (opened)
15. https://www.asiae.co.kr/en/article/2024102909032938935 (snippet)
16. https://www.canada.ca/en/innovation-science-economic-development/news/2026/07/government-of-canada-invests-70-million-to-strengthen-the-ev-battery-supply-chain-in-quebec.html (opened)
17. https://www.newspim.com/news/view/20261111000102 (opened)
18. https://dealsite.co.kr/articles/172908 (opened)
19. UN Comtrade, annual 2024 and 2025, codes 7410.11, 7410.21, 7607.11, 7607.19, 7606.12, 7403.11, https://comtradeapi.un.org (pulled for this note; totals are sums of partner rows because some world rows lack weights)
20. https://www.ibtomato.com/ExternalView.aspx?type=1&no=10528 (opened)
21. https://www.newstomato.com/ReadNews.aspx?no=1316678 (opened)
22. https://www.congress.gov/crs-product/IN12614 (snippet)
23. Targray, https://www.targray.com/li-ion-battery/foils/copper ; Schlenk, https://www.schlenk.de/fileadmin/editorsCMS/Medien/02_Maerkte_und_Produkte/SMF/TDS_und_Produktinformation/Englisch/BSK_Infosheet_HTA-600.pdf (snippets)
24. https://www.mt.co.kr/en/industry/2026/11/19/2026111814034748191 (opened)
25. https://ceoscoredaily.com/page/view/2026042916524699375 (opened)

## Verification (second reader, 2026-12-28)

**Result.** Copper foil still limits cells in the central case, but this is not a firm finding. It rests on LFP foil use and on when idle Korean plants start. Aluminium foil still does not limit cells centrally. Figures above are already corrected.

| Figure | Verdict | What was found |
|---|---|---|
| Argonne factors 446 and 193 t/GWh; Redwood 72, Chang Chun 50, Granges 10 kt | Confirmed | Report text checked in the saved copy. These are announced plans, not output |
| Foil needs 149 / 119 kt copper, 74 kt aluminium | Confirmed | Recalculated, including the geometry |
| SK Nexilis Malaysia 58 kt, above 90% use | Confirmed | Page opened |
| SK Nexilis Jeongeup cut from 50 to 5 kt | Confirmed | Page opened |
| SK Nexilis Poland 57 kt | Corrected to 50 | April 2026 article opened: 50 kt, ready but not started |
| Solus Hungary 38 kt | Corrected | Plant 1 is 15 kt and plant 2 is 23 kt (snippet). Plant 1 got a stop order over a wastewater leak, reported 16 November 2026 (page opened). No restart found. Counted at 0.50 [J] |
| Allied copper foil output 225 kt | Corrected to 216 | Two changes above: -6 and -3 kt |
| Allied copper foil to the US, 90 kt | Corrected to 85 (40 / 85 / 160) | (216 - 95 - 22) x 0.85 = 84 |
| Lotte Malaysia 60 kt | Confirmed (snippets) | Plant 5 running since July 2026, plant 6 due in Q4 2026 (page opened). No sign that Malaysia is moving to circuit foil; that is Iksan |
| Volta Quebec 25 kt, 2027, up to 63 kt | Confirmed | Page opened. Federal release of July 2026 agrees (snippet) |
| Non-Chinese makers at 30-50% use, then about 70% | Confirmed | Page opened |
| Redwood foil stopped | Supported, still snippet only | Mining.com summary says it stopped in Nevada and dropped South Carolina. No date and no company statement |
| Chang Chun, Addionics, Lotte Energy Materials in the US | Unverified | No operating plant found |
| Lotte Kentucky 36 kt, commissioning | Confirmed | Page opened. No start date for volume output. Lotte counts it as current capacity |
| Granges Newport 10 kt | Unverified | Its Newport page says past investment added 20 kt of light-gauge foil of all kinds (snippet), which probably explains the NAATBatt figure. No battery tonnage |
| Korean aluminium capacities: Lotte 12 + 36, Dongwon 14, Dongil 40 | Confirmed | Pages opened. Dongil's 40 is an expected level from 2023. Sama is 40 with planned expansion in that article, against 32 used |
| Korean cell makers met 40% of foil need at home | Confirmed | Page opened, September 2023 |
| Trade figures | Confirmed | Recalculated from the saved Comtrade pull |

**Cautions for the model builder**

1. **LFP copper use decides the copper result.** With 6 micron foil in both cell types (0.19 and 0.36) the need at the 80% target is about 86 kt, against 89 kt of supply. Copper foil would then not limit cells. The central 0.50 is kept because 2025 market totals (0.57) support it, but run 0.36 as a sensitivity.
2. **Malaysia.** Without it, allied supply to the US falls to roughly zero to 10 kt. State the trust assumption with any result.
3. **Overlap in the allied figures.** Allied cell makers' whole foil need is set aside, and their cells are also cut by the partner China share. This understates supply to the US, most of all for aluminium (45 kt set aside, share 0.46 to 0.60), which then takes a further 45% haircut. Aluminium foil is therefore less of a limit than its margin suggests.
4. **The supply figure is a forecast without a price response.** Built but idle plants in Poland alone could add about 21 kt.
