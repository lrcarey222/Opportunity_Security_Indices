# Separator (US_SEPARATOR): input screen

Unit: million m2 a year (Mm2) of lithium-ion separator film. All web sources accessed 2026-12-28. Tags: [S] sourced, [D] derived, [J] judgement. "Snippet" means I saw the figure in a search result and did not open the page.

## Answer

**On central numbers, separator limits US cell output in a one-year cutoff.** Trusted supply in 2035 is about 1,860 Mm2 (US 936, allies 925). Full US demand of 380 GWh needs about 4,020 Mm2, and the 80% target about 3,220. Trusted film would feed about 46% of demand, or 176 GWh.

| Case | Need, all demand | Need, 80% target | Trusted supply | Share of all demand fed |
|---|---|---|---|---|
| Central | 4,024 | 3,219 | 1,861 | 46% |
| All inputs adverse | 5,181 | 4,145 | 651 | 13% |
| All inputs favourable | 3,161 | 2,528 | 3,638 | 115% |
| Central, but ENTEK never runs | 4,024 | 3,219 | 1,284 | 32% |

- The result is not robust. In the favourable case separator does not limit output at all.
- It should bind only once policy lifts cathode and graphite. The model's no-policy case already covers just 25% of cells.
- It does not lower partner-made cells: the graphite share the model uses (0.75) is higher than the separator share here (0.55 to 0.65).
- One project, ENTEK in Indiana, is 62% of central US output.

## 1. Quantity per GWh (Mm2 per GWh, equal to m2 per kWh)

| | Low | Central | High |
|---|---|---|---|
| NMC cells | 7.5 | 9.5 | 12 |
| LFP cells | 9 | 11.5 | 15 |

| Evidence | m2/kWh | Tag |
|---|---|---|
| ENTEK: 1,400 Mm2 for about 160 GWh [1] | 8.8 | D |
| ENTEK, federal assessment: 1,400 Mm2 for about 1.4 million EVs [9], at 70-75 kWh each [J] (added in final review) | 13-14 | D |
| Microporous: 600 Mm2 [2] for about 65 GWh [3] | 9.2 | D |
| Microporous offtake: over 500 Mm2 for over 50 GWh [4, snippet] | about 10 | D |
| SK IE Technology: 1,540 Mm2 for 1.75m EVs [5], at 70-75 kWh each [J] | about 12 | D |
| SNE Research, world EVs 2025: 18,700 Mm2 [6] over 1,187 GWh [7, snippet] | 15.8 | D |
| Cell geometry, NMC: 4.5 mAh/cm2 x 3.65 V = 164 Wh/m2, plus about 30% for overhang, slitting and scrap | 8 | J |
| Cell geometry, LFP: 3.5 mAh/cm2 x 3.2 V = 112 Wh/m2, plus about 20% | 10.7 | J |

US producers' ratios sit low and market totals sit high. I found no public BatPaC separator area.

## 2. Trusted US output in 2035

Full list with probabilities and use rates: `input_separator_plants.csv`.

| Plant | Nameplate | Low | Central | High | Treatment |
|---|---|---|---|---|---|
| Celgard, Charlotte and Concord NC (Asahi Kasei, Japan), dry process | 550 [S, 8] | 136 | 358 | 468 | Operating. NAATBatt lists only 210, used as the low case. Central use rate 65% [J] |
| ENTEK phase 1, Terre Haute IN (US), wet, film and coating | 700 [S, 9] | 228 | 420 | 565 | Under construction: 0.80 x 75% use |
| ENTEK phase 2 | 700 [S, 9] | 0 | 158 | 416 | Planned: 0.30 x 75% use |
| Microporous phase I, Danville VA (US) | 600 [S, 2] | 0 | 0 | 240 | **Coats film it buys in.** Counted only in the high case, if it builds its own film plant |
| Asahi Kasei wet coating line, Charlotte | no figure | 0 | 0 | 0 | Coating only; film counted under allies |
| SEMCORP, Sidney OH; Green New Energy Materials (Senior), Denver NC | 1,000; 2,000 claimed | 0 | 0 | 0 | Chinese-owned |
| Alkegen, Natrion | under 2 | 1 | 1 | 1 | Negligible |
| **Total** | | **365** | **936** | **1,691** | |

- **ENTEK status.** Its website still targets first production in 2026 [10]. I found no confirmation of a start. Indiana's draft discharge permit is dated October 2026 [11]. The federal environmental assessment expected building 1 to be equipped by Q3 2025, so the project is late.
- **Microporous.** The federal assessment lists 600 Mm2 a year of base film as an input and describes phase I as 20 coating lines. It calls an on-site film plant a concept [2]. It also calls the base film "imported". The supplier's nationality is not public.
- **Lead-acid film** (ENTEK Oregon and others) is left out.

## 3. Allied supply realistically available to US buyers in 2035

Formula: nameplate x probability x use rate x share sold to the US. Every US share is [J].

| Source | Nameplate | Low | Central | High |
|---|---|---|---|---|
| Asahi Kasei, Japan (wet) | 1,350 [S, 8; 2021 plan] | 113 | 270 | 459 |
| Asahi Kasei / Honda, Ontario | 700 [S, 12] | 69 | 238 | 452 |
| W-Scope Chungju, Korea | 820 design, about 412 saleable [S/D, 6] | 62 | 215 | 427 |
| W-Scope Hungary | 1,240 design target [S, 6] | 0 | 17 | 94 |
| SK IE Technology, Poland | 680, up to 1,540 [S, 6] | 27 | 122 | 334 |
| Sumitomo, UBE Maxell, Toray Korea | about 700 [J] | 15 | 63 | 180 |
| **Total to the US** | | **286** | **925** | **1,947** |

- Allied output in 2035 is about 3,170 Mm2 before any US share [D/J]. Allied cell makers need 2,500 to 4,000 for 250 to 400 GWh of their own cells [J]. Real spare supply could be close to nil.
- **Allied supply is shrinking.** SK IE Technology said in May 2026 that its Korean plant would stop by 30 November 2026 (I did not confirm the stop) and that it was selling its Chinese plant to SEMCORP [5]. A broker report says Toray has left the Hungarian venture, Toray Korea is reviewing its film business and LG Chem is trying to sell the Hungarian film business [6]. Asahi Kasei put back Ontario to 2029 or later [12], though it said in August that construction is on plan [13].
- **In favour:** W-Scope is named as separator supplier to Samsung SDI's and SK On's US LFP lines [6].
- Film already inside allied cells is not counted.

## 4. Chinese share of film used by Korean and Japanese cell makers

| Downstream | Low | Central | High |
|---|---|---|---|
| NMC cells | 0.35 | 0.55 | 0.75 |
| LFP cells | 0.45 | 0.65 | 0.85 |

All [J], bracketed by:

- A Korean industry source says most Korean battery makers use Chinese separators [14].
- Outside China, EVs used 6,314 Mm2 in January-October 2026, 33.6% of the world total [15]. Chinese companies held 89.7% of the world market in Q1 [16] and 92% in January-September [17, snippet]. Even if non-Chinese makers sold nothing inside China, Chinese companies supplied about 70-76% of the market outside it [D]. That market includes Chinese cell makers abroad, so Korean and Japanese makers should be lower.
- Trade codes mix separators with other film. China's 2025 share by value of battery parts (HS 850790) was 76% in Korea and 57% in Japan; of polyethylene film (392010), 39% and 30% [18].

**Upstream dependence**

- **Coating powder.** Market reports put China at about 75-78% of battery-grade boehmite [19, snippet]. Nabaltec (Germany) and Sasol (Germany, Louisiana) also make it, and alumina can replace it after requalification. I did not reduce plant output for this.
- **Base film for US coating lines.** This is the larger risk. A coating line with Chinese film stops.
- Polyethylene and polypropylene resin are not Chinese-dependent [J].

## 5. China's share, storage and substitutes

- **World share:** about 90% of EV separator by company nationality (89.7% in Q1 2026 [16]; 91.5% in Q2 [20, snippet]). For all uses, over 80% of 2025 shipments [21].
- **Export controls:** separators did not appear in summaries of China's October 2025 battery controls (Announcement 58). I did not read the notice itself.
- **Stockpile: physically easy.** The federal assessment equates 2,640 Mm2 of base film with 2,934 containers [2]. The central gap to the 80% target, 1,358 Mm2, is about 1,510 containers and roughly $200m at Chinese coated-film prices of about $0.15/m2 [D, from `gdp_jobs_recipes.md`]. At $0.36/m2 it is about $490m. The limits are that film is cut and coated for one cell design, and I found no published shelf life.
- **Substitutes:** none for liquid-electrolyte cells within a year. Dry film can replace wet in some LFP storage cells, and suppliers can be swapped. Market reports put qualification at 18-24 months [22, snippet], so a swap after a cutoff begins is too late.
- **Spare capacity:** W-Scope ran below 40% in 2025 [6]. Idle allied lines could add film faster than new plants.

## 6. What would most change the answer

1. ENTEK's actual start, phase 2 decision and signed customers.
2. Who supplies Microporous's base film. Allied film would secure 600 Mm2 of coating but would also use up allied supply.
3. Celgard's current dry-process capacity: 550 or 210.
4. Measured separator area per kWh for US LFP storage cells.
5. Supplier contracts of LG Energy Solution, Panasonic, Samsung SDI and SK On for their US plants.

## Weakest numbers

- **Share of allied output sold to the US:** judgement throughout. It sets half of central supply.
- **Chinese share of partner cell makers' film:** no direct data by cell maker.
- **LFP quantity per GWh:** sources run from 9 to 16. Moving both intensities across their ranges, with central supply, changes demand covered from 59% to 36%.
- **ENTEK probability:** the house 0.80 may be generous given the delay and missing start confirmation.
- **Asahi Japan's 1,350:** a 2021 plan, not a confirmed current figure.
- **Company claims about competitors leaving** come from one broker report on W-Scope, which gains from that story.

## Sources

1. KOTRA, Korean trade agency note on US separators: https://dream.kotra.or.kr/user/extra/kotranews/bbs/linkView/jsp/Page.do?dataIdx=244541
2. DOE, Microporous final environmental assessment, Oct 2025: https://netl.doe.gov/sites/default/files/2025-03/Microporous_Final%20EA_10-27-2025.pdf
3. ConstructConnect on Microporous, 2026: https://news.constructconnect.com/microporous-battery-separator-plant-moves-to-construction-after-final-funding-secured?hs_amp=true
4. Microporous offtake release (snippet): https://www.tullahomanews.com/?p=122215
5. Asia Business Daily, 27 May 2026: https://view.asiae.co.kr/en/article/2026052720323109798
6. Korea IR Council report on W-Scope Chungju, June 2026: https://stock.pstatic.net/stock-research/company/74/20260626_company_222180000.pdf
7. SNE battery total, 2025 (snippet): https://chinaevhome.com/2026/02/04/global-ev-battery-installations-hit-1187-gwh-in-2025-catl-claims-39-2-share/
8. Asahi Kasei, 15 Mar 2021: https://www.asahi-kasei.com/news/2015-2021/2021/e210315
9. DOE, ENTEK environmental assessment, Sept 2024 (1,400 Mm2 for four buildings; half taken per phase): https://www.energy.gov/sites/default/files/2024-09/FINAL_ENTEK_EA_Mitigatd_FONSI_Sept2024.pdf
10. ENTEK: https://entek.com/lithium/
11. Indiana draft permit IN0064957, Oct 2026: https://www.in.gov/idem/files/notice_20261109_npdes_in0064957.pdf
12. Yahoo Finance citing Nikkei, 15 Apr 2026: https://finance.yahoo.com/sectors/technology/articles/asahi-kasei-postpones-canada-battery-110847078.html
13. Asahi Kasei, Aug 2026: https://www.asahi-kasei.com/news/2026/e280826
14. New Daily, 18 Jun 2026: https://biz.newdaily.co.kr/site/data/html/2026/06/18/2026061800100.amp.html
15. ZDNet Korea citing SNE, 10 Dec 2026: https://zdnet.co.kr/view/?no=20261210093611
16. Asia Business Daily citing SNE, Jul 2026: https://view.asiae.co.kr/en/article/2026071310550505041
17. Korean Center news citing SNE (snippet): https://www.koreancenter.or.kr/news/articleView.html?idxno=1437089
18. UN Comtrade public API, 2025 imports of Korea and Japan: https://comtradeapi.un.org/public/v1/preview/C/A/HS
19. Boehmite market summaries (snippet): https://www.giiresearch.com/report/qyr1858729-boehmite-lithium-battery-separators-global-market.html
20. 10jqka citing SNE (snippet): https://news.10jqka.com.cn/20260920/c680095207.shtml
21. CEO Score Daily citing SNE: https://ceoscoredaily.com/page/view/2025053015404517998
22. Qualification time (snippet): https://www.mordorintelligence.com/industry-reports/battery-separator-market

NAATBatt rows: `naatbatt_components.csv` in the battery-chain research folder. SEMCORP capacity rests on a search snippet; its link is in the plants file.

## Verification (independent check, 2026-12-28)

The table values above are corrected. The conclusion stands: separator limits cells on central numbers, but not in the favourable case.

| Figure | Result | Basis |
|---|---|---|
| W-Scope Chungju 820 | **Corrected** to about 412 of saleable film | 820 is design capacity. The same report [6] gives 2026 sales of 330 at 80% use. Lines 7 and 8 are installed but idle (design 1,130) and are now included at 0.8 probability |
| W-Scope share to the US | **Corrected**, central 35% to 50% [J] | The report names US plants of Samsung SDI, SK On, Tesla (2027) and Panasonic (2027) [6]. It is favourable to the company |
| W-Scope Hungary 1,240 | **Corrected**: halved on the same grounds [J] | Design target; trial running only [6] |
| SK IE Technology, Korean plant "stopped" | **Corrected** to an announced stop | May 2026 article gives 30 November as the deadline [5]. Poland 340 + 340 = 680, and 1,540 if all four are built, confirmed [6]. Its SK On contract ended early, with about 1% delivered [6] |
| Celgard 550 | Confirmed as a company figure, not as current output | 2021 release gives 550 dry-process, and names only North Carolina for dry process [8]. The company reported 320 at the end of fiscal 2018 (snippet). 210 is NAATBatt. Unverified which applies now |
| Asahi Japan 1,350 | Confirmed as the target on completing the Hyuga expansion | [8]. That line was finished only in December 2025 and is due to run in fiscal 2027 (snippet, https://newswitch.jp/p/50125) |
| Ontario 700, delayed | Confirmed | Start put back to 2029 or later [12]; company says construction is on plan [13] |
| ENTEK 1,400 in two phases | Confirmed | ENTEK site [10]; KOTRA: 1,400 for about 160 GWh, phase 1 due Q4 2026 [1] |
| ENTEK start | **Unverified** | No report of production found. The federal assessment expected building 1 equipped by Q3 2025, building 3 begun in Q3 2026, and full output in 2028 [9]. Indiana's draft permit is dated 8 October 2026 and covers a new discharge [11]. Job adverts for operators were found |
| Microporous counts 0 | Confirmed | 600 Mm2 of base film is an input; the film plant is an unfunded concept; the film is called "imported" [2]. No supplier found |
| Chinese share outside China, 70-76% | Confirmed arithmetic (69-76%) | 33.6% of the market is outside China; Chinese firms hold 89.7-92%. This is a floor for that market, not a figure for Korean makers |
| "Most Korean makers use Chinese film" | Confirmed | Article says so, with no percentage [14]. The 0.55 and 0.65 remain judgement |
| Cell geometry and m2 per kWh | Arithmetic confirmed; LFP figure **unverified** | No published bill of materials found. The SNE total (15.8) suggests the central values may be low |
| Total for Sumitomo, UBE Maxell, Toray Korea (700) | **Unverified** | UBE had 320 planned for 2020 and is adding about 50% (snippets) |

**Points for the model**

- The model pools all film. Celgard's dry film cannot freely replace wet film in EV cells, so central supply is on the generous side for NMC.
- Other plants' figures are nameplate, and only W-Scope could be tested against sales. If the others also overstate, supply is lower still.
- No double count found between the Charlotte coating line and Asahi's Japanese film.
