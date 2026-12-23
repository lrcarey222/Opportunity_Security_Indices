# Embedded China content of partner (Korea, Japan; secondarily EU, Canada) battery-chain supply

Prepared 2026-12-11 for the US battery-chain portfolio pilot (`config/portfolio/pilot_us/battery_chain.yml`). Tags: [S] sourced, [D] derived, [J] judgement. Units are kt/yr unless stated.

Files:
- `china_content_shares.csv`: China share of imports and of total use, by partner, input and year (2023–2025).
- `china_content_survival.csv`: survival factors for partner CAM and partner cells.
- `_work/`: pull and calculation scripts (`pull.R`, `pull2.R`, `summ.R`, `shares.R`), raw Comtrade JSON, and `ct_summary.csv` (every reporter × code × year, with the top four partners).

## Bottom line

1. **Graphite is the binding input for partner cells.** About 90% of the graphite that Korea and Japan import is Chinese, by quantity, in every year from 2023 to 2025 [S]. Domestic anode output is small: in Korea it is mostly made from Chinese spherical graphite. So **about 87% of graphite used in Korea and about 74% in Japan is Chinese** [D].
2. **For partner CAM, the binding input is precursor (pCAM) in Korea and lithium hydroxide in Japan.**
   - Korea, 2025 [D]: China supplies 84% of pCAM imports and **53% of pCAM use**. It supplies 60% of LiOH imports and **40% of LiOH use**.
   - Japan [D]: pCAM is almost all made in-house (about 2% Chinese). LiOH is **40% Chinese in 2025, but 76% in 2024**.
3. **2025 shows a real but recent shift away from China.**
   - Korea: Finnish pCAM reached 11% of imports, and POSCO Pilbara Lithium Solution (PPLS) LiOH came onstream.
   - Japan: US and Chilean LiOH took 35% and 16% of imports.
   - The 2024 numbers are much worse, so a single-year parameter is fragile.
4. **Recommended survival factors**, as shares of US-bound partner output still produced if China also cuts off partner supply:

| Product | 1-year cutoff | 3-year cutoff | Binding input |
|---|---|---|---|
| Partner CAM (KOR+JPN) | **0.65** (range 0.50–0.80) [J] | **0.85** (0.75–0.95) [J] | Korea: pCAM; Japan: LiOH |
| Partner cells (KOR+JPN) | **0.25** (0.15–0.40) [J] | **0.50** (0.35–0.70) [J] | Graphite |

   These apply only if the cutoff reaches partner inputs (scenario B below). If China cuts off only the US and does not enforce re-export or end-use controls (scenario A), partner supply survives at roughly the current `crisis_survival_partner: 0.9`.
5. **Use min-over-inputs, not product-over-inputs.** See the section on functional form.

## Scenario definition matters more than any share

- **Scenario A (US-only cutoff).** Chinese inputs keep flowing to Korean and Japanese plants, and partner CAM and cells reach the US. Survival is about 0.9 to 1.0.
- **Scenario B (cutoff with extraterritorial reach, or China cuts allies too).** The embedded China content below applies.

Scenario B is not hypothetical. MOFCOM/GAC Decision No. 58 (announced 9 October 2025) put licence requirements on several items:
- high-energy Li-ion cells (≥300 Wh/kg);
- LFP and NCM precursor cathode materials;
- artificial and hybrid graphite anode materials;
- related production equipment.

Decision No. 70 (7 November 2025) suspended it for one year, to about 10 November 2026 [S: HSF Kramer; Thomson Reuters]. I did not confirm whether the suspension was extended after November 2026. **Gap:** check this before the run. The December 2023 controls on spherical/natural flake and high-purity graphite licensing remain the baseline.

**Suggested model change:** add a scenario switch `partner_china_exposure: {A: 0.9, B: as below}` rather than a single `crisis_survival_partner`.

## Which HS codes carry the volume

| Input | Code that carries it | Evidence |
|---|---|---|
| pCAM (NCM/NCA hydroxide precursor) | **2825.90** ("other inorganic bases, metal oxides/hydroxides") | Korea imported 196 kt (2024) and 141 kt (2025) at US$13–14/kg [S], which is pCAM pricing; 94%/84% from China. MOTIE data (Yonhap, Oct 2025) give a 94.1% China share for precursors, matching this code [S, snippet]. |
| | 2853.90 | Small for Korea (4 kt, mostly US/Japan). Japan's 2853.90 (150 kt in 2023, Malaysia) is not battery material. |
| | 3824.99 | Reported by value only for Korea, so it cannot be tested. |
| CAM (NCM/NCA/LCO) | **2841.90** (lithium nickel-cobalt-manganese oxide is a "salt of oxometallic acid") | Korea exports 211–280 kt/yr; Japan exports 83–89 kt/yr. |
| LFP CAM | 2842.90 | Korea and Japan *import* only 3–5 kt under it. |
| **US side of the same CAM trade** | **3824.99** | The US books KOR/JPN CAM here. US imports of 3824.99 are US$6.0–7.9bn/yr; KOR+JPN take 55–68%. US imports of 2841.90 are only 7–14 kt. **Do not use US-reported 2841.90 to size partner CAM.** |
| LiOH | 2825.20 | |
| Li2CO3 | 2836.91 | |
| Spodumene | 2530.90 | Mixed code; Korea 215–278 kt/yr, about 70% from Australia. |
| Graphite / anode | 3801.10 (artificial), 3801.90 (incl. coated spherical), 2504.10 (natural incl. spherical) | No anode-specific HS6. All three include non-battery graphite (electrodes, refractories), so shares are of all graphite in these codes. |

### Mirror discrepancies (China-reported exports to Korea and Japan) [S]

| Code | China-reported exports | Partner-reported imports from China |
|---|---|---|
| LiOH 2825.20 | KOR 83.5 kt (2024) | Korea 84 kt (consistent) |
| | JPN 32.3 kt (2024) | Japan 32 kt (consistent) |
| Graphite 3801.10 | KOR 39–41 kt (2024–25) | Korea about 41 kt (consistent) |
| 2825.90 | Only about 3 kt to Korea | Korea about 185 kt |
| 2841.90 | 5–8 kt to Korea | Korea 40–68 kt |
| 2842.90 | 36–68 kt to Korea | Korea under 3 kt |

For 2825.90 and 2841.90, China books precursor and CAM exports under other national lines. **Use importer-reported data for pCAM and CAM; treat any mirror-based China share as unreliable.**

## Shares by input (from `china_content_shares.csv`)

China share of use = China imports / (imports + domestic output), with domestic output assumed non-Chinese at first tier.

| Partner | Input | China share of imports, 2024 | China share of imports, 2025 | Imports 2025 (kt) | Domestic 2025 (kt) [J] | **China share of use, 2024** | **China share of use, 2025** |
|---|---|---|---|---|---|---|---|
| KOR | pCAM (2825.90) | 0.94 | 0.84 | 141 | 80 | 0.69 | **0.53** |
| KOR | LiOH | 0.83 | 0.60 | 59 | 30 | 0.69 | **0.40** |
| KOR | Li2CO3 | 0.02 | 0.03 | 27 (imputed) | 0 | 0.02 | 0.03 |
| KOR | Lithium, LCE | 0.64 | 0.41 | 80 | 26 | 0.56 | 0.31 |
| KOR | Graphite (3801.10/.90, 2504.10) | 0.89 | 0.92 | 88 | 5 | 0.84 | **0.87** |
| KOR | CAM bought by in-Korea cell plants (2841.90) | 0.76 | 0.88 | 77 | 50 | 0.39 | **0.53** (direct) |
| JPN | pCAM (2825.90) | 0.38 | 0.38 | 3.6 | 75 | 0.02 | **0.02** |
| JPN | LiOH | 0.86 | 0.49 | 23 | 5 | 0.76 | **0.40** |
| JPN | Li2CO3 | 0.17 | 0.11 | 15 | 0 | 0.17 | 0.11 |
| JPN | Lithium, LCE | 0.68 | 0.33 | 35 | 4 | 0.62 | 0.29 |
| JPN | Graphite | 0.92 | 0.90 | 133 | 30 | 0.76 | **0.74** |
| JPN | CAM bought by in-Japan cell plants | 0.90 | 0.90 | 38 | 40 | 0.43 | **0.44** (direct) |
| KOR+JPN | pCAM (weights 0.4 KOR / 0.6 JPN) | | | | | 0.29 | 0.22 |
| KOR+JPN | LiOH (0.4/0.6) | | | | | 0.73 | 0.40 |
| KOR+JPN | Graphite (0.6/0.4) | | | | | 0.81 | 0.82 |
| KOR+JPN | CAM for cells (0.6/0.4) | | | | | 0.41 | 0.50 |

**Cross-checks**
- Korea [S, search snippets]:
  - MOTIE data cited by Yonhap (Oct 2025): precursors 94.1% from China, nickel hydroxide 96.4%.
  - Ternary CAM imports 82.8% from China in 2024 and 75.7% in 2025 to date (Comtrade 2841.90 by value: 86% and 94%).
  - LiOH 82.7% from China in 2024 (Comtrade: 82.7%, an exact match).
  - KITA, 2024: artificial graphite 98.8% and natural graphite 97.6% from China (Comtrade quantity shares of 88–97% are slightly lower because the codes include non-battery grades from Japan and the US).
- Japan [S, snippets]: about 90% of graphite imports are from China (Comtrade 90–92%).

**Weights** [D/J]:
- CAM chain: 2025 CAM exports to the US. Japan sent about 73 kt (82% of 89 kt, mostly Sumitomo Metal Mining NCA for Panasonic Nevada); Korea about 49 kt (23% of 211 kt by value share). Weights 0.6 JPN / 0.4 KOR.
- Cells: 2025 US imports of 8507.60 by value were JPN 13% and KOR 11% of US$20.1bn. By exporter mass, KOR sent about 100 kt and JPN about 38 kt. Weights 0.6 KOR / 0.4 JPN [J].

### Domestic production assumptions (all [J]; the weakest part of the table)

- **Korea pCAM: 55 / 70 / 80 kt (2023 / 2024 / 2025).**
  - EcoPro Materials had 50 kt/yr capacity in 2023, targeting 210 kt by 2027 [S: Asia Economy/KED, Sep 2023].
  - Korea Precursor Co. (Korea Zinc–LG Chem) began mass production in January 2025 [S, snippet].
  - Plus POSCO Future M and LG Chem in-house.
  - QY Research put Korean self-sufficiency at 26% in 2021 [S, snippet], which my 2024 figure (26%) matches.
  - Range: 50–110 kt. If 2025 domestic output is 110 kt, China's share of use falls to 0.47.
- **Korea LiOH: 5 / 20 / 30 kt.** PPLS Gwangyang is at 43 kt/yr nameplate (phase 1 November 2023, phase 2 November 2024), fed with Pilbara Minerals spodumene [S: POSCO newsroom]. No public output figure was found; reports cite power and cost problems and price competition from China [S, Herald snippet].
  - PPLS does not depend on China for feedstock: Korean 2530.90 imports are about 70% Australian.
  - Its reagents and equipment are not traced.
  - EcoPro Innovation and other LiOH lines that convert imported carbonate are not counted as domestic. Their carbonate is about 97% Chilean.
- **Korea graphite: 5 kt of domestic artificial AAM** (POSCO Future M Pohang, POSCO MC Materials needle coke).
  - POSCO Future M's natural AAM (Sejong) is made from imported Chinese spherical graphite [S: Asia Economy, Apr 2025]. That graphite is already in the 2504.10/3801.90 imports, so it is not added; its China content is 100%.
  - The Saemangeum spherical graphite plant (37 kt/yr, African ore, by 2027) is the main 3-year lever [S].
- **Korea CAM sold to in-Korea cell plants: 50 kt.** Korean CAM output is about 300–380 kt (exports 211–280 kt plus domestic use). This domestic CAM itself embeds about 53% Chinese pCAM.
- **Japan pCAM: 70–75 kt.** Sumitomo Metal Mining (SMM) makes its own pCAM at Harima/Niihama. Its CAM capacity was about 5,000 t/month, rising to 7,000 t/month around 2025 [S: electrive/Mining.com 2021 plans; 2025 completion not confirmed]. Tanaka Chemical also produces.
  - SMM's nickel comes from its own Philippine HPAL plants (Coral Bay, Taganito) and from Indonesian matte. Japan's 7501.10 imports are 92% Indonesian [S], from mostly Chinese-owned smelters. A China-ownership lens would lower Japan's pCAM survival. **Gap.**
- **Japan LiOH: 5 kt** (Toyota Tsusho Naraha, about 10 kt/yr, fed with Argentine carbonate).
- **Japan graphite: 30 kt of domestic AAM** (Resonac, JFE Chemical, Nippon Carbon). Japan has about 2% of world battery graphite [S, snippet]. Resonac is shrinking the business.
- **Japan CAM sold to in-Japan cell plants: 40 kt** (CAM output about 120–130 kt less 83–89 kt exports).

## Survival factors and functional form

**First-tier non-China share of use, 2025** [D]:
- Korea CAM: pCAM 0.47, LiOH 0.60 → **min 0.47**, product 0.28.
- Japan CAM: pCAM 0.98, LiOH 0.60 → **min 0.60**, product 0.59.
- Korea cells: graphite 0.13. CAM is 0.26 after including embedded content (Chinese CAM imports plus domestic CAM at 0.47) → **min 0.13**.
- Japan cells: graphite 0.26, CAM 0.36 → **min 0.26**.

**Why min-over-inputs.**
- Each input is a fixed-proportion requirement (Leontief): you cannot make NCM without pCAM and lithium, or a cell without anode. Output is capped by the scarcest input.
- Non-China inputs inside a country are largely fungible across plants. They are traded, and the same groups own pCAM, CAM and cell lines (EcoPro, POSCO, LG). The country can route them to whichever plant needs them, so shortfalls do not multiply.
- Product-over-inputs assumes each input fails independently, on different plants, with no reallocation. That gives 0.28 for Korean CAM and 0.03–0.09 for cells. It is too pessimistic beyond the first weeks.
- Product is only defensible as a lower bound for very short disruptions (weeks), when inputs are tied to specific lines and qualified grades.
- At 1 and 3 years, use min, with two adjustments:
  1. **Inventory.** Two to three months of working stock adds about 0.05–0.10 over a 1-year disruption [J].
  2. **Prioritisation of US-bound lines.**
     - Korea has about 103 kt of non-China pCAM against about 47 kt needed for US-bound CAM, so Korean US-bound CAM could be fully supplied (0.95) if Korean firms prioritise US customers. US FEOC / 45X prohibited-foreign-entity rules give them a reason to do so.
     - Japan's US-bound NCA (about 73 kt) needs about 34 kt LiOH, against about 17 kt of non-China LiOH in Japan, so about 0.5 until more non-China LiOH is bought.
     - Cells benefit less: the US takes 50–60% of KOR/JPN cell exports, and part of the non-China graphite is not battery grade.
- **Central values are therefore set between pro-rata and prioritised: CAM 0.65 at 1 year, cells 0.25 at 1 year.**
- **3-year values** [J]:
  - CAM 0.85: PPLS at full 43 kt, contracted non-China LiOH from Chile, the US and Australia, and the EcoPro/KPC/LG Chem pCAM ramp.
  - Cells 0.50: graphite stays binding. POSCO Saemangeum adds 37 kt from 2027, plus allied AAM (Syrah Vidalia, Novonix, Idemitsu/Graphinex), but qualification takes 12–24 months.

**Implementation notes for the model.**
- Apply the factor to the partner CAM baseline (45% of demand), to `CAM_ALLY_OFFTAKE`, to the partner cell baseline (5%) and to `CELL_ALLY_OFFTAKE`.
- Use a separate factor for the `CAM_ALLY_JV` US plant. Its inputs follow the US lithium and graphite stages and its pCAM would come from Korea, so use the Korea pCAM non-China share (about 0.5 at 1 year, 0.8 at 3 years), not 0.9.
- In min-over-inputs, partner cells should not use more graphite than partners hold. Do not let partner cells be "trusted" while the US graphite stage is short: they draw on the same Chinese AAM.

## EU and Canada (secondary; imports only, no domestic estimate)

- **Hungary** (SDI Göd, SK Iváncsa; host of Korean CAM plants):
  - Graphite imports are **90% Chinese** (2023–25) [S].
  - CAM (2841.90) imports are 93–100% from Korea [S], and therefore embed Korea's 53% Chinese pCAM.
- **Poland** (LGES Wrocław):
  - Graphite imports are 49–58% Chinese by quantity and 67–82% by value [S].
  - CAM imports come from Korea, Japan and China; China's share was 7% in 2024 and 30% in 2025 [S].
- **Germany:** graphite imports are 26–29% Chinese, with France, Japan and the US significant.
- **Canada:** battery-input imports are small and come mostly from the US. China accounts for 4% of CAM imports and 21–34% of graphite imports. Canada's partner-supply risk is its US-sourced inputs and its own non-production (Bécancour CAM projects paused), not China content.

**Conclusion:** EU cell output from Korean firms has China content similar to Korea's, or higher for graphite in Hungary. Treat EU cells like Korean cells (about 0.25 at 1 year).

## Caveats

- The graphite codes include non-battery graphite, and the 2825.90 code includes some non-pCAM. Quantity shares are used; where quantity was missing, kg was imputed from unit values [D] (Korea 2825.90 in 2023, Korea Li2CO3 in 2025, at about US$10.7/kg).
- Domestic outputs are judgements; ranges are given above. The Korean pCAM figure moves China's share of use by about ±0.1.
- Only first-tier inputs plus one embedded step (pCAM in CAM, CAM in cells) are traced. Not covered:
  - nickel and cobalt sulfate (Korea 2833.24: 6–22% Chinese);
  - Indonesian nickel under Chinese ownership;
  - electrolyte and LiPF6 (highly Chinese);
  - separators, copper foil and equipment.
- Electrolyte and LiPF6 could be another binding input for cells. **Gap.**
- There is no qualification-lag modelling. Switching graphite or CAM supplier needs 6–24 months of cell qualification, which is why the 1-year cell factor is low.
- The US-side valuation uses 3824.99 for partner CAM. It is a broad code, so the KOR/JPN shares of it overstate partner CAM value.

## Sources (accessed 2026-12-11)

**Primary data**
- UN Comtrade API, `https://comtradeapi.un.org/data/v1/get/C/A/HS`. Reporters KOR 410, JPN 392, USA 842, CAN 124, POL 616, HUN 348, DEU 276; China 156 as exporter (mirror). Periods 2023, 2024, 2025 (all reporters have 2025). Codes 2825.90, 2853.90, 3824.99, 2841.90, 2842.90, 2825.20, 2836.91, 3801.10, 3801.90, 2504.10, 2530.90, 2822.00, 2833.24, 7501.10, 2818.20, 2825.30, 8507.60, 8507.90 [S].

**Korean and Japanese trade press, company and law-firm sources**
- Yonhap/Asia Economy, MOTIE precursor and nickel hydroxide shares (Oct 2025): https://cm.asiae.co.kr/en/article/2025100311062375215 [snippet]
- KEIA, "South Korea's Battery Industry Faces Challenges": https://keia.org/analysis/south-koreas-battery-industry-faces-challenges/ [snippet]
- Korea Zinc–LG Chem precursor JV mass production: https://www.asiae.co.kr/en/article/2025012115064882934 [snippet]
- EcoPro Materials capacity and IPO: https://www.asiae.co.kr/en/article/2023092607584632389 and https://www.asiae.co.kr/en/article/2023103109104722040 [snippet]
- POSCO PPLS completion (43 kt): https://newsroom.posco.com/en/posco-holdings-leads-the-charge-in-rechargeable-battery-material-sovereignty-with-the-comprehensive-completion-of-the-korean-lithium-hydroxide-plant ; operations: https://biz.heraldcorp.com/article/10932322 [snippet]
- POSCO Future M spherical graphite (Saemangeum 37 kt) and Chinese spherical feed: https://www.asiae.co.kr/en/article/2025042218024959456 ; KITA graphite shares: https://v.daum.net/v/20250514145832631 [snippet]
- Japan graphite dependence: https://asianews.network/chinas-drastic-reduction-in-graphite-exports-to-japan/ and https://www.asiae.co.kr/en/article/2025052110484438309 [snippet]
- SMM cathode capacity plans: https://www.electrive.com/2021/07/06/sumitomo-to-invest-%c2%a547-billion-in-cathode-material-production/ and https://www.mining.com/web/sumitomo-metal-mining-looks-to-boost-battery-materials-output-possibly-in-us/ [snippet]
- China Decision No. 58/70 (battery and graphite export controls and their suspension): https://www.hsfkramer.com/notes/energy/2025-posts/china-suspends-export-controls-on-lithium-batteries-and-artificial-graphite-anode-materials ; https://www.thomsonreuters.com/en-us/help/onesource-global-trade/regulatory-insights/2025/october-10th/china-export-controls-rare-battery-technologies.html [snippet]

**Not reached:** Korea Customs (UNI-PASS) 10-digit lines, KOTRA, Benchmark, SNE Research, BNEF and IEA tables. These were not fetched directly in this pass.

## Verification

Adversarial check run on 2026-12-12. Details are in `china_content_verification.csv`. I re-pulled the UN Comtrade data independently: script `_work/vcc/vpull.R`, output `_work/vcc/vpull_long.csv`. The pull covered:
- Korea and Japan imports, World and China (Japan also US and Chile), of 2825.90, 2825.20, 3801.10, 3801.90, 2504.10 and 2841.90;
- Korea and Japan exports to the World and the US of 2841.90 and 8507.60;
- US imports from Japan and Korea of 2841.90, 3824.99 and 8507.60.

Every import tonnage and China tonnage used in the shares matches the re-pull exactly. I also recomputed the share arithmetic, and it reproduces.

**Corrections**
- **Partner CAM survival, 1-year: 0.65 → 0.55 (0.40–0.75) [J].**
  - Japan's LiOH imports fell from 37.6 kt to 22.9 kt in 2025 [S]. Chinese volume fell by 21 kt, while non-China volume rose by only 6.4 kt. Over the same period, Japan's 2841.90 exports to the US rose from 54.8 kt to 67.6 kt [S].
  - So the 2025 "40% Chinese" is partly destocking. Japan's non-China LiOH, about 16.7 kt, covers only about 55% of the roughly 30 kt LiOH·H2O needed for 67.6 kt of NCA (0.44 t/t) [D]. That holds even if every tonne goes to US-bound lines.
  - On 2023–24 consumption, the pro-rata figure is about 0.4.
  - Korea's figure stays at about 0.47–0.9: pro-rata to prioritised, with pCAM binding.
- **Partner CAM survival, 3-year: 0.85 → 0.80 (0.65–0.90) [J].** The Herald (10 Nov 2026) reports on POSCO Pilbara Lithium Solution (PPLS):
  - quality certification is still incomplete;
  - operating loss of KRW 67bn in Q3 2026;
  - an MOU with China's Ronbay.
  The ramp to 43 kt for allied customers is slower than assumed. https://biz.heraldcorp.com/article/10932322 (accessed 2026-12-12)
- **Korea China share of LiOH use: 0.69 / 0.40 → about 0.79 / about 0.50 (2024 / 2025) [D].**
  - The domestic PPLS output of 20 / 30 kt [J] is not supported, since the product is uncertified as of November 2026.
  - Korea also exported 8.7 kt of LiOH in 2025, 81% of it to China [S].
  - With domestic output of 5 / 10 kt, the shares are 0.79 and 0.52.
  - pCAM still binds for Korean CAM.
- **Weights: minor.**
  - Japan's 2841.90 exports to the US were 67.6 kt by mass, not 73 kt. The 73 kt came from applying an 82% *value* share to mass. Korea's were 47.8 kt. The CAM weights stay about 0.4 KOR / 0.6 JPN.
  - Korea's 8507.60 exports to the US were 110 kt / US$2.57bn, which is about 20 GWh, not about 15 GWh. That lowers Korea's prioritised cell figure from 0.6 to about 0.5. The cell central of 0.25 is unchanged.

**Confirmed**
- Korea China share of pCAM use, 0.69 / 0.53 [D].
  - Imports were 196.27 / 140.54 kt, of which China 184.75 / 117.70 kt.
  - A mass balance points to the upper end of the domestic range. CAM exports of 211 kt plus about 50 kt of domestic sales need about 250 kt of pCAM, against 220 kt of supply. With 110 kt of domestic output, the 2025 share is 0.47.
- Japan China share of pCAM use, about 0.02 [D]. Imports were 3.55 kt, of which China 1.35 kt. If anything this is high, because 120–130 kt of CAM needs more than 75 kt of domestic pCAM.
- Japan China share of LiOH use, 0.76 / 0.40 [D]. The arithmetic holds; see the destocking caveat above. Run the 2023–24 values as a sensitivity.
- Graphite shares, 0.87 / 0.74 / 0.82 [D].
  - Korea: 81.4 / (88.0 + 5) = 0.875.
  - Japan: 120.2 / (133.1 + 30) = 0.737.
  - Japan's 2025 3801.10 World net weight is missing in Comtrade, so the roughly 73 kt total is imputed from unit values.
- China share of CAM bought by in-country cell plants, 0.53 / 0.44 direct (0.74 / 0.64 embedded) [D]. Reproduced.
- Partner cell survival: 0.25 at 1 year and 0.50 at 3 years [J].
  - Saemangeum, 37 kt/yr spherical graphite (Future Graph, a POSCO Future M subsidiary), targets mass production in H1 2027 [S, Herald / POSCO newsroom].
- US-reported code for KOR/JPN CAM is 3824.99 [S], from three pieces of evidence:
  - The US statistical line 3824.99.39.10 is "Of lithium nickel cobalt manganese oxides" (secondary tariff site, https://tariffs.wove.com/us/tariff/3824.99.39.10).
  - CBP HQ ruling H327000 puts NCM CAM in 3824.99.39, and NY N321599 puts NCM hydroxide pCAM in 2825.90.90 [search snippets, https://open-gov.usebase.io/rulings/H327000, https://open-gov.usebase.io/rulings/N321599].
  - The mirror is consistent: US-reported 3824.99 imports from Japan were 105 kt / US$1.93bn, against Japan-declared 2841.90 exports to the US of 67.6 kt / US$1.54bn.
- Scenario A (0.9) and the Decision 58/70 facts.
  - No. 58 covered:
    - cells ≥300 Wh/kg;
    - LFP CAM above density and capacity thresholds;
    - lithium-rich manganese CAM;
    - NCM/NCA hydroxide precursors;
    - artificial and mixed graphite anode;
    - equipment.
  - It took effect on 8 Nov 2025 [S: SMM, https://news.metal.com/newscontent/103596836-china-suspends-lithium-battery-and-material-export-controls-for-one-year-smm-analysis].
  - No. 70 (7 Nov 2025) suspended Nos. 55–58, 61 and 62 to 10 Nov 2026.
  - It did **not** cover NCM CAM itself or LiOH, so a scenario-B LiOH cutoff goes beyond current Chinese law.

**Gap resolved.** MOFCOM extended the suspension around 9 Nov 2026, to **10 Jan 2027**. This comes from trade press, not the MOFCOM text: Benchmark, https://source.benchmarkminerals.com/article/china-extends-pause-on-rare-earth-and-battery-export-controls-until-2027; Fastmarkets; S&P Global, https://www.spglobal.com/energy/en/news-research/latest-news/metals/112526-china-extends-us-graphite-export-control-pause-trade-impact-seen-limited. All were accessed 2026-12-12. A lapse on 10 Jan 2027 is a live trigger for scenario B.

**Not checked:** the 2025 domestic outputs of Korean pCAM, Japanese CAM and Japanese AAM (DART filings and the SMM annual report were not fetched).
