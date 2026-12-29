# Metal salts and iron phosphate: inputs for the US battery screen

Written 2026-12-28; web pages opened or searched that day. Tags: [S] sourced, [D] derived, [J] judgement. "Snippet" means I saw the figure only in a search summary, not on the page. Plant list: `input_metal_salts_plants.csv`. Trade figures: UN Comtrade, 2024-25; the working files were not kept in the repo.

## What the numbers say

1. **Nickel, cobalt and manganese sulphate do not limit US cells at central values.** The US makes little precursor (pCAM): 1 kt in 2035 without policy and 22.6 kt in the 80% portfolio, against 93 kt of demand. Central salt supply covers 22.6 kt of pCAM, by about a third for nickel and at least three times over for cobalt and manganese.
2. **They limit it in the bad case.** With no US plants and little allied supply, nickel feeds about 7-8 kt of pCAM and manganese about 3-7 kt.
3. **Manganese supply is all or nothing.** The 6.3 kt central figure is 20% chances on two plants. The likeliest outcome is that neither is built. Either one would cover US needs. A year of manganese sulphate at full demand costs only about $16m, so stockpiling is cheap.
4. **Iron phosphate matters most, but only for plants that use it.** Allied supply for sale is close to zero. The model's US LFP cathode plant is the ICL design, which uses iron powder and phosphoric acid and needs none.
5. **Do not apply the share-weighted iron phosphate intensity to all US cathode output.** See "Iron phosphate: how to model it".

## Values for the model (2035)

| Input | Intensity, low / central / high | Trusted US output, kt | Allied supply to the US, kt | Share Korea and Japan buy from China |
|---|---|---|---|---|
| US_NI_SULPHATE (kt Ni) | 0.39 / 0.519 / 0.58 t per t pCAM | 0 / 3.4 / 15 | 4 / 12.4 / 45 | 0.01 / 0.05 / 0.30 |
| US_CO_SULPHATE (kt Co) | 0.032 / 0.065 / 0.131 | 0 / 0.9 / 4 | 1.5 / 3.5 / 8 | 0.15 / 0.35 / 0.65 |
| US_MN_SULPHATE (kt Mn) | 0.03 / 0.061 / 0.122 | 0 / 6.3 / 30 | 0.4 / 3.4 / 12 | 0.70 / 0.85 / 0.95 |
| US_FEPO4 (kt) | 0 / 0.014 / 0.68 t per t US LFP cathode (corrected, see Verification) | 0 / 2.1 / 10 | 0 / 1.1 / 15 | 0.45 / 0.70 / 0.95 |

Low, middle and high are the size of the quantity, not good or bad.

### Need against supply (central)

| Input | Need at 93.2 kt pCAM | Need at 22.6 kt pCAM | Central supply | pCAM it can feed |
|---|---|---|---|---|
| Nickel | 48.4 kt | 11.7 kt | 15.8 kt | 30 kt |
| Cobalt | 6.1 kt | 1.5 kt | 4.4 kt | 67 kt |
| Manganese | 5.7 kt | 1.4 kt | 9.7 kt (about 0.4-3 if no US plant is built) | 159 kt |

## 1. Intensity

- **Metals [D].** NMC811 pCAM contains 0.508 t Ni, 0.064 t Co and 0.059 t Mn per t, which matches pcam_lfp.md. I add 2% metal loss [J]. The ranges run from NMC622 to a 90% nickel mix.
- **No manganese in NCA.** Tesla and Panasonic-type cathode needs none. High-manganese (LMR) cathode would need about 0.40 t Mn per t pCAM, outside the range used.
- **Iron phosphate [D].** 0.956 t per t LFP, or 0.976 with 2% loss.
- **Share of LFP cathode made from iron phosphate [J]:**

| | Low | Central | High | Basis |
|---|---|---|---|---|
| US | 0.02 | 0.35 | 0.70 | ICL design: none [S, DOE EA-2229 via pcam_lfp.md]. Mitra Chem, Wildcat and the unnamed South Carolina plant: route not found |
| Korea | 0.60 | 0.85 | 1.00 | L&F is seeking non-Chinese precursor and developing an iron-oxide route [S]. POSCO Future M's route is not stated |
| First draft, not used. Weighted: 250 kt US, 100 kt Korea | 0.19 | 0.49 | 0.79 | Volumes approximate the 80% portfolio. Without policy (10.5 and 100 kt) the central intensity is 0.78 |

## 2. Trusted US output

House probabilities are used except where the CSV gives a reason.

- **Nickel, 3.4 kt.** Three weak projects: Electra's US study (20 kt), Precision Periodic (10 kt) and Cirba (recycled feed). The US has had no primary nickel refinery since 1985 [S, USGS 2026]. Westwin (18 kt, Mississippi) would make metal, not sulphate, and is counted only in the high case.
- **Cobalt, 0.9 kt.** By-products of the same projects, plus a quarter of US Strategic Metals at 20%.
- **Manganese, 6.3 kt.**
  - Element 25, Louisiana (65 kt of sulphate): GM and Element 25 ended their 2023 supply and loan agreements. Stellantis and DOE terms were being revised [S].
  - South32, Arizona (60 kt): DOE's environmental clearance covers the first budget period only and says "No construction may occur" [S].
- **Iron phosphate, 2.1 kt.** Innophos says it will make it and targets 2028 (snippet). It gives no tonnage, so 10 kt is a placeholder.

## 3. Allied supply to US buyers

- **Nickel, 12.4 kt (was 18.5).** Terrafame (Finland) can make about 30 kt of nickel a year; I assume 25% of 27 kt could reach the US. Korea Zinc's Kemco plant ran at 24% in the first nine months of 2026, but Korean pCAM makers would need that spare output in a cutoff.
- **Nickel metal is the real cushion.** The US imported about 100 kt of primary nickel in 2025; Canada, Norway and Australia supplied 63% in 2021-24 [S, USGS]. A pCAM plant with a dissolving step can use some of it. This is why the high case is 45 kt.
- **Cobalt, 3.5 kt.** Electra (Ontario, 5.1 kt, commercial production due Q4 2027) has sold 60% to LG Energy Solution to 2029, with an option to 2032 [S, SEC filing]. Kokkola in Finland is the other source.
- **Manganese, 3.4 kt.** Mostly Vibrantz in Mexico, whose 2026 start I could not confirm. South Africa's MMC finished a 6 kt sulphate plant in June 2026 (snippet).
- **Iron phosphate, 1.1 kt (was 1.7).** First Phosphate, 10 kt planned in Saguenay, not yet built. Korean projects are for their owners' cathode.

None of this is metal already inside allied pCAM, cathode or cells. The Korean nickel is the closest to an overlap, so only 15% of it is counted.

## 4. Chinese share of Korean and Japanese supply

| Input | Trade evidence, 2025 [S/D] | Value used |
|---|---|---|
| Nickel sulphate (HS 2833.24) | China supplied 6% of Korea's imports (21% in 2024) and 3% of Japan's. Korea is a net exporter: 45.8 kt out, 11.8 kt in | 0.05. The 0.30 high case allows for Chinese-owned Indonesian nickel |
| Cobalt | China supplied 74% of Korea's cobalt oxide and hydroxide by weight. Cobalt sulphate shares a code with manganese sulphate; unit values suggest about half of Japan's cobalt sulphate imports are Chinese | 0.35 [J] |
| Manganese sulphate | China made 95% of the world's high-purity output in 2024 (USITC, snippet). It supplied 73% by weight of Korea's mixed code 2833.29 | 0.85 [J]. About 0.41 of cathode-weighted output, because Japan's NCA uses none |
| Iron phosphate | China has over 90% of world LFP precursor supply [S, MoneyToday, quoting L&F] | 0.70 of Korean LFP output = 0.82 Chinese x 0.85 using it [J] |

**Hidden dependence**
- **Phosphoric acid.** China supplied 92% of Korea's and 89% of Japan's phosphoric acid imports by weight in 2025 [S, HS 2809.20]. A Korean iron phosphate or iron-oxide plant could still stop. Domestic Korean acid output was not checked.
- **Nickel feed.** Japan's nickel matte is 92% Indonesian, mostly from Chinese-owned smelters (china_content.md). Precision Periodic would also use mixed hydroxide, a market those smelters dominate [J].
- **Cobalt feed.** Congo capped exports at 96.6 kt a year for 2026-27 [S, USGS].

## Double counting to avoid

- **Nickel.** `pcam_partner_survival` (0.80) already covers Chinese-owned Indonesian nickel. If it stays, use 0.01-0.05 here; use 0.30 only if it is removed. Neither changes results while allied pCAM is zero.
- **Iron phosphate.** `cam_lfp_li` (0.60) already covers "Chinese lithium and FePO4". Adding 0.70 on this link cuts surviving Korean LFP cathode from 40% to 30%. If the link is added, reset `cam_lfp_li` to lithium only, about 0.40 (Korea's 2025 Chinese share of lithium hydroxide).
- **Manganese in allied cathode is missing from the model.** Allied NMC cathode is cut for precursor and lithium, not for manganese. Linking these salts to US_PCAM does not fix that.

## Iron phosphate: how to model it

The engine applies intensity to all domestic output of the stage. At 0.48 t per t (the first draft's value) and about 4 kt of supply, US LFP cathode would fall to about 8 kt, although most of it may need no iron phosphate. Better options:

1. **Preferred.** Link only the plants that use it. Set the US intensity to 0 for ICL-design plants, and keep 0.70 as the Chinese share for Korean output.
2. **Bound.** Run 0.68 (US plants only, high) as a worst case and label it so.

The US-only intensity for the pipeline plants is 0.02 / 0.34 / 0.68. Weighted by output with the policy plants, the central value is 0.014.

## 5. World share, storage and substitutes

| Input | China's world share | Can it be stockpiled? | One year at full 2035 demand [D] | Substitute |
|---|---|---|---|---|
| Nickel sulphate | 31% of refined nickel (snippet, IEA 2026); most battery sulphate | Yes; metal stores better than salt | about $735m | Nickel metal, dissolved on site |
| Cobalt sulphate | 76% of refined cobalt (snippet, IEA 2026) | Yes, as metal | about $255m | Cobalt metal; lower-cobalt cathode, after requalification |
| Manganese sulphate | 95% (snippet) | Yes, kept dry; test before use [J] | about $16m | High-purity manganese metal, dissolved; NCA needs none |
| Iron phosphate | over 90% | Yes; stable in air (snippet), keep dry | about $1,900 per t | Iron powder or iron oxide plus phosphoric acid, but the plant must be built for it |

Costs use the November 2026 Chinese prices in pcam_lfp.md (July 2026 for iron phosphate), less 13% VAT at CNY 7.1 per dollar. A crisis or non-Chinese price would be higher. I found no battery-grade shelf-life data.

## Weakest numbers

1. **The share of US LFP cathode that uses iron phosphate (0.35).** I found no published route for any of the three plants in the baseline (Mitra Chem, Wildcat, South Carolina).
2. **US iron phosphate tonnage.** Innophos's 10 kt is a placeholder.
3. **US manganese (6.3 kt).** An average of outcomes that will be near 0 or above 14 kt.
4. **Allied shares available to the US (25% of Terrafame, 35% of Jervois's Kokkola volume).** Pure judgement.
5. **China's share of Korean and Japanese cobalt sulphate.** The trade code mixes it with manganese and other sulphates.
6. **Cirba.** I found nothing on its status after 2024. Metal content of its feed is judgement.

## 6. Evidence that would change the answer

- The process route at Mitra Chem, Wildcat and POSCO Future M, and L&F's precursor contracts.
- A final investment decision, or cancellation, at Element 25 or South32.
- Whether a US pCAM plant would include a metal-dissolving step. If so, nickel and cobalt drop out of the screen.
- Korean and Japanese customs data at 10 and 9 digits, which may separate cobalt from manganese sulphate.
- Innophos's planned tonnage.

## Sources (accessed 2026-12-28)

- USGS Mineral Commodity Summaries 2026: https://pubs.usgs.gov/periodicals/mcs2026/mcs2026-nickel.pdf ; https://pubs.usgs.gov/periodicals/mcs2026/mcs2026-cobalt.pdf ; https://pubs.usgs.gov/periodicals/mcs2026/mcs2026-manganese.pdf
- UN Comtrade API, reporters Korea, Japan, US and others, 2024-25: https://comtradeapi.un.org
- DOE, South32 clearance: https://netl.doe.gov/sites/default/files/2026-09/South32%20CX_BP1.pdf ; award record: https://www.highergov.com/grant/DEMS0000102
- DOE EA-2213, Cirba: https://www.energy.gov/sites/default/files/2024-07/final-ea-2213-lithium-ion-battery-recycle-2023-09-29.pdf
- Electra 6-K, March 2026: https://www.sec.gov/Archives/edgar/data/1907184/000117184326001449/exh_991.htm
- Element 25: https://mining.com.au/element-25-resets-louisiana-manganese-pathway/
- Korea Zinc and Kemco: https://biz.heraldcorp.com/article/10979698
- L&F: https://www.mt.co.kr/en/industry/2026/09/08/2026090814234089308 ; https://www.koreatimes.co.kr/business/companies/20260804/lf-leads-lfp-cathode-production-targets-non-chinese-ess-supply-chain
- POSCO Future M: https://newsroom.posco.com/en/posco-future-m-signs-joint-venture-agreement-with-cngr-and-fino-for-lfp-cathode-materials/
- Snippet only:
  - USITC manganese briefing: https://www.usitc.gov/sites/default/files/publications/332/executive_briefings/ebot_guberman_manganese_for_ev_batteries.pdf
  - IEA outlook 2026: https://www.iea.org/reports/global-critical-minerals-outlook-2026/executive-summary
  - Terrafame: https://www.miningmagazine.com/processing/news/1349785/terrafame-invests-battery-chemicals-plant
  - Other plant sources are in the CSV.
- Repo notes: pcam_lfp.md, china_content.md, battery_chain.yml, stage_coverage.csv (all read-only).

Not opened (access refused): iea.org, the Royal Society of Chemistry paper on LFP supply chains, and the Innophos, First Phosphate and MMC articles.

## Verification (independent check, 2026-12-28)

The tables above and the plant list are corrected.

| Figure | Result | Basis |
|---|---|---|
| Iron phosphate intensity 0.48 | **Corrected** to 0.014 central, 0 to 0.68 | Two faults. (1) It mixed in Korean plants, but the model applies intensity to US output only; Korean dependence belongs in the China share. (2) In the 80% portfolio, 243 kt of US output is nine ICL-design plants, which use iron powder (DOE EA-2229, in pcam_lfp.md). Only 10.5 kt of pipeline output may use iron phosphate: 10.5 x 0.34 / 253.5 = 0.014. With no policy use 0.34 |
| Terrafame 38 kt nickel as sulphate | **Corrected** to a cap of 30 kt | Design capacity is above total nickel output of about 30 kt (S&P, snippet). Actual sulphate tonnage is not published |
| Terrafame, 35% to the US | **Corrected** to 25% [J] | All products: America took 11% of 2025 sales by value, 23% in 2024; Asia 58% in 2025. Financial Review 2025: https://mb.cision.com/Public/20514/4327358/8ce607aae42653fd.pdf |
| Vale Becancour probability 0.30 | **Corrected** to 0.20 | 2022 term sheet, no investment decision found, target date passed: https://vale.com/en/nickel-sulphate-project |
| First Phosphate "placeholder" | **Corrected**: 10 kt is published, but probability cut to 0.20 | Announced 2024; still not built, no financing found (snippets, https://www.mining.com/?p=1160131 ; https://www.mining.com/?p=1206921) |
| Innophos 10 kt | **Unverified** | Product and 2028 target confirmed; no tonnage or site published |
| Kemco at 24%, new refinery in 2028 | Confirmed | Herald. 16.6 kt of salt in nine months at 24% implies about 21 kt of nickel a year, close to the 22.4 used |
| Electra 5.12 kt, Q4 2027, 60% to LG | Confirmed | SEC filing |
| Kokkola | Partly confirmed | Jervois's 6.25 kt right confirmed by snippet; it is now owned by Millstreet (US). Umicore's own share is left out; Umicore announced 41 job cuts there in December 2026: https://yle.fi/a/74-20263442 |
| Element 25: GM contracts ended | Confirmed | Article dated 30 October 2026. Stellantis terms agreed in principle only. 65 kt for the first plant confirmed by snippet |
| South32: no construction allowed | Confirmed, with a date | The determination is signed 25 October 2024. The award record shows work from July 2026 to June 2027 and up to 185 kt a year |
| Vibrantz Mexico | **Unverified** | 45 kt and a 2026 start are 2023 plans; refinanced February 2026 |
| Cirba | **Unverified** | Nothing after 2024 on the sulphate line |
| China shares of Korean and Japanese imports | Confirmed for nickel sulphate, cobalt oxide (Korea), mixed sulphates (Korea) and phosphoric acid | Recalculated from the Comtrade pull. For HS 2833.29 the 73% by weight is reproduced by summing partners (the world total has no weight); by value China is only 36%, because dearer cobalt sulphate comes from elsewhere |
| Stoichiometry and need | Confirmed | Recalculated |
| Resetting `cam_lfp_li` to 0.40 | **Unverified** | Not traced to a source |

**What changes**

- **Nickel.** Still does not limit US cells centrally, but the margin is thinner: supply feeds about 30 kt of pCAM against 22.6 kt needed.
- **Iron phosphate.** Does not limit US cathode centrally. About 3.2 kt of supply faces about 3.6 kt of need at the pipeline plants, a loss of about 1 kt of cathode.
- **Iron phosphate, worst case.** If the policy plants used iron phosphate, it would stop almost all of them. The result therefore depends on keeping the ICL design.
- **ICL's own plant was cancelled in November 2025.** Its design is proven on paper, not in US production.
