# Türkiye subsidy-value ledger: summary

## The file

- **`tur_awards.csv`** has 144 rows, with the columns as briefed.
- **Builder:** `..\tur_tools\build_tur.py`. Run it from the scratchpad folder with `python -I tur_tools/build_tur.py tur`. Totals come from `python -I tur_tools/totals_tur.py tur/tur_awards.csv`. Downloaded sources are in `tur/dl/`.
- **Units and scope:** amounts are in full TRY, nominal, in the year shown. IFI rows are in USD, and the 2026 coal guarantee is in USD. Coverage is central government only. TVF-owned SOEs (BOTAŞ, TPAO, Eti Maden) appear only where the **central budget** pays them, or as memo rows.
- **Status counts:**

  | Status | Rows |
  |---|---|
  | awarded | 84 |
  | consumer_relief | 27 |
  | consumer_levy | 16 |
  | conditional | 10 |
  | announced | 5 |
  | binding | 2 |

- **2026 items: 8 rows, dated 2026, outside the totals below.** They are:
  - tax-expenditure projections, 62.2 bn TL (32/A electricity 8.3, 32/A mining 8.1, KDV 13/d energy share 15.2, fossil exploration 30.7);
  - Ford Otosan's 31.4 bn TL project-based support (conditional, maximum);
  - the domestic-coal purchase guarantee, about USD 8.7 bn (announced, expected to be consumer-funded);
  - the YEKA 2026 round.
- **Context rows before 2018: 3.** These are YEKA GES-1 and RES-2017 (local-content factories) and the Akkuyu purchase agreement (2010).
- **Memo rows with no amount: 31.** These are instruments with no published value: Togg tax/SSI/land elements, KVK Geçici 12, customs exemptions, EV ÖTV rates, rooftop-solar income-tax exemption, TÜBİTAK 1511/1007, TENMAK, YEKDEM, YEKA rounds, TEİAŞ, Eti Maden, TPAO Sakarya, capacity mechanism 2018-22, 2018 tax expenditures, TTK 2025.
- **Programme-year rows** use award_date YYYY-12-31, and each row's notes say so.

## Face value counted, 2018-2025 (status awarded or binding)

| Block | Rows | Face, bn TL | of which outturn | of which projection / derived | Subsidy at proposed ratios, bn TL |
|---|---|---|---|---|---|
| **Fossil tax:** KDV 13/c petroleum & precious-metal exploration (60.2) + ÖTV 7/1-b fuels for E&P (3.6) | 14 | 63.85 | 16.96 | 46.89 | 63.85 |
| **Fossil budget:** TTK hard-coal transfers 2018-24 (25.70), TPAO capital 2018 (0.25) | 8 | 25.95 | 25.95 | 0 | 25.83 |
| **Investment-certificate VAT exemption** (KDV 13/d × 0.20 energy share) | 7 | 37.34 | 11.92 | 25.43 | 37.34 |
| **Reduced corporate tax, electricity & gas sector** (KVK 32/A, NACE D) | 7 | 20.73 | 6.86 | 13.88 | 20.73 |
| **Reduced corporate tax, mining & quarrying** (KVK 32/A, NACE B, all minerals) | 7 | 24.84 | 9.57 | 15.26 | 24.84 |
| **Togg EV VAT exemption** (KDV Geçici 42, 2023) | 1 | 0.18 | 0.18 | 0 | 0.18 |
| **Budget grants:** EV fast-charging calls 1-2 (0.60), VAP efficiency grants 2023 (0.05) | 3 | 0.65 | 0.65 | 0 | 0.65 |
| **Total TRY** | 47 | **173.55** | **72.09** | **101.46** | **~173.4** |

- **Excluding fossil support** (13/c, ÖTV E&P, TTK, TPAO), the total is 83.8 bn TL.
- **Excluding fossil and all-mining 32/A**, it is 58.9 bn TL. Mining 32/A covers coal, gold and aggregates as well as critical minerals, so apply a critical-minerals share before using it.
- **By instrument (TRY face):** tax credits 146.9, grants 26.4 (TTK + budget grants), equity 0.25.
- **By year (TRY face, counted):**

  | 2018 | 2019 | 2020 | 2021 | 2022 | 2023 | 2024 | 2025 |
  |---|---|---|---|---|---|---|---|
  | 1.2 | 3.8 | 5.2 | 7.7 | 13.9 | 39.4 | 49.7 | 52.8 |

  Nominal lira; prices rose about 9× from 2018 to 2025.
- **Tax-expenditure basis by year:**
  - Outturn (beyanname-based) for 2019, 2020, 2021 and 2023, from the 2020, 2021, 2022 and 2024 GİB reports.
  - Projections for 2022 (from the 2022 report) and for 2024 and 2025 (from the 2024 report).
  - 2018 is missing.
  - For 2022, 2024 and 2025, the 32/A sector amounts are **derived** as total × the nearest outturn sector share (flagged "Derived estimate (verify)").

### IFI-financed rows (USD, 2018-2025, awarded): 17 rows, USD 6.13 bn face

| Group | Face, USD m | Suggested ratio | Subsidy, USD m |
|---|---|---|---|
| Government-spent programmes: EE public buildings 150; seismic + EE buildings 265 (EE share unknown); industrial emissions 416.7; green industry 450 (energy share unknown) | 1,281.7 | 1.0 (before shares) | ~1,282 (upper bound) |
| Sovereign guarantees on SOE loans: BOTAŞ gas storage, WB 600 + AIIB 600 (fossil); TEİAŞ REIP AF 325 | 1,525 | 0.02 | ~31 |
| TSKB pass-through lines: AIIB 2018 200, AIIB 2022 200 (verify bank), WB Green Finance 155, AIIB Phase 3 200 | 755 | 0.06 | ~45 |
| TKYB / ILBANK / Eximbank pass-through: AIIB TKYB 2019 200, ILBANK municipal solar 549, Eximbank green export 655, AIIB TKYB 2025 200 | 1,604 | 0.03 | ~48 |
| TKYB + TSKB joint: Geothermal AF 300, Distributed Energy 664 | 964 | 0.045 | ~43 |

## Recorded but not counted, 2018-2025

**consumer_relief, about 1,072 bn TL:**
- **BOTAŞ budget transfers, 491.5 bn TL:**

  | 2019 | 2021 | 2022 | 2023 | 2024 | 2025 |
  |---|---|---|---|---|---|
  | 0.8 | 30.3 | 165.4 | 74.0 | 66.0 | 155 (press, verify) |

  These support gas prices below import cost. Part went to power plants and industry, but no split is published.
- **EÜAŞ, 547.5 bn TL:**

  | 2019 | 2021 | 2022 | 2023 | 2024 | 2025 |
  |---|---|---|---|---|---|
  | 2.4 | 7.5 | 15.4 | 80.4 | 196.5 | 245.2 accrued (verify) |

- **TKİ household coal aid, 28.0 bn TL:** 1.2 bn TL a year in 2018-21, rising to 7.3 bn in 2024; 7.7 bn accrued in 2025.
- **ETKB household bill lines in 2023, 4.9 bn TL:** budget-paid gas system-use fees during free gas (3.85), and earthquake-zone write-offs and deferrals (1.05).

**consumer_levy, about 23.8 bn TL:**
- Capacity mechanism: about 4 bn in 2023; in 2024, 4.53 domestic coal and 8.31 gas; about 7 in the 12 months to Aug 2025 (Ember).
- YEKDEM, the YEKA rounds and the Akkuyu purchase agreement have no amounts. They are consumer-funded or unpaid (nothing paid on Akkuyu by 2025).

**conditional or announced (maxima, excluded):**
- Togg interest-support cap 2.86 bn TL and qualified-personnel cap 0.36 bn TL.
- Siro capital grant cap 3.75 bn TL (12.5% × 30 bn).
- Eko Temiz Enerji PV caps 0.92 bn TL; Ersan refinery caps 1.20 bn TL (2018).
- Ford Otosan 2020 (no caps published).
- HIT-30 EV (USD 5 bn) and battery (USD 4.5 bn) envelopes. No HIT-30 energy award was found.
- Eti Maden 600 t/yr lithium plant (no amount).

## Key answers to the brief

- **Togg.** Only one amount actually used has been published: the KDV Geçici 42 VAT exemption, 183.2 m TL in 2023.
  - Karar 1945 (27 Dec 2019; 22 bn TL plan) grants VAT/customs exemption, 100% tax reduction with an ÖTV offset, 80% interest support (cap 13% of fixed investment), 360 m TL personnel support, 10-year SSI and withholding support, land, and a DMO purchase guarantee for 30,000 EVs by 2035.
  - DMO took about 500 cars in 2023 and planned 3,091 in 2025.
  - No public TKYB or Eximbank facility for Togg was found. Togg's KVK Geçici 12 support is "veri temin edilememiştir" in every GİB report.
- **Siro** (Dec 2021; 30 bn TL; 15 GWh cells, 19.8 GWh packs). Grant up to 12.5%, paid at 30% a year in 2023-26, plus 50% energy support. Pack production began April 2023. Payments are not published.
- **Akkuyu.** Binding purchase guarantee at 12.35 USc/kWh. No budget payment; nothing paid by 2025. When paid, purchases run through EÜAŞ and tariffs.
- **TPAO Sakarya.** No central-budget transfers in 2019-2024. The budget support is tax: KDV 13/c rose to 13.9 bn TL in 2023 as the Sakarya drilling ramped up, and there is the ÖTV fuel exemption. The revenue-share exemption (Karar 3416, 2021) is not quantified.
- **Eti Maden lithium.** Kırka pilot plant, 10 t/yr, opened Dec 2020. The 600 t/yr plant was still at tender in 2025. Both are self-funded, with zero budget transfers.

## Gaps

1. **GİB tax-expenditure reports.** Reports for 2019 (2018 outturn), 2023 (2022 outturn), and 2025/2026 (2024-2025 outturn) were not retrievable. The new gib.gov.tr is a JavaScript app, and the Wayback Machine lacks them. The legal500 summary gives only totals (2025 total 3,170 bn TL). This is the main driver of "projection" values. Refresh 2022, 2024 and 2025 once the PDFs are found.
2. **KDV 13/d energy share.** The 0.20 share is an assumption. It is based on energy's share of certified fixed investment, 20.9% in 2023 and 19.7% in H1 2024. Pre-2023 shares were not found.
3. **Not estimated anywhere:** customs-duty exemptions under certificates, the budget-paid interest support and SSI premium support by sector, the EV ÖTV rate advantage, and Togg's ÖTV offset.
4. **KİR 2025.** It was published 19 Nov 2026 but not retrieved. TTK 2025 is missing; BOTAŞ, EÜAŞ and TKİ 2025 come from the press.
5. **TÜBİTAK 1511/1007 energy calls and TENMAK.** No amounts. Use IEA RD&D or TÜBİTAK activity reports if needed.
6. **TKYB, Eximbank and state-bank own-book energy lending.** Not itemised, and no rates published per loan. The CBRT rediscount subsidy is quasi-fiscal and out of scope.
7. **Missing series:**
   - VAP grants for years other than 2023 (small).
   - YEKDEM annual cost.
   - Capacity mechanism 2018-22.
   - YEKA 2019-2024 winners and prices: details marked verify.
8. **Project-based decisions after 2021.** None in batteries, solar or wind were found apart from Siro and Ford (verify against the Resmî Gazete index). No HIT-30 energy awards were found.
9. **Unverified details.** The date and decision number of the Ford Otosan 2020 decision, the Eko Temiz Enerji interest cap (reported as 350 thousand TL), and the AIIB 2022 facility's bank are all unverified.

## Sources

**Tax expenditures:** GİB Vergi Harcamaları Raporu 2020, 2021, 2022 and 2024, via web.archive.org (URLs in the CSV). The Ek I tables give totals; Ek IV gives sector tables for 32/A.

**SOE transfers:** HMB Kamu İşletmeleri Raporu 2020, 2023 (EN) and 2024 (ms.hmb.gov.tr), with the "Bütçeden Transferler" row per SOE. Press for 2025: Evrensel, Endeks24, Foreks.

**Ministry of Energy:** ETKB 2023 Faaliyet Raporu (enerji.gov.tr).

**Incentive decisions:**
- Karar 1945 (Togg), via alomaliye.com.
- Siro (Habertürk, 18 Dec 2021).
- Ford Otosan (Milliyet Uzmanpara 2020; BloombergHT 2026).
- 2018 project-based decisions (Mynet/AA, 23 Jun 2018).
- HIT-30 (PwC, Kacır).
- Fast-charging calls (Ekonomi Gazetesi).

**Energy markets and SOE projects:**
- Capacity mechanism (Habertürk/AA, Mar 2025).
- Coal guarantee and capacity (Ember, Oct 2025).
- Akkuyu (World Nuclear Association).
- Eti Maden (ETKB news id 750; Türkiye Gazetesi).
- YEKA (alomaliye 2026; BloombergHT).

**IFIs:**
- World Bank project API: search.worldbank.org/api/v2/projects, country TR.
- AIIB news and project pages.

**Incentive statistics:** Paratic, reporting Sanayi ve Teknoloji Bakanlığı data.
