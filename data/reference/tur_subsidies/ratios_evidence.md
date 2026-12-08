# Türkiye: evidence for subsidy ratios (CEEPR RC-2026-10)

Under CEEPR, grants and tax benefits count at 100% of face value, with tax expenditures at estimated cost. Production-contingent schemes count at the amounts paid. For loans, guarantees and equity, only the below-market element counts. This file covers those instruments. Items marked **verify** were not confirmed against a primary source.

## 1. What the ledger actually contains

- **No Turkish budget money is lent in any loan row.** Every `loan` and `guarantee` row in `tur_awards.csv` is IFI money (World Bank IBRD, AIIB), all in USD. It is passed through TKYB, TSKB, Türk Eximbank or ILBANK, or lent to BOTAŞ or TEİAŞ. The central-government element is the **sovereign (Treasury) guarantee**. Where the government spends the loan itself (public-building efficiency, industrial-emissions grants), the row is coded `grant`.
- **TKYB and Eximbank own-book lending is not itemised.** Neither bank publishes contract-level energy loans or their pricing. The gap is noted in `tur_summary.md`.
- **Two equity rows:** TTK (coal) capital transfers, coded `grant`, and a 2018 TPAO capital transfer.
- **Togg interest support** sits in a `loan` row with status `conditional`. It is a budget-paid interest subsidy, and the amount paid is not published.

## 2. Rates for benchmarking (lira)

| Year-end | CBRT policy rate | CPI Dec/Dec | Notes |
|---|---|---|---|
| 2018 | 24.0% | 20.3% | verify |
| 2019 | 12.0% | 11.8% | verify |
| 2020 | 17.0% | 14.6% | verify |
| 2021 | 14.0% | 36.1% | Deeply negative real rates; directed credit cheap in real terms |
| 2022 | 9.0% | 64.3% | Same; selective credit "macroprudential" rules |
| 2023 | 42.5% | 64.8% | Tightening from June 2023 |
| 2024 | 47.5% | 44.4% | TL commercial loan rate 68.29% in Q1 2024 (CBRT) |
| 2025 | 38.0% (verify) | ~31% (verify) | Easing cycle |

- TLREF tracks the policy rate closely (verify by year from Borsa İstanbul).
- In 2021-2022 even market TL rates were far below inflation. A below-market test against TLREF then understates the real subsidy. CEEPR's benchmark is the market rate, so the ledger does not adjust for this.

## 3. Directed and concessional credit (not in the central budget)

- **CBRT export rediscount credits (via Türk Eximbank).** The CBRT, not the budget, sets the cost. In Dec 2024 the total cost was cut to 29.93% (from 35%) while the policy rate was 47.5%. That is about 37% below policy. In April 2024 the rediscount discount rate was 50.75% against a 50% policy rate. Sources: bloomberght, ekonomim, Dec 2024; CBRT "Reeskont ve Avans Faiz Oranları".
  - This is a quasi-fiscal CBRT subsidy, outside the central-government scope, and is not counted.
  - If you want it, apply roughly 0.3 to the TL interest differential over the loan life on energy exporters' rediscount credits. No energy split is published.
- **Interest support under incentive certificates.** These are budget payments by the Ministry of Industry and Technology.
  - Karar 2012/3305 gave points off TL loans by region, roughly 3-7 points, and off FX loans, roughly 1-2 points. Strategic and priority investments got up to 5 TL / 2 FX points. Most energy generation was eligible for VAT and customs exemption only (verify).
  - Project-based decisions are richer. **Togg:** 80% of interest, capped at 13% of realised fixed investment, for 10 years (Karar 1945). **Ersan refinery:** cap 555 m TL. **Eko Temiz Enerji:** cap 350 m TL (verify).
  - Under CEEPR these are grants at amounts paid. None of the paid amounts are published, so the ledger records the caps as `conditional`, excluded.
- **Treasury-subsidised agricultural loans (Ziraat, TKK; HMB "gelir kaybı" payments)** may include on-farm solar irrigation. No energy split is published, so they are not counted.

## 4. Pass-through IFI lines (TKYB, TSKB, Eximbank, ILBANK): suggested ratio for the Treasury guarantee

- **IBRD lending.** Variable-spread loans price at roughly SOFR + 0.5-1.2% for 15-25 years. Sub-loans carry the IBRD cost plus the bank margin and usually go to private developers.
- **AIIB facilities.** They are sovereign-backed; for example, TKYB 2025 is USD 200 m over 15.5 years.
- **Benchmark.** Without the sovereign guarantee, TSKB is a private bank and would have to borrow at its own spread, roughly 150-300 bp over the sovereign in 2018-2025 (verify with TSKB Eurobond yields). TKYB is 99% Treasury-owned, so its spread over the sovereign is small (about 0-100 bp).
- **Sovereign risk itself.** Türkiye's 5-year USD CDS was roughly 300-900 bp over 2018-2023 and about 250-300 bp in 2025 (verify). This is the cost IFIs avoid through preferred-creditor status, not a Turkish subsidy.
- **Suggested ratios** (applied to face value):
  - 0.03 for TKYB and ILBANK pass-through lines (state-owned borrower).
  - 0.06 for TSKB lines (private borrower: about 150 bp × 6-7 year average life ≈ 6-9% PV; use the low end).
  - 0.02 for sovereign guarantees on SOE borrowing: BOTAŞ gas storage and TEİAŞ REIP AF.
  - 0 for EBRD lines through private banks without a guarantee (memo row).
- **Concessional donor money.** CTF money in the Geothermal project is concessional (0.25-0.75% for 40 years), but it is donor money, not Turkish.

## 5. SOE equity and capital transfers

| Recipient | Rows | Suggested ratio | Evidence |
|---|---|---|---|
| TTK (hard coal) | 7 (2018-2024) | 1.0 | Capital transfers cover recurring operating losses. TTK's period result was -6.4 bn TL in 2024 (KİR 2024 Table 8), so there is no expectation of a market return. Coded `grant`. |
| TPAO 2018 (250.8 m TL) | 1 | 0.5 (verify) | Profitable SOE, but the capital is unremunerated (no dividend policy tied to it). Use the same convention as Brazil's ENBPar/Eletronuclear (0.5). |
| Eti Maden lithium plant | 2 (no amount) | 0 until a budget transfer exists | SOE own funds. Eti Maden pays dividends (9.3 bn TL in 2024). |
| TPAO Sakarya | 1 (memo, 0) | n/a | No budget transfers in 2019-2024. Funded by TPAO and TVF. |

## 6. Guarantees

- **Togg DMO purchase guarantee (30,000 EVs to 2035).** DMO buys at commercial list prices (verify), so the below-market element is the transfer of demand risk. Suggest 0-0.05 of purchase value; purchase values are not published.
- **Akkuyu PPA (12.35 USc/kWh, 15 years).** The subsidy is the premium over the market price, roughly 12.35 c against wholesale of about 6-7 c/kWh (2024-25). That premium is paid by EÜAŞ and recovered through tariffs, so it should be recorded as `consumer_levy` unless the budget pays. Nothing was paid by 2025.
- **Domestic-coal purchase guarantee 2026-2030 (75 USD/MWh, 60% of output).** Ember estimates about 8.7 bn USD in payments, 27-34% above the market or TEİAŞ cost. The subsidy element is about 0.25 of payments. It is a 2026 item.

## Sources

- HMB Kamu İşletmeleri Raporları 2020 / 2023 (EN) / 2024
- CBRT reeskont announcements (Dec 2024)
- Resmî Gazete Karar 1945 (Togg, via alomaliye)
- World Bank and AIIB project pages (URLs in the CSV)
- Ember (Oct 2025) on the coal purchase guarantee
- World Nuclear Association (Akkuyu)
