# Indonesia ledger: ratio evidence for loans, equity and other non-grant rows

Valuation follows MIT CEEPR RC-2026-10. Grants and tax benefits count at full value when awarded. Production-contingent schemes (BPDPKS biodiesel) count at amounts paid. Loans, guarantees and equity count only at their below-market element. The ratios below turn face value into that element and are applied in `tools/totals_idn.py`. Items marked "verify" rest on numbers I could not confirm from an official source in this pass.

## 1. Development-finance lenders: PT SMI and LPEI

**PT Sarana Multi Infrastruktur (PT SMI).** PT SMI funds itself in the market: bonds and sukuk priced off government securities (SBN) plus a spread, and a USD 700 million green syndicated loan in September 2023 (about Rp10.65 tn). It lends to renewable developers on project-finance terms. Renewable energy was Rp26.93 tn (22.54%) of its book in September 2025 and Rp27.6 tn by March 2026. Examples are Rp41 bn to Alam Energy for industrial rooftop solar (2023), Rp125 bn refinancing for GREI solar, and Rp950 bn of sharia financing to Indika's solar subsidiaries (June 2026). PT SMI's loan pricing is not published. Its funding advantage over a private bank is roughly the spread between SBN-linked funding and bank deposit-plus-margin funding, which is offset by its need to earn a return. The benefit to borrowers is mainly tenor and availability for first-of-a-kind projects, not a lower rate.
- **Proposed ratio 0.03** (range 0.02-0.05; verify against PT SMI rate disclosures if obtainable).
- The Rp26.93 tn row is a stock, not an annual award, so it is excluded from face totals. At 0.03 it would add only about Rp0.8 tn.

**PISP geothermal fund (managed by PT SMI).** This is government money moved from Pusat Investasi Pemerintah before 2018, used for exploration loans and government drilling. Exploration lending carries a high risk of non-repayment when wells fail, and the money is effectively risk capital.
- **Ratio 0.3 if flows are found.** In this pass only year-end balances were found (Rp2.86 / 3.00 / 3.19 / 3.52 tn for 2021-24), which are not disbursements, so the row is memo only.
- The paired World Bank GREM money is foreign and not counted.

**LPEI (Indonesia Eximbank).** LPEI lends commercially and also under government assignment (Penugasan Khusus Ekspor, the National Interest Account) with a state backstop. No LPEI energy or minerals deal with published terms was found, so no LPEI row is counted. Three points bear on the ratio:
- LPEI is a recurrent recipient of state capital. Warta Ekonomi lists a 2020 PMN of Rp5 tn shared with Kawasan Industri Wijayakusuma (verify the split).
- Large fraud-related losses show its credit standards were softer than a bank's. In the PT Petro Energy case (2015-2019 credits), KPK estimates a state loss of Rp846.9 bn, and KPK is investigating 10 other debtors.
- Its funding cost is close to sovereign.

**Proposed ratios:** ordinary LPEI loans **0.05**. PKE/NIA assignment loans **0.10-0.15**, because the state bears the credit risk.

## 2. Is PMN to PLN market-conform?

**No, largely not. Proposed ratio 0.75 (range 0.5-1.0).**

- **PLN's profits are created by the budget.** Retail tariffs for most classes have been frozen since 2017. PLN's reported profit (Rp17.76 tn in 2024, down 19.5%) exists only because the state pays electricity subsidies (Rp47.8-75.8 tn a year in 2021-24) and kompensasi (Rp24.6 tn in 2021, rising to Rp100.2 tn in 2024). Without them PLN would have made operating losses; Datanesia, citing the LKPP, puts the 2022 operating loss at about Rp35 tn. A private investor would not value PLN equity on earnings that depend on discretionary annual transfers.
- **The injections fund non-commercial assets.** The 2020-2025 injections are earmarked for remote-area (3T) transmission, rural distribution and village electrification. In 2022 the split was Rp2.56 tn transmission and Rp2.22 tn rural distribution. These assets earn a regulated return at best. In 2023-24 PLN said it needed state money because village connections do not pay back, and it funded lisdes partly from its own budget (Rp4.75 tn in 2023).
- **Returns to the state are small.** PLN's dividend to the state was about Rp0.75 tn in 2022 (Datanesia, from the LKPP), against Rp5-10 tn a year of new equity.
- **Some value is retained.** The state keeps an equity claim on assets with a long life, and transmission feeds a regulated cost base. Treating 25% as recoverable market-conform value gives 0.75. Use 1.0 for the 3T and lisdes share if you want the strict "firm in structural deficit" reading.
- **Non-cash PMN (PP 60/2019, Rp4.03 tn of state-built assets).** Use the same 0.75 ratio. The assets were paid for by ministry budgets and handed over at book value.

## 3. Is PMN to Pertamina market-conform?

The only Pertamina injections found in 2018-2025 are **non-cash** transfers of ESDM-built household gas networks (jargas) and CNG stations: PP 50/2020 (about Rp2.1 tn) and PP 48/2023 (Rp3.37 tn). A further Rp4.18 tn was requested in 2024 and is not counted.
- **Jargas runs at regulated household tariffs that do not cover cost.** The networks were built as a programme to substitute for LPG. Pertamina (through PGN) takes on operating losses, not a return.
- **Pertamina's profitability itself rests on kompensasi.** Fuel compensation was Rp44.8 tn (2018), Rp68.6 tn (2021) and Rp275.3 tn (2022), and the government settled Rp319.8 tn of 2019-2021 arrears in 2023. Profit therefore says little about the value of the equity.
- **Proposed ratio 0.8.** These are operating, depreciating assets with some value as part of PGN's network, so 20% is retained.
- Pertamina received no cash PMN for upstream or refining in the window (verify LKPP 2024-25). Fossil producer support in this ledger is therefore small: upstream oil, gas and coal tax relief plus jargas.

**The kompensasi regime itself** is recorded as consumer_relief, not producer support. It reimburses the gap between regulated retail prices and cost. One part could be argued as producer support: kompensasi paid years late (2017-2019 entitlements settled in 2019-2020, 2019-2021 settled in 2023) forces Pertamina and PLN to borrow, and the state never pays interest on the arrears. That makes it a negative, not a positive, for the SOEs. It is not counted.

## 4. Geo Dipa Energi PMN (Rp700 bn, 2020)

**Proposed ratio 0.3 (range 0.2-0.5; verify).**
- Geo Dipa is a small, profitable geothermal SOE with PLN PPAs. It deposited about Rp200 bn of dividends and payments to the treasury (VOI; verify the year).
- The injection funded the equity share of Dieng 2 and Patuha 2 (2 x 55 MW), alongside ADB loans.
- The below-market element is the gap between the return the state accepts (it targets dividends, not a full equity hurdle) and a private geothermal equity hurdle of about 14-16% on projects with exploration risk.

## 5. Tax items that need a ratio

| Row | Proposed ratio | Reasoning |
|---|---|---|
| PPh DTP panas bumi (Rp1.8-3.5 tn a year) | **0.5** (verify) | Pre-2003 geothermal JOCs pay a 34% "government share" of net operating income in lieu of all taxes. Booking the income tax as "borne by government" is partly an accounting gross-up that avoids double taxation under the contract. The real concession is that 34% is below the take a modern geothermal licence would bear (corporate tax 22% plus royalties and PNBP). BKF counts the full amount as a tax expenditure. 0.5 splits the difference; 1.0 follows BKF. |
| Pioneer tax holiday, energy/minerals share | **1.0** on the apportioned amount | Tax benefit. The uncertainty is in the apportionment (65.6% by count of 2018-Sep 2021 recipients: 34 basic metals, 29 electricity, of 96), not in the ratio. |
| EV PPnBM 0%, PPN DTP, CBU duty and PPnBM relief | **1.0** | Tax benefits at full value. The CBU import-duty and PPnBM relief is conditional on the investor's local-production commitment, backed by a bank guarantee. Forfeiture would claw back value, but none is reported. |
| Upstream oil/gas, geothermal and coal import-duty exemptions | **1.0** | BKF revenue-forgone estimates. The PSC regime arguably recovers some through cost recovery, which is ignored here. |

## 6. Rows not valued or recorded as memo

- **Danantara Patriot Bonds (Rp50 tn, 2% coupon, 2025).** The concessional element (2% against 5-7 year SBN yields of about 6-6.5%, verify) is borne by the private conglomerates that bought the bonds, not by the budget. Danantara's equity in waste-to-energy projects (30% per project) is announced and not yet disbursed. It is recorded as announced and not counted. If later counted, value the equity at a ratio near 0.2. The projects have government-set waste-to-energy tariffs paid through PLN.
- **IBC (2021) and the Inalum Freeport acquisition (2018)** were funded from SOE balance sheets and bonds, with no central-budget outlay. They are memo rows.
- **JETP (USD 20 bn announced)** is foreign-funded. It is noted and not counted.
- **The coal DMO price cap (USD 70/t)** is a regulatory transfer from miners to PLN, not a budget cost. Its value is memo only (IISD: Rp49.9-206.4 tn a year, 2021-24).
- **HGBT gas price cap.** The state's foregone gas take is Rp81.5 tn for 2020 to Q3-2024. It is recorded as consumer_relief because it relieves industrial users and PLN. The PLN share could be reclassified as fossil generation support if you want it counted.
