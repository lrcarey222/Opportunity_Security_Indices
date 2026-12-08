# Indonesia subsidy-value ledger: summary

- **Ledger file:** `idn_awards.csv`, 142 rows, columns as briefed.
- **Builder and totals:** the builder is `tools/build_idn.py`; run `python -I tools/build_idn.py .` from this folder. Totals come from `tools/totals_idn.py` (output in `tools/totals.txt`). Source PDFs, the tax-expenditure workbook and extracted text are in `dl/`.
- **Units and scope:** amounts are in **full IDR**, nominal. Two memo/announced rows are in USD: JETP and the Inalum-Freeport memo. The ledger covers the central government only. Regional governments are excluded: regional vehicle-tax (PKB/BBNKB) exemptions for EVs are noted, not counted.
- **Status counts:** awarded 90, binding 7, consumer_relief 41, announced 3, conditional 1.
- **Programme-year rows:** tax expenditures, subsidies and BPDPKS payments use award_date YYYY-12-31, and their notes say so.
- **Ceiling rows:** rows whose notes contain "CEILING" are budget allocations and are excluded from totals. They are the 2025 EV PPN DTP allocation, the 2021 government geothermal drilling allocation, and the 2025/2026 subsidy and kompensasi pagu.
- **Stock row:** the PT SMI renewable loan book (Rp26.93 tn outstanding, Sep-2025) is a stock and is also excluded.
- **2026 items (7 rows, listed separately, not in totals):**
  - BKF projections for 2026: PPnBM 0% for EVs Rp2.71 tn, hybrids Rp0.46 tn, PPh DTP panas bumi Rp4.18 tn, and the tax-holiday energy/minerals share Rp4.81 tn.
  - PT SMI Rp950 bn of solar financing to Indika.
  - The Project Dragon (CATL-IBC) tax holiday, still under assessment in July 2026 (conditional).
  - Energy subsidies in the 2026 budget, about Rp210 tn (consumer_relief, ceiling).

## Face value counted, 2018-2025 (status awarded or binding), IDR tn

| Block | Rows | Face | At proposed ratios |
|---|---|---|---|
| **A. Biodiesel price-gap payments, BPDPKS** (5.5 / 3.2 / 28.0 / 51.9 / 34.5 / 18.3 / 29.4 / 47.2) | 8 | 218.0 | 218.0 |
| **B. EV and vehicle demand side**: PPnBM 0% EV, hybrid PPnBM, EV PPN DTP 2023-24, CBU import-duty 0% and PPnBM DTP 2024-25, e-motorcycle purchase and conversion subsidies | 18 | 25.7 | 25.7 |
| **C. Pioneer tax holiday**, energy/minerals share (65.6% of the economy-wide total) | 8 | 25.7 | 25.7 |
| **D1. Geothermal PPh DTP** | 8 | 23.0 | 11.5 |
| **D2. Geo Dipa PMN** (2020) | 1 | 0.7 | 0.2 |
| **D3. Geothermal import duty and PBB relief; Ditjen EBTKE deployment spending** (2019, 2020, 2023, 2025) | 16 | 3.6 | 3.6 |
| **E. PLN equity**: cash PMN for 2019, 2020, 2021, 2022, 2023 and 2025, plus non-cash 2019 | 7 | 38.5 | 28.9 |
| **F. R&D**: Badan Litbang ESDM, 2019-2020 | 2 | 0.8 | 0.8 |
| *Clean, minerals and grid subtotal (A-F)* | 68 | *336.0* | *314.4* |
| **G1. Upstream oil, gas and coal tax relief** (import duty, PBB; the 2018-20 duty line also includes geothermal) | 15 | 4.3 | 4.3 |
| **G2. Pertamina non-cash PMN** (household gas networks, 2020 and 2023) | 2 | 5.5 | 4.4 |
| *Fossil producer subtotal (G)* | 17 | *9.8* | *8.7* |
| **Total counted** | 85 | **345.7** | **323.0** |

Biodiesel is 63% of the counted total. It is a palm-oil-levy fund (BPDPKS), counted as a public production payment as briefed. Excluding it, the total is Rp127.8 tn face. Non-biodiesel clean, minerals and grid support is Rp118.0 tn.

Face value by year (IDR tn):

| | 2018 | 2019 | 2020 | 2021 | 2022 | 2023 | 2024 | 2025 |
|---|---|---|---|---|---|---|---|---|
| Fossil (G) | 0.2 | 0.4 | 2.9 | 0.5 | 0.7 | 4.3 | 0.3 | 0.4 |
| Clean / minerals / grid (A-F) | 8.1 | 18.5 | 38.4 | 64.1 | 48.4 | 39.3 | 47.3 | 71.9 |

The fossil block is small by construction: SOE price support runs through kompensasi, which is recorded as consumer relief below.

## Consumer price support (status consumer_relief: recorded, not counted), IDR tn

| | 2018 | 2019 | 2020 | 2021 | 2022 | 2023 | 2024 |
|---|---|---|---|---|---|---|---|
| Fuel + LPG subsidy (2018-20 combined; 2021-24 diesel/kerosene + LPG) | 97.0† | 84.4† | 47.9† | 83.8 | 115.6 | 95.6 | 101.8 |
| Electricity subsidy | 56.5† | 52.7† | 60.9† | 47.8 | 56.1 | 68.7 | 75.8 |
| Kompensasi BBM (entitlement year) | 44.8 | 30.8 | 45.9† | 68.6 | 275.3 | 126.9 | 116.1 |
| Kompensasi listrik | (in 2019) | 45.4 (2018+19) | 17.9 | 24.6 | 72.1 | 74.0 | 100.2 |
| VAT exemption on household electricity | n/a | n/a | n/a | 6.2 | 7.7 | 8.6 | 9.2 |
| **Total** | **198.3** | **213.3** | **172.6** | **230.9** | **526.9** | **373.8** | **403.0** |

† These figures are from memory of LKPP totals or derived, and need verifying (see notes in the CSV).

Also recorded:
- 2025 budget ceilings: energy subsidies Rp203.4 tn and kompensasi about Rp190.9 tn. The 2025 VAT exemption projection is Rp11.7 tn.
- HGBT industrial gas price cap: Rp81.5 tn cumulative, 2020 to Q3-2024.
- Coal DMO price cap: memo only; IISD estimates Rp49.9-206.4 tn a year.
- Total consumer relief recorded, excluding ceilings: Rp2,212 tn.

## Gaps and caveats

1. **Firm-level tax holidays.** No cost is published for any nickel smelter, HLI Green Power, IBC or CATL. They sit inside the apportioned economy-wide tax-holiday rows. The 65.6% share is by count of recipients, not value (verify). The economy-wide tax allowance (Rp0.3-1.2 tn a year) is omitted because no sector split was found.
2. **EV PPN DTP.** The 2023 figure is DJP realisation (Rp400.6 bn). The 2024 figure is a BKF projection (Rp901 bn). For 2025 only the Rp2.8 tn allocation was found, so it is excluded. CBU duty and PPnBM relief for 2025 are projections.
3. **BPDPKS 2018-2019.** 2018 is January-November only. 2019 is derived from cumulative totals. Both need verifying against BPDPKS annual reports, which were not reachable. 2022 is rounded (Rp34.5 tn). 2024-25 come from press reports of BPDP statements.
4. **PLN PMN.** The 2020 PP number is unconfirmed. 2023 (Rp10 tn) is taken from secondary realised-PMN lists. 2024 shows no evidence of disbursement and is recorded as announced. 2025 (Rp3 tn) was approved, but disbursement after Danantara took over is unconfirmed.
5. **Not found:**
   - Danantara 2025 energy and downstreaming disbursements. Only the Rp50 tn Patriot Bond for waste-to-energy (announced) was found.
   - Cash PMN to Pertamina, MIND ID, Antam or IBC. None was found in 2018-2025 (verify LKPP 2024-25).
   - PT SMI deal-level terms and any LPEI energy or minerals deal.
   - BRIN energy R&D lines after 2021, and Badan Litbang ESDM for 2018.
   - Ditjen EBTKE spending for 2018, 2021, 2022 and 2024.
   - Realised government geothermal drilling spend (the 2021 Rp450 bn allocation is excluded).
   - Rooftop-solar central incentives. None exist at the central level apart from EBTKE-built PLTS.
6. **Fossil producer support** is small in this ledger by design. Kompensasi and subsidies are consumer relief. The coal DMO cap and HGBT are regulatory or revenue transfers recorded as memo or consumer relief. Benchmark-dependent estimates in the IISD annex are left out because they are not budget items: the VAT exemption on crude, coal and gas (Rp12-46 tn), the zero coal export tax (Rp23-42 tn) and the small-miner royalty rates. The 2018-2020 oil and gas PBB relief was not reliably extracted.
7. **Foreign money** (JETP, World Bank GREM, ADB loans to Geo Dipa) is noted and not counted.

## Sources (main)

- Kemenkeu BKF, Laporan Belanja Perpajakan: the 2020 ebook (2016-2020 estimates), the 2023 Buku 2 (DTP items, PPh DTP panas bumi) and the 2024 Buku 2 with its estimate table for 2021-2027 (`dl/tabel.txt`). Available from fiskal.kemenkeu.go.id/publikasi/tax-expenditure-report.
- IISD (Feb 2026), *Energy Support Measures in Indonesia by Energy Source: Data and References Annex*, FY2021-2024. Used for subsidies, kompensasi, the coal DMO cap, PISP and PPh DTP 2024.
- ESDM: Ditjen EBTKE LAKIN 2020, 2023 and 2025; Badan Litbang ESDM LAKIN 2019 and 2020; ESDM news on B30.
- Regulations: PP 51/2019, PP 60/2019, PP 83/2021, PP 27/2022 (PLN); PP 50/2020, PP 48/2023 (Pertamina); PP 52/2020 (Geo Dipa); PMK 38/2023, 8/2024, 9/2024, 10/2024, 12/2025, 135/2024 (EVs).
- Press reports of official statements: Kontan, Bisnis, Detik, CNBC Indonesia, Okezone and DDTC News. Used for BPDPKS, e-motorcycles, PLN PMN, kompensasi arrears, HGBT (DPR budget office analysis no. 162) and Danantara.
