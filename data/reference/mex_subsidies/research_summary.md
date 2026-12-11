# Mexico subsidy-value ledger: summary

- File: `mex_awards.csv`, 164 rows, columns as briefed. Builder: `tools/build_mex.py`, run with `python -I tools/build_mex.py .` from this folder. Totals come from `tools/totals_mex.py` (output in `tools/totals.txt`). Source PDFs and extracted text are in `dl/`.
- Amounts are in **full MXN**, nominal. Two rows are in USD: the P-Caps row and the Dos Bocas memo row. Totals convert USD at annual average MXN/USD (2025: 19.2, verify).
- Scope is federal only. State programmes are excluded, including Baja California's share of Techos Solares and state vehicle-tax (tenencia/refrendo) exemptions for EVs.
- Status counts: awarded 93, consumer_relief 56, binding 11, announced 4.
- **2026 items:** 15 rows dated 2026, listed separately and not in the totals below. They are Pemex PEF 2026 at Ps 263.5bn appropriated (Ps 100.4bn received in H1); DRR 2026 tax-expenditure estimates (renewables deduction 19.4bn, ISAN EV 7.1bn, EV deduction 2.7bn, other small lines); LitioMx Ps 13.9m; and consumer relief (IEPS fuel stimulus 28.7bn ex-ante vs about 108.4bn realised to 25-Sep-2026; CFE tariff subsidy Ps 52.7bn in H1).
- **Memo rows:** 15 rows carry no max/disbursed amount. They are the Dos Bocas memo rows (amounts sit inside the Pemex injections), Puerto Peñasco and the CFE 2025-2030 plan (CFE own funds), the Nafin first-tier balance, the lithium nationalisation, the LPG cap / Gas Bienestar and the voluntary gasoline cap, CONUEE, the 2019-20 R&D sectoral funds, the Plan México economy-wide decrees, the Pemex Strategic Plan, and the 2026 Techos Solares second stage.
- Programme-year rows (tax expenditures, transfers, injections by year) use award_date YYYY-12-31, and each row's notes say so.

## Face value counted, 2018-2025 (status awarded or binding)

| Block | Rows | Face MXN bn | At proposed ratios MXN bn |
|---|---|---|---|
| **A. Pemex capital contributions** (122.1 / 46.3 / 316.4 / 188.3 / 166.6 / 156.5 / 396.2 for 2019-2025) | 7 | 1,392.4 | 1,392.4 |
| **B. Pemex DUC/DEXTH stimulus credits** (decrees; IMCO) | 5 | 326.0 | 326.0 |
| **C. DUC rate cuts 2020-24 (Ps 710bn) + 2025 DPB relief (26.6)** | 6 | 736.6 | 368.3 |
| **D. Other Pemex support**: FONADIN Deer Park 23.0 (foreign); pagaré prepayment 38.7 | 2 | 61.7 | 26.9 |
| **E. Pemex financing**: P-Caps (USD 11.35bn), Banobras supplier vehicle (191.9 paid), Banobras/Bancomext/Nafin direct loans (4.0) | 5 | 413.8 | 34.6 |
| **F. FONADIN equity in ex-Iberdrola gas plants** | 1 | 45.0 | 4.5 |
| *Fossil subtotal (A-F)* | 26 | *2,975.5* | *2,152.6* |
| **G. Renewable-generation tax expenditures** (100% ISR deduction ISRE.DF.6; CUFIER stimulus) | 14 | 58.0 | 58.0 |
| **H. EV and charger tax expenditures** (ISAN exemption, EV ISR deduction, 30% charger credit) | 24 | 21.7 | 21.7 |
| **I. Efficiency and household solar** (FOTEASE 2018-20, Nafin/FIDE Eco-Crédito, Techos Solares) | 5 | 1.6 | 1.5 |
| **J. R&D** (FMP-funded SENER-CONACYT sectoral funds 2018, Olinia) | 4 | 3.0 | 3.0 |
| **K. Critical minerals and mining** (small-miner tax credit, LitioMx, FIFOMI) | 12 | 2.3 | 1.3 |
| *Clean energy / minerals subtotal (G-K)* | 59 | *86.6* | *85.5* |
| **Total counted** | 85 | **3,062.1** | **2,238.0** |

Fossil face value excluding the benchmark-dependent DUC-cut block (C) is Ps 2,238.9bn.

Face value by year (MXN bn):

| | 2018 | 2019 | 2020 | 2021 | 2022 | 2023 | 2024 | 2025 |
|---|---|---|---|---|---|---|---|---|
| Fossil (A-F) | 0.0 | 177.9 | 137.8 | 467.6 | 418.8 | 446.0 | 494.8 | 832.6 |
| Clean / minerals (G-K) | 7.4 | 6.0 | 8.7 | 7.6 | 8.5 | 9.1 | 14.9 | 24.5 |

## Consumer price support (status consumer_relief: recorded, not counted), MXN bn

| | 2018 | 2019 | 2020 | 2021 | 2022 | 2023 | 2024 | 2025 | Total |
|---|---|---|---|---|---|---|---|---|---|
| IEPS fuel stimulus (EF.DP.1, incl. border zone) | 107.8 | 84.7 | 14.7 | 76.0 | 328.4 | 180.0* | 26.4 | 18.7 | 836.7 |
| Electricity tariff subsidy transfers to CFE | 81.4† | 75.2 | 70.0 | 70.3 | 82.2 | 76.6 | 81.6 | 84.8 | 622.1 |
| Diesel IEPS credits (trucking, agriculture), fishing/farm fuel, carbon-tax feedstock credit | 36.2 | 43.0 | 22.5 | 32.2 | 3.8 | 19.3 | 98.8 | 104.0 | 359.8 |

\* 2023 is our estimate (DRR ex-ante 272.6bn looks high; the LIF-vs-collected gap was 50.5bn); verify.
† 2018 is derived from a cumulative figure; verify.

The IEPS figures are SHCP's in-year PGF/DRR estimates. Realised 2022 was about Ps 395-397bn. The diesel-credit lines are fuel-use relief to trucking and farm firms, and are classed as consumer relief.

## Gaps and caveats

1. **Pemex 2025** uses full-year contributions of Ps 396.2bn (Banco Base, from Pemex 2025 statements; IMCO Jan-Sep: 380.1). Check against the Cuenta Pública 2025 Pemex notes. Whether part of the 2025 injections was funded by sovereign issuance linked to the P-Caps or buybacks could not be settled; the P-Caps row is kept separate because Pemex books it as its own debt.
2. **The DUC rate-cut block** is a modelled estimate against a 65% benchmark (Banco Base annual split; IMCO total 724.1bn). There is no official SHCP figure.
3. **Tax expenditures** are SHCP ex-ante estimates for the same year. There is no 2023 DRR on the SHCP page, so 2023 uses the 2022 edition's projection column. ISRE.DF.6 includes efficient (gas) cogeneration with no split. The ISAN and ISR EV lines include hybrids.
4. **Missing amounts:** the complementary IEPS stimulus to Pemex and importers (Decreto 4-Mar-2022); Gas Bienestar losses; the CFE agricultural vs residential subsidy split; SENER-CONACYT fund transfers for 2019-2020 (2018 split by statutory shares); FIFOMI credit outside 2024; FIRA energy lending; Bancomext export or foreign-asset finance (none found); the cost of the Plan México immediate-deduction decree (economy-wide, memo).
5. **CFE:** apart from the tariff-subsidy transfer, no federal capital transfer to CFE or budget-funded transmission line was found. Puerto Peñasco, the 2025-2030 plan and CFE's coal purchases from small Coahuila producers are not fiscal transfers and are recorded as memo rows or omitted.
6. **Critical minerals:** support is negligible. LitioMx's budget is payroll only (Ps 2-16m a year). No exploration funding by the Servicio Geológico Mexicano is included.
7. **FX:** the P-Caps row is converted at 19.2 MXN/USD (verify). The Iberdrola deal value is shown in total_investment at 17.0.

## Sources (main)

- Pemex capital contributions: Pemex 20-F FY2019 and FY2023 (sec.gov); Cuenta Pública 2021 and 2024 Pemex corporate notes (cuentapublica.hacienda.gob.mx); IMCO *Pemex en la mira* 3T2025; Grupo Financiero Base, *Apoyos del Gobierno Federal a Pemex* (2026).
- DUC and DPB: IMCO *Nuevo régimen fiscal de Pemex* (Apr 2025); CIEP *Apoyos fiscales y patrimoniales a Pemex* (Oct 2023); Banco Base (above).
- Tax expenditures: SHCP *Presupuesto de Gastos Fiscales* 2018-2020 and *Documento de Renuncias Recaudatorias* 2021, 2022, 2024, 2025, 2026 (finanzaspublicas.hacienda.gob.mx/.../congreso/infoanual/{year}/).
- IEPS fuel revenue cross-check: Cuenta Pública RFP tables 2021-2025 (tomo III 1PEJ.06.RFP).
- CFE tariff subsidies: IMCO *CFE en la mira* 4T2025 and 2T2026.
- Deer Park (FONADIN): Cuenta Pública 2021 Pemex notes. Iberdrola plants: SHCP Comunicados 21, 23 (2023) and 7 (2024).
- Dos Bocas: Pemex via El Universal and Vanguardia; ASF audits 2022-0217 and 2023-0244.
- P-Caps: Cleary Gottlieb; Banco Base. Banobras supplier vehicle: Mexico Business News; Banco Base.
- Development-bank terms: Cuenta Pública 2024 Pemex TCC table; Nafin Informe Anual 2024.
- FOTEASE: SENER Informe FOTEASE 2020. Energy R&D funds: ASF audit 2018-0092.
- LitioMx: Cuenta Pública 2024, Expansión, Bloomberg Línea. Olinia: SECIHTI release 7-Jan-2025. Techos Solares: El Imparcial (CFE figures). Puerto Peñasco: AFD, Energía a Debate. FIFOMI: Cuenta Pública 2024.
