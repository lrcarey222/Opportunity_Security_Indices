# Argentina subsidy-value ledger: summary

- **File:** `arg_awards.csv`, 317 rows, columns as briefed.
- **Build:** from this folder, run `python -I tools/build_arg.py .`. It reads:
  - `dl/pa_energy.csv`, which `tools/pa_extract.py` builds from the nine Presupuesto Abierto *crédito anual* zips in `dl/pa/`;
  - `dl/gt/serie.xlsx`, the Gastos Tributarios series;
  - `tools/manual_rows.py`, the hand-researched rows.
- **Totals:** `python -I tools/totals_arg.py .` writes them to `tools/totals.txt`.
- **Amounts:** in **full nominal currency units**, mostly ARS. Each row carries its date. USD is used only where the instrument is denominated in dollars: the 2019 Plan Gas arrears bonds, BICE multilateral lines, RIGI commitments and the EV quota. Budget amounts are *devengado* (accrued). Tax expenditures are the Ministry of Economy's revenue-forgone estimates.
- **Scope:** national government only. Provincial schemes are noted in Gaps but not counted. National transfers to provinces for national programmes are counted, for example network works and the Plan Gas.Ar royalty component.
- **Status counts:** awarded 218, consumer_relief 78, conditional 14 (the RIGI framework plus 13 approved projects), binding 4, consumer_levy 2, announced 1.
- **2026 items:** 33 rows dated 2026. They are listed separately and are not in the 2018-2025 totals.
- **Memo rows:** 25 rows have no max/disbursed amount: RIGI (14), Plan Gas.Ar AE38 bond settlements, the FODER guarantee, Cafayate/BICE, the EV duty quotas (3), Dec. 929/2013, RADPIP, Barril criollo, the Zona Fría surcharge and Atucha III.
- **Programme-year rows** use award_date YYYY-12-31, and each row's notes say so.

**Inflation warning.** Consumer prices rose roughly 100-fold between 2018 and 2025, so nominal ARS sums across years mean little. Use the USD column, which converts each year at the official annual average rate:

| | 2018 | 2019 | 2020 | 2021 | 2022 | 2023 | 2024 | 2025 | 2026 |
|---|---|---|---|---|---|---|---|---|---|
| ARS per USD | 28.09 | 48.24 | 70.54 | 95.09 | 130.82 | 296.2 | 915.0 | 1,240 (verify) | 1,450 (verify) |

## Face value counted, 2018-2025 (status awarded or binding, with amounts)

| Block | Rows | ARS bn (nominal sum) | USD bn (annual FX) | USD bn at ratios |
|---|---|---|---|---|
| **A. Gas production payments**: Res. 46/2017 Vaca Muerta unconventional gas 2.17 (+ royalty 0.30); Plan Gas.Ar Treasury compensation 1.62 (+ royalty 0.22); 2017 Plan Gas arrears paid in 2019 bonds 1.58; Plan Gas I-III residuals 0.18 | 26 | 1,245.2 | 6.07 | 6.07 |
| **B. Fossil SOEs and gas infrastructure**: ENARSA/IEASA capital transfers (GPNK etc.) 2.83; YCRT coal 0.89; Aporte Solidario gas via ENARSA 0.69; Gasoducto Norte reversal 0.52; provincial gas networks 0.20 | 30 | 1,718.3 | 5.13 | 5.13 |
| **C. Power and nuclear SOEs, hydro, grids**: Santa Cruz dams 1.03; Yacyretá 0.61; NA-SA 0.40; transmission works 0.24; Dioxitek 0.08; Salto Grande 0.04; FODER and Comahue ~0 | 41 | 626.6 | 2.40 | 2.40 |
| **D. R&D and demonstration**: RA-10 0.34, CAREM-25 0.34, nuclear development programme 0.18, fuel cycle 0.10, CNEA non-nuclear 0.08, enrichment 0.01, UniLiB 0.003 | 46 | 360.2 | 1.04 | 1.04 |
| **E. Renewable-power tax expenditures**: Leyes 26.190/27.191 0.79; distributed generation Ley 27.424 0.001 | 12 | 265.4 | 0.79 | 0.79 |
| **F. Biofuel tax expenditures**: bioethanol 1.57 (regime line 2018-21 plus fuel-tax line 2022-25); biodiesel 0.86 | 16 | 823.1 | 2.43 | 2.43 |
| **G. Mining regime (Ley 24.196) and mining transfers** | 12 | 1,055.2 | 1.77 | 1.77 |
| **H. Deployment and demand-side grants**: efficiency and clean-energy household programmes 0.12, PERMER II 0.07 | 12 | 30.2 | 0.20 | 0.20 |
| **I. BICE loans** (IDB-GCF USD 160m, AFD USD 44.8m) | 2 | 9.9 | 0.20 | 0.01 |
| **Total** | 197 | **6,134.0** | **20.03** | **19.84** |

- **Fossil (A+B):** USD 11.2bn. **Clean, nuclear and minerals (C-I):** USD 8.8bn. Of the latter, nuclear (NA-SA, CNEA, Dioxitek) is about USD 1.4bn and hydro (Santa Cruz, Yacyretá, Salto Grande) about USD 1.7bn.
- **By instrument (USD bn):** grant 8.8, production_payment 6.1, tax_credit 5.0, loan 0.2 (face).
- **Main sensitivity:** Plan Gas.Ar (incl. royalties) is USD 1.84bn of block A. It is counted as producer support because the brief says so. On a price-gap reading it is consumer relief (see `arg_ratios.md` §4).

**By year, ARS bn nominal (counted):**

| Block | 2018 | 2019 | 2020 | 2021 | 2022 | 2023 | 2024 | 2025 |
|---|---|---|---|---|---|---|---|---|
| A Gas production payments | 10.7 | 107.4 | 45.6 | 112.0 | 56.2 | 141.0 | 396.3 | 376.1 |
| B Fossil SOEs / gas infrastructure | 3.9 | 2.4 | 10.6 | 150.3 | 106.0 | 391.9 | 797.6 | 255.8 |
| C Power/nuclear SOEs, hydro, grids | 14.2 | 12.0 | 25.9 | 35.9 | 34.4 | 78.5 | 98.4 | 327.3 |
| D R&D, demonstration | 2.6 | 4.5 | 6.8 | 14.4 | 25.2 | 51.4 | 118.5 | 136.6 |
| E Renewables tax | 1.4 | 0.5 | 14.0 | 18.5 | 10.4 | 23.6 | 72.1 | 124.8 |
| F Biofuels tax | 14.7 | 18.4 | 15.9 | 26.3 | 36.0 | 40.2 | 227.1 | 444.5 |
| G Mining | 3.4 | 4.4 | 4.4 | 8.1 | 14.7 | 144.0 | 367.3 | 509.0 |
| H Deployment/demand grants | 0.6 | 5.1 | 0.7 | 1.0 | 2.4 | 5.0 | 5.6 | 9.9 |
| I BICE loans (face) | – | 9.9 | – | – | – | – | – | – |
| **Total ARS bn** | 51.5 | 164.6 | 124.0 | 366.5 | 285.3 | 875.4 | 2,082.8 | 2,183.9 |
| **Total USD bn** | 1.83 | 3.41 | 1.76 | 3.85 | 2.18 | 2.96 | 2.28 | 1.76 |

## Consumer price support (consumer_relief: recorded, not counted)

**Split rule** (details in `arg_ratios.md` §5):

- **CAMMESA:** all transfers are current transfers (5.1.9) that close the gap between the seasonal price and the cost of supply. They are 100% consumer relief.
- **ENARSA/IEASA:** current transfers in "Asistencia Financiera" (5.5.2), which fund LNG/Bolivia/fuel imports resold below cost, are consumer relief. Capital transfers (5.5.7) are counted, and so are activities the budget names as production or infrastructure (Aporte Solidario gas, hydro dams, Gasoducto Norte).

ARS bn nominal:

| Item | 2018 | 2019 | 2020 | 2021 | 2022 | 2023 | 2024 | 2025 | 2026 YTD |
|---|---|---|---|---|---|---|---|---|---|
| CAMMESA transfers | 103.1 | 138.7 | 323.1 | 695.8 | 1,154.4 | 1,758.2 | 3,579.8 | 3,586.8 | 5,192.4 |
| ENARSA/IEASA current transfers | 51.5 | 43.2 | 46.5 | 141.9 | 306.9 | 700.0 | 1,460.2 | 1,027.3 | 584.2 |
| Gasoil vs gasoline fuel-tax differential (GT) | 27.9 | 45.1 | 58.2 | 91.4 | 107.4 | 123.6 | 559.8 | 819.4 | 985.7p |
| Southern-region fuel-tax exemption (GT) | 8.9 | 12.5 | 13.2 | 24.9 | 30.6 | 37.4 | 190.4 | 366.7 | 541.5p |
| 45% gasoil fuel-tax credit, transport/agro/mining (GT) | 6.7 | 9.1 | 12.0 | 20.1 | 24.3 | 31.5 | 106.9 | 213.7 | 250.1p |
| Impuesto PAIS exemption, energy + food imports (GT) | – | – | – | – | – | 60.6 | 320.6 | – | – |
| HOGAR LPG / garrafas | 6.7 | 6.3 | 8.6 | 19.1 | 41.9 | 74.9 | 145.3 | gap | 8.4 |
| Zona Fría (budget-funded from 2025) | – | – | – | – | – | – | – | 40.6 | 109.3 |
| Gas/LPG/propane distributor compensation | 9.8 | 7.8 | 8.2 | 12.5 | 17.0 | 17.7 | 35.6 | 15.4 | 0.3 |
| Gas producer compensation, residential bonus (Res. SE 24/2025) | – | – | – | – | – | – | – | 17.2 | 6.1 |
| Other (transport fuel compensation, distribution agreement, FSCT, CNG, border cities) | 14.4 | 2.7 | 3.0 | 0.5 | 0.5 | – | – | – | – |
| **Total ARS bn** | 229.0 | 265.4 | 472.8 | 1,006.2 | 1,683.0 | 2,803.8 | 6,398.5 | 6,087.0 | 7,678.0 |
| **Total USD bn** | 8.15 | 5.50 | 6.70 | 10.58 | 12.86 | 9.47 | 6.99 | 4.91 | 5.30 |

Consumer relief over 2018-2025 is **USD 65.2bn**, about 3.3 times the counted total. (p = Gastos Tributarios projection.)

**consumer_levy (recorded, not counted):**
- Barril criollo, a crude price floor of USD 45/bbl (Dec. 488/2020).
- The Zona Fría gas-bill surcharge, 2021-2024 (Ley 27.637).

**announced (excluded):** Atucha III / Hualong One, USD 8.3bn EPC contract with CNNC (Feb-2022), with no execution.

## RIGI (conditional, not counted)

No RIGI tax-expenditure line exists in the Gastos Tributarios 2024-2026 report or series, so every approval is recorded as conditional with its investment commitment in `total_investment`. The framework row is Ley 27.742, 8-Jul-2024.

**2025 approvals (USD 15.44bn committed):**

| Project | Sector | Province | USD m |
|---|---|---|---|
| El Quemado (YPF Luz) | Solar, 305 MW | Mendoza | 211 |
| VMOS | Oil pipeline | Río Negro / Neuquén | 2,486 |
| Southern Energy | FLNG | Río Negro | 6,878 |
| Rincón (Rio Tinto) | Lithium, 60 kt LCE | Salta | 2,724 |
| Hombre Muerto Oeste (Galan) | Lithium | Catamarca | 217 |
| Parque Eólico Olavarría | Wind | Buenos Aires | 255 |
| Los Azules (McEwen) | Copper | San Juan | 2,672 |

**2026 approvals (USD 26.20bn, listed separately):**

| Project | Sector | USD m |
|---|---|---|
| Vicuña | Copper | 9,737 |
| Los Toldos II Este | Oil and gas | 6,432 |
| Rincón de Aranda | Oil and gas | 4,522 |
| MARA / Agua Rica | Copper | ~4,000 |
| San Matías export gas pipeline | Gas pipeline | 1,300 |
| Sal de Oro II (POSCO) | Lithium | 208 |

**Excluded as out of scope:** Sidersa steel (USD 286-296m), Fértil Pampa urea (USD 2,693m) and Gualcamayo gold (USD 665m). Most exact approval dates are marked verify.

## 2026 (listed separately, not in the totals above)

- **Budget:** devengado year-to-date to 29-Nov-2026. Counted-status rows total ARS 755bn:
  - NA-SA 155.0, Plan Gas.Ar 156.2 incl. royalties, RA-10 112.8, Yacyretá 111.9, YCRT 108.9;
  - ENARSA capital and Gasoducto Norte 30.2, CNEA programmes 45.5, efficiency and grids 34.5.
- **Gastos Tributarios 2026 projections:** mining regime 595.9, bioethanol 407.2, biodiesel 244.4. The renewables regime (Leyes 26.190/27.191) shows 0 for 2026.
- **Total counted-status 2026:** ARS 2,003bn (about USD 1.4bn at 1,450, verify).
- **2026 consumer relief:** ARS 7,678bn, including CAMMESA 5,192 YTD.
- **Also dated 2026:** the RIGI approvals above and the 2026 EV/hybrid duty quota (memo).

## Gaps and caveats

1. **Mining regime (Ley 24.196)** covers all metal mining, including gold and silver. The lithium/copper share is not published, so it is counted in full. The 2023 jump (ARS 14.6bn to 143.3bn) is investment-driven: income-tax benefits and import-duty exemption on lithium plant capital goods. **Verify** a critical-minerals share if needed.
2. **Tax expenditures not costed by the Ministry:** RIGI; export-duty relief under Dec. 929/2013 / Ley 27.007; the EV/hybrid duty quotas (Dec. 331/2017; Dec. 49/2025, with a USD 280m/yr ceiling); accelerated depreciation and early VAT refunds under Ley 27.191. They are memo rows or absent. The renewables line covers only fiscal-credit certificates and import duties.
3. **GT values** for 2018-2025 come from the Sept-2025 series, which restates earlier editions. 2024-2025 are the latest estimates, not final.
4. **ENARSA capital transfers** (USD 2.83bn) are not broken down by work in the budget. 2022-2024 is mostly GPNK stage 1 (verify). The 2020-21 IEASA capital lines (ARS 73bn) predate GPNK construction and may be thermal or hydro works (verify).
5. **HOGAR 2025:** no budget line found in the 2025 file (the programme continued; it may be booked elsewhere). Recorded as a gap.
6. **Plan Gas.Ar 2024 AE38 bond settlements** (ARS 132bn) are assumed to be inside 2024 devengado and are not added. The **2017 Plan Gas arrears** (USD 1.58bn, 2019 bonds) are added because they bypassed the expenditure budget. Verify the amount actually delivered.
7. **MinCyT/Agencia I+D+i energy calls** (FONARSEC, FITS Energía), CONICET energy research and Y-TEC's own budget are not compiled; only UniLiB is in. INVAP's energy work is captured through CNEA payments (RA-10, CAREM). INVAP itself is a Río Negro provincial company with no national transfer line.
8. **BICE disbursements** under the IDB-GCF and AFD lines were not found; the rows carry ceilings and commitments. No Banco Nación energy line falls inside the window.
9. **FODER guarantee value** is not estimated (no fee, no call). It is a memo row; an indicative bound of USD 12-35m a year is in `arg_ratios.md`.
10. **Yacyretá transfers** (USD 0.61bn) are counted as producer support. Part may in substance fund the regulated tariff (verify).
11. **CAREM-25** was halted in 2024, with no 2025 execution. **RA-10** is a multipurpose research reactor, counted in full.
12. **Provincial schemes (noted, not counted):**
    - provincial royalty reductions and Neuquén/Chubut incentives;
    - JEMSE's 8.5% stake in Cauchari-Olaroz (Jujuy), Fomicruz (Santa Cruz) and EMESA (Mendoza);
    - provincial gross-receipts (IIBB) exemptions;
    - Banco Provincia's FODIS solar line;
    - Mendoza's renewables credit line.
13. **FX for 2025-2026** (1,240 and 1,450 ARS/USD) is approximate (verify against BCRA Com. A 3500).

## Sources (main)

- **Budget execution:** Ministerio de Economía, Presupuesto Abierto, *crédito anual* datasets 2018-2026 (`https://dgsiaf-repo.mecon.gob.ar/repository/pa/datasets/{year}/credito-anual-{year}.zip`). Devengado by programme, activity, project and economic class down to subparcial (recipient). The 2025 file was updated 05-Jul-2026; the 2026 file, 29-Nov-2026.
- **Tax expenditures:** Ministerio de Economía, DNIAF, *Gastos Tributarios – Datos Serie 2001-2026* (Sept-2025) and *Informe sobre Gastos Tributarios años 2024-2026* (argentina.gob.ar/economia/ingresospublicos/gastostributarios).
- **Plan Gas arrears:** Res. MINEM 97/2018 (Econojournal, 3-Apr-2018); Res. Conjunta 21/2019 (argentina.gob.ar normativa). Plan Gas.Ar bond settlements: Res. Conjunta 62/2024 (Ámbito, 15-Nov-2024).
- **RIGI:** Ministerio de Economía RIGI site and 11-Jun-2026 release; Ámbito (14-Oct-2025); Chequeado (Jul-2025); iProfesional (9-Oct-2026); Boletín Oficial 31-Jul-2026 (Sal de Oro II).
- **FODER / World Bank guarantee:** World Bank P159901; Econojournal (10-Aug-2017).
- **BICE lines:** Energía Estratégica (16-May-2019, IDB-GCF, Dec. 278/2019); AFD project page; CAF (Dec-2018).
- **UniLiB:** CONICET (8-Jul-2021 and later notes).
- **EV quota:** Dec. 49/2025; argentina.gob.ar notice on the 2026 allocation.
- **Others:** Dec. 929/2013, Dec. 277/2022 (RADPIP), Dec. 488/2020 (barril criollo), Ley 27.637 (Zona Fría), World Nuclear News (Atucha III).
