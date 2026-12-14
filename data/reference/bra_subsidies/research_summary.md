# Brazil subsidy-value ledger: summary

- File: `bra_awards.csv`, 557 rows, columns as briefed. Builder: `tools/build_bra.py`, run with `python -I tools/build_bra.py .` from this folder. It reads `dl/dgt.json` (built by `tools/dgt_extract.py` from the three DGT xlsx files) and `dl/bndes_naoauto.csv`.
- Amounts are in **full BRL**, nominal. Scope is federal only. State ICMS incentives (e.g. Convênio 101/97, Bahia for BYD) are excluded.
- Status counts: binding 399 (all BNDES contracts; 202 itemised + 197 aggregate rows, incl. 2026), awarded 121, consumer_levy 21, consumer_relief 8, announced 8.
- 2026 items: 63 rows (dated 2026). They are listed separately and are not in the totals below: DGT 2026 projections plus Mover R$ 3.9bn give R$ 16.9bn; BNDES 2026 contracts give R$ 17.9bn.
- 20 rows have no amount. These are memo rows for instruments with no published value (EV import-duty and IPI benefits, Rehidro, offshore wind framework, RenovaBio, ANEEL R&D, Repetro 2022/2024/2025, ANP 2018-20 and 2025, Eletrobras capitalisation and others).
- Programme-year rows (tax expenditures, aggregates, CDE, ANP) use award_date YYYY-12-31; each row's notes say so.

## Face value counted, 2018-2025 (status awarded or binding)

| Block | Rows | Face R$ bn | Subsidy R$ bn at proposed ratios |
|---|---|---|---|
| **Fossil tax**: REPETRO-SPED (154.0; TCU/Inesc, 2022/24/25 missing), REIQ petrochemicals 7.5, LNG PIS/Cofins 5.4, PPT gas power 1.9 | 32 | 168.9 | 168.9 |
| **Regional IRPJ (energy share)**: SUDENE 31.2 (×0.35), SUDAM 19.5 (×0.30) | 16 | 50.7 | 50.7 |
| **Automotive tax**: regional auto regime 29.3, Rota 2030 12.4, Mover 7.3 | 16 | 49.0 | 49.0 |
| **Other energy tax**: Lei do Bem energy share 7.4, REIDI energy share 4.9, biodiesel 4.5, infra debentures energy share 2.5, RENUCLEAR 0.5, wind turbines 0.2 | 40 | 20.0 | 20.0 |
| **BNDES loans** (contracted, non-automatic; 2018-25 rows; incl. 1 non-reimbursable R$ 0.01bn) | 348 | 158.6 | 10.4 |
| – of which TLP | 152 | 98.9 | 3.2 |
| – of which Fundo Clima (old + new) | 86 | 19.8 | 4.6 |
| – of which TJLP legacy | 33 | 9.5 | 1.1 |
| – of which TR (Mais Inovação) and other fixed-rate | 22 | 4.3 | 1.5 |
| – of which market-indexed and debentures | 54 | 26.1 | 0 |
| **Equity**: ENBPar → Eletronuclear (Angra 3) 3.5; Eletrobras capitalisation recorded at 0 | 2 | 3.5 | 1.75 |
| **Total** | | **450.6** | **~300.7** |

- By instrument (face): tax credits 288.5, loans 158.6, equity 3.5, grants ~0.
- **Excluding fossil tax**, face is R$ 281.7bn and subsidy about R$ 131.8bn. Fossil BNDES lending (thermal 14.1, oil 8.0, gas 6.0, together R$ 28.1bn face) adds little subsidy, because it is mostly TLP- or market-priced.
- BNDES face value by technology: distribution 33.3, transmission 29.3, wind 22.9, solar 19.2, thermal 14.1, ethanol 10.0, oil 8.0, gas 6.0, auto 4.0, hydro 2.4, biofuels 1.6, non-ferrous mining 1.3, electrical equipment 0.7, aluminium 0.6; Fundo Clima transport and industry about 2.4.
- BNDES subsidy by contract year (R$ bn face / subsidy): 2018 29.3/2.38, 2019 20.7/1.30, 2020 26.3/0.56, 2021 13.5/0.31, 2022 11.3/0.44, 2023 16.5/0.28, 2024 22.8/2.72, 2025 18.2/2.43. The 2024-25 jump is the "Novo Fundo Clima" and the TR-priced NIB lines.
- Cross-check: BNDES disbursements to electricity (all channels, open data "por subsetor BNDES") were 15.8, 13.2, 14.8, 15.8, 16.7, 11.2, 17.3, 14.9 = **R$ 119.7bn** for 2018-25. Contracts in the ledger for generation, transmission and distribution total R$ 123.7bn (contract value, not disbursement).

**Tax expenditure by year (R$ m, from the rows):**

| Programme | 2018 | 2019 | 2020 | 2021 | 2022 | 2023 | 2024p | 2025p |
|---|---|---|---|---|---|---|---|---|
| SUDENE ×0.35 | 2,163 | 1,774 | 2,172 | 6,771 | 4,765 | 4,199 | 4,533 | 4,869 |
| SUDAM ×0.30 | 1,214 | 1,178 | 1,317 | 3,771 | 3,205 | 2,719 | 2,935 | 3,153 |
| Regional auto | 5,378 | 6,918 | 4,710 | 4,619 | 2,112 | 1,551 | 1,718 | 2,264 |
| Rota 2030 / Mover | – | 855 | 881 | 1,596 | 3,828 | 4,502 | 691 + 3,500 | 3,800 |
| Lei do Bem ×0.15 | 372 | 469 | 530 | 830 | 1,144 | 1,264 | 1,364 | 1,466 |
| REIDI ×0.65 | 512 | 817 | 1,028 | 514 | 550 | 443 | 478 | 514 |
| Biodiesel | 2,008 | 2,116 | 98 | 97 | 60 | 0 | 44 | 48 |
| REPETRO | 25,000d | 25,000d | 50,000 | 25,000d | gap | 29,000 | gap | gap |

(p = DGT projection; d = derived from the TCU cumulative.)

## Not counted (recorded)
- **consumer_levy**:
  - CDE: receipts 20.1 / 20.2 / 21.9 / 23.9 / 32.1 / 35.0 / 37.2 bn for 2018-24, and a 49.2 bn budget for 2025. The Treasury part is **0**: ANEEL NT 31/2023 shows no OGU transfer in the 2021-23 budgets; other years are assumed 0 (verify).
  - ANP PD&I: 3.0 / 4.4 / 3.9 / 4.2 bn for 2021-24.
  - ANEEL R&D, RenovaBio CBIOs, A-x auctions and PROINFA, net metering, Luz para Todos.
- **consumer_relief**:
  - PIS/Cofins fuel cuts (DGT "Combustíveis") 31.2 / 29.9 / 31.2 bn for 2021-23. The 2021 and 2023 values are identical, so treat them as suspect (verify).
  - Eletrobras CDE contributions, R$ 32.1bn over 25 years.
  - BNDES share of the Conta-COVID (2.65bn) and Escassez Hídrica (0.98bn) syndicated loans.
  - Tarifa Social federal line, and Auxílio Gás / Gás do Povo.
- **announced** (ceilings or headlines, excluded):
  - PHBC hydrogen credits, R$ 18.3bn from 2028.
  - Rehidro.
  - Offshore wind law (Lei 15.097/2025).
  - BNDES/FINEP strategic-minerals call: R$ 5bn; 56 projects selected Jun 2025, R$ 45.8bn of investment.
  - NIB R$ 300bn.
  - Eco Invest 1st auction, R$ 6.8bn demand.
  - ENBPar R$ 1.3bn (2023) and R$ 1.6bn (2025).

## Gaps and cautions
1. **REPETRO dominates** (R$ 154bn, 34% of face). It is outside the DGT, and the only figures are TCU (2020 >R$ 50bn; 2018-21 >R$ 125bn) and Inesc (2023 R$ 29bn). 2018, 2019 and 2021 are derived by spreading the TCU residual evenly; 2022, 2024 and 2025 are blank. Decide whether a suspension regime for E&P imports counts as producer support for this comparison.
2. **Energy shares** for SUDENE, SUDAM, REIDI, Lei do Bem and infra debentures are estimates (see `bra_ratios.md` §5). SUDENE and SUDAM alone contribute R$ 50.7bn. A ±10 pp change in the SUDENE share moves the total by about R$ 9bn.
3. **2024-2025 tax figures are DGT projections** from the 2023 bases-efetivas edition, the latest published. The Mover values equal the statutory limits, because the credits actually authorised are not published.
4. **Indirect automatic BNDES operations** (Finame, BNDES Automático, Fundo Clima Automático via banks) are not itemised. Examples are Finame Baixo Carbono for distributed solar and the 2025 Fundo Clima Automático (R$ 2.0bn approved).
5. **Fundos Constitucionais (FNE/FNO/FCO)** and **FDNE/FDA** credit subsidies (OSU benefícios creditícios) finance much of the Northeast wind and solar build-out. No energy split is published, so they are not in the ledger.
6. **Import-duty waivers** (ex-tarifário for solar/wind/battery parts, zero II on EVs to 2023, the 2024-26 phase-in and quota) and the EV IPI reduction are outside the DGT and have no published cost. They are memo rows.
7. **FINEP and FNDCT** (CT-Energ, CT-Petro, CT-Mineral, subvenção) and the **INB / CNEN / SGB** budgets were not collected. RD&D should come from IEA RD&D (Brazil is an IEA association country; check coverage).
8. **CDE coal subsidy, CCC (isolated-system fuel) and wire-charge discounts for incentivised renewables** are inside the CDE consumer_levy rows, not itemised. The 2023 CDE budget table extracts poorly.
9. The Eletronuclear equity ratio (0.5) and the pre-2023 Fundo Clima ratio (0.25) are judgement calls (verify).
10. Some source_url values are landing pages rather than documents: MDIC NIB, MDS, RenovaBio, Luz para Todos, ANEEL home.

## Sources
- Receita Federal, DGT bases efetivas quadros (Q XXVI), editions 2020 (series 2018-23), 2022 (2020-25) and 2023 (2021-26): https://www.gov.br/receitafederal/pt-br/centrais-de-conteudo/publicacoes/relatorios/renuncia/gastos-tributarios-bases-efetivas
- BNDES open data, operações não automáticas and desembolsos por subsetor: https://dadosabertos.bndes.gov.br/dataset/operacoes-financiamento ; https://dadosabertos.bndes.gov.br/dataset/desembolsos
- Tesouro Nacional, Boletim de Subsídios ao BNDES e FINEP, 6th bimester 2025.
- Ministério do Planejamento, Orçamento de Subsídios da União 2025 (10th edition).
- MMA/BNDES, Relatório de execução FNMC (Fundo Clima) 2025.
- ANEEL Nota Técnica 31/2023 (CDE 2023 budget); Câmara infographic on CDE receipts.
- SUDENE, Relatório de incentivos: pleitos aprovados em 2025.
- ANP, Relatório anual de tecnologia e meio ambiente 2023/2024.
- TCU (Repetro audit), Inesc (oil-industry tax relief 2015-2023).
- Leis 14.902/2024 (Mover), 14.990/2024 (PHBC), 14.948/2024 (Rehidro), 15.097/2025 (offshore wind), 14.182/2021 (Eletrobras), 14.300/2022 (DG); Decree 13.096/2026.
- BNDES strategic-minerals call page; ENBPar board minutes (Jun 2022); press for the EV import-duty schedule and Eco Invest.
