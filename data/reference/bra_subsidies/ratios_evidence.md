# Brazil: evidence for subsidy ratios (CEEPR RC-2026-10)

Under CEEPR, grants and tax benefits count at 100% of face value (tax expenditures at estimated cost), and production-contingent schemes count at the amounts paid. For loans, guarantees and equity, only the below-market element counts. This file covers those instruments. Items marked **verify** were not confirmed against a primary source.

The `agency` labels in `bra_awards.csv` carry the cost basis of each BNDES contract, so a `ratios.csv` keyed on `agency_regex` can apply the ratios below directly.

## 1. Treasury's own measure: implicit and explicit subsidies on BNDES (Tesouro, Boletim de Subsídios, 6th bimester 2025, Table I/II)

| Year | Explicit (PSI interest equalisation, accrual, R$ m) | Implicit (Treasury loans to BNDES, Custo TN minus contract cost, R$ m, current) |
|---|---|---|
| 2018 | 3,988 | 5,029 |
| 2019 | 2,433 | 2,202 |
| 2020 | 1,150 | 1,504 |
| 2021 | 680 | 1,996 |
| 2022 | 621 | 3,512 |
| 2023 | 335 | 2,004 |
| 2024 | 184 | 1,046 |
| 2025 | 208 | 1,362 |

- These are economy-wide flows on **legacy** contracts. PSI equalisation is on 2009-2015 loans (no new PSI since 2015). The implicit subsidy is on the 2008-2014 Treasury loans to BNDES, which are largely prepaid (R$ 2.17bn more was prepaid in Dec 2025). Present value of the remaining implicit subsidy: R$ 4.15bn (31 Dec 2025).
- These flows are **not** added to the ledger. They fund BNDES as a whole and are not attributable to 2018-2025 energy awards; adding them on top of the loan-level ratios would double count. Use them as a cross-check only. Electricity is about 15-20% of BNDES disbursements, so the energy-attributable implicit flow is roughly R$ 0.2-1.0bn a year (verify).
- OSU 2025 (Ministério do Planejamento) reports "Empréstimos da União ao BNDES" at about R$ 2.5bn (2024) and 1.7bn (2025) on its own method (verify the reading; the PDF table extracts poorly).
- Source: https://cdn.tesouro.gov.br/sistemas-internos/apex/producao/sistemas/thot/arquivos/publicacoes/53784_1733447/Boletim%20de%20Subs%C3%ADdios%20do%20Tesouro%20Nacional%20ao%20BNDES%20e%20a%20FINEP%20-%206%C2%BA%20Bimestre%202025.pdf

## 2. Loan-level grant elements (method)

The grant element is 1 − PV(contract payments)/principal. The loan is modelled as interest-only during grace, then constant amortisation (SAC, BNDES's usual profile). It is discounted at a market benchmark: the TLP-equivalent market rate (expected IPCA + NTN-B 5-year real yield) plus the same BNDES and credit spreads the borrower pays. This mirrors the Treasury's "Custo TN minus contract cost" logic at the borrower level. Selic (overnight) is reported for context. It is not used as the discount rate for 15-year project loans, because Selic swung from 2% (2020-21) to 15% (2025) and would overstate the subsidy in high-rate years.

Context rates, annual averages (verify exact values): Selic 6.5% (2018), 6.0% (2019), 2.8% (2020), 4.8% (2021), 12.4% (2022), 13.2% (2023), 10.9% (2024), 14.6% (2025). TJLP 6.7%, 6.2%, 4.9%, 4.9%, 6.5%, 7.2%, 7.4%, ~8.5% for the same years (verify).

| Agency label in CSV | Case modelled | Grant element | **Proposed ratio** |
|---|---|---|---|
| BNDES (TJLP) | Legacy TJLP contracts signed 2018-19: TJLP 6.7% + 2.5% vs TLP-equivalent 9.0% + 2.5%; 2y grace + 14y | 12.2% (2018), 11.5% (2019) | **0.12** |
| BNDES (TLP 2018-2019) | TLP transition: the prefixed component was still partly TJLP-based (convergence factor), gap ~1.0-1.4 pp | 5.3-7.1% | **0.06** (verify) |
| BNDES (TLP 2020-2022) | Gap ~0.3-0.6 pp as TLP converged on NTN-B | 1.6-3.5% | **0.02** (verify) |
| BNDES (TLP 2023+) | TLP fully market-linked (IPCA + NTN-B 5y); designed by Lei 13.483/2017 to remove the implicit subsidy | ~0 | **0** |
| BNDES / FNMC (Fundo Clima 2018-2023) | FNMC tranche at 0.1-1% funding cost + BNDES 0.9% + risk, blended with FAT/TLP tranche; all-in ~4.5-5.5% vs ~10-10.5%; 2y + 12y | 24-31% | **0.25** (verify) |
| BNDES / FNMC (Novo Fundo Clima 2024+) | 2024 TE ~8.0% vs ~12.8%; 2025 TE 9.0% (report) vs ~14.3%; 2y + 12y | 22.8% (2024), 23.9% (2025); Fundo Clima Automático 11.1% vs 15.5% gives 15.6% | **0.23** |
| BNDES (TR - FAT/Mais Inovacao) | NIB "Mais Inovação" line: TR (~1.5%) + 2.2% + risk ~1.5% ≈ 5.2% vs ~12.8%; 3y + 9y | 35.6% | **0.35** (verify TR level and spread) |
| BNDES (fixed rate - other programmes) | Brasil Soberano / Emergencial RS / PCA at 1.3-1.5% fixed vs ~15%, 4 years; older PRODECOOP/PCA fixed 6.5-8.5% would be lower | 30% (4-year case) | **0.30** (few energy rows; verify per programme) |
| BNDES (market-indexed: Selic/CDI/IPCA/US$) | Selic/CDI/IPCA/US$-basket priced loans | ~0 | **0** |
| BNDES (market-indexed: debentures/capital markets) | BNDES subscription of public debenture offers at offer terms | ~0 | **0** |
| BNDES (non-reimbursable) | Grant | 100% | **1.0** |

Script: `tools/ge.py` (python -I tools/ge.py).

## 3. Fundo Clima rates (MMA/BNDES, Relatório de execução FNMC 2025)

- FNMC funding cost, from CMN Res. 5.095/2023 and 5.190/2024: about **6.5% a.a.** for most modalities. That is the nominal cost of the sovereign sustainable bonds, with no hedge cost. **1% a.a.** applies to native forests and water. **9.5% a.a.** applies to solar generation. The BNDES spread is capped at 3.5% (direct) and up to 2.5% for agents (indirect).
- Average all-in rates on 2025 approvals: 8.3% overall. By line: 9.0% Transição Energética, 7.9% Indústria Verde, 2.3% forests and 11.1% Automático. Average term is 15.4 years (TE ~14.5 years). The Selic averaged ~14.6% in 2025.
- Volumes: budget R$ 10.46bn (2024) and R$ 14.03bn (2025). Approvals R$ 10.2bn and 12.55bn. Contracts R$ 6.15bn and 8.89bn. Disbursements R$ 1.10bn and 6.78bn. Funding: sovereign sustainable bonds R$ 5bn plus R$ 5bn general budget plus a R$ 2.8bn supplement in 2025.
- Pre-2023 "old" Fundo Clima contracts in BNDES open data show fixed spreads of about 2.15-3.6% on FNMC/FAT blends. Typical all-in rates were roughly 4-5.5% (verify).
- Source: https://www.gov.br/mma/pt-br/composicao/secex/dfre/fundo-nacional-sobre-mudanca-do-clima/RelatrioFundoClima2025psCG.pdf

## 4. Equity and state companies

| Case | Evidence | Proposed ratio |
|---|---|---|
| ENBPar → Eletronuclear R$ 3.5bn (Jun 2022), ring-fenced for Angra 3 | Angra 3 has no settled tariff, its completion is in doubt (2025 studies redone), and Eletronuclear needs repeated emergency capital | **0.5** (verify; loss-proxy midpoint) |
| ENBPar R$ 1.6bn (2025) and R$ 1.3bn (2023) | Announced or requested only | Excluded |
| Eletrobras capitalisation 2022 | Privatisation; Union diluted, no cash into the company | **0** (record only) |
| BNDESPar | No energy or critical-minerals equity deals identified 2018-2025 (verify against the "renda variável" open-data files) | n/a |
| Petrobras | No Union capital injection 2018-2025 | n/a |

## 5. Tax-expenditure energy shares (not ratios, but they drive face value)

These shares are applied to the DGT totals and are shown in each row's notes.

| Programme | Share | Basis |
|---|---|---|
| REIDI (PIS/Cofins) | 0.65 | MME enrolments dominate REIDI portarias (generation, transmission, distribution, mini-DG); no published split (**verify**) |
| SUDENE 75% IRPJ | 0.35 | SUDENE 2025 approvals: energy R$ 7.63bn of R$ 19.67bn investment registered (39%) (**verify** against benefit value) |
| SUDAM 75% IRPJ | 0.30 | Assumption: Amazon hydro and transmission; mining and aluminium not split out (**verify**) |
| Lei do Bem | 0.15 | Assumption (Petrobras and utilities among top users) (**verify** against MCTI annual report) |
| Infra debentures (Lei 12.431) | 0.45 | Energy is the largest issuing sector (**verify** against Fazenda/ANBIMA bulletins) |

## 6. Not valued (consumer-funded)
CDE (Treasury part 0), ANEEL R&D, ANP PD&I, RenovaBio CBIOs, A-x auctions/PROINFA, net metering and Conta-COVID/Escassez Hídrica loans are all recorded as consumer_levy or consumer_relief, at 0.
