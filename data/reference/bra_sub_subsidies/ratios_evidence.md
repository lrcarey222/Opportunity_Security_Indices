# Brazil states: development-bank loan terms vs market, proposed subsidy ratios

Valuation follows MIT CEEPR RC-2026-10. Tax benefits and grants count at full value. Loans count only at their below-market element. The ledger rows (`bra_sub_awards.csv`) carry face value, and the ratios below turn face value into subsidy value. Every ratio is a judgement call (verify). None was computed contract by contract, because the state banks do not publish contract-level rates.

## 1. Why state-bank loans carry little state subsidy

- **Most energy credit from BRDE, BDMG, Badesul, Desenbahia and AgeRio is BNDES on-lending**: Finame, Finem, Fundo Clima and BNDES Automático. The state bank adds a spread of about 1-4% a year and takes the credit risk.
  - The concessional element (TJLP/TLP, or Fundo Clima's low fixed rates) comes from BNDES and the Treasury, not from the state.
  - The federal file did not itemise these **indirect** BNDES operations (its gap 4). So these rows do not double count federal rows. Still, the subsidy should be attributed to the federal level, or split.
- **Own-funded lines are usually Selic-indexed**, for example Desenvolve SP's Linha Economia Verde at Selic + 0.17% a month, about Selic + 2.1% a year from April 2023.
  - The relevant market comparison is SME bank credit (BCB working-capital and investment rates for firms). That ran about Selic + 8-15% a year in 2019-2025.
  - The state gap therefore lies in the margin, and it is partly offset by the agency's own funding cost and loss provisioning.
- **Multilateral pass-through** (EIB to BDMG, AFD and others to BRDE) is priced at roughly the bank's cost plus a margin. The subsidy element is small and partly foreign. It is not counted as a state subsidy.
- **State interest equalisation** is the real state subsidy channel. The state budget pays part of the interest, as in Paraná's Banco do Agricultor Paranaense and its "Juro Zero" lines, which BRDE and Fomento Paraná operate and which include rural solar. These are grants and should be recorded at the equalisation outlay. No energy-specific outlay was found (gap).

## 2. Terms found

| Bank (owner) | Line | Rate / terms found | Funding | Source |
|---|---|---|---|---|
| Desenvolve SP (SP) | Linha Economia Verde (LEV) | Selic + 0.17%/month (from Apr 2023; earlier 0.25%/month), up to 120 months, up to 36 months grace | Own and state funds | semil.sp.gov.br (2023) |
| Desenvolve SP (SP) | LEV Municípios (solar, LED) | Selic-indexed, sub-national borrower | Own funds | as above |
| BRDE (RS/SC/PR) | Energy / BRDE Mais Energia | TLP or IPCA-indexed + BRDE spread; long tenors (15-20 years for small hydro) | Mostly BNDES on-lending; multilaterals | BRDE folders; 2024 annual report |
| BDMG (MG) | BDMG Sustentabilidade (solar) | Not published; EIB-funded tranche (R$ 170m partnership) | EIB, BNDES, own | Diário do Comércio |
| Desenbahia (BA) | Renewable-energy lines; FNE Sol/Verde operated with BNB | FNE rates from 0.63%/month quoted for solar (institution unclear, verify) | FNE (federal constitutional fund), own | A Tarde |
| Badesul (RS), AgeRio (RJ) | Energy and green lines | Not found | BNDES on-lending, own | (gap) |

## 3. Proposed ratios (subsidy ÷ face value), state-attributable

| Case | Ratio | Rationale |
|---|---|---|
| BNDES on-lending through a state bank (TLP or market-indexed Finame/Finem) | **0.00 state** (federal ratio applies: 0.03 for TLP) | The concession is federal. The state spread is at or above cost. |
| BNDES Fundo Clima on-lending through a state bank | **0.00 state**; federal 0.25 (pre-2023) or about 0.20 (Novo Fundo Clima) | The concession is federal. Use the federal file's ratios if these rows are counted. |
| Own-funded Selic + about 2%/yr green SME lines (Desenvolve SP LEV) | **0.10** | Gap to SME market of about 6-10 pp a year on a declining balance. Net of the agency's funding cost and expected loss, the present-value gap is about 8-12% of principal over 10 years with 3 years' grace. |
| Own-funded municipal energy loans (LEV Municípios, BRDE municipal solar and LED) | **0.05** | Sub-national borrowers already borrow near Selic. The gap is small. |
| Multilateral pass-through (BDMG-EIB, BRDE-AFD) | **0.03** | Cost-plus pricing; the subsidy element is small and partly foreign. |
| FNE-funded lines operated by Desenbahia or BNB (FNE Sol/Verde) | **0.00 state**; federal about 0.30 | FNE is a federal fund. Record it federally if at all (the federal file lists FNE as gap 5). |
| State interest equalisation (Paraná Banco do Agricultor, others) | **1.00** of the equalisation outlay | Budget grant. |
| Blended default for the BRDE and BDMG rows in this ledger | **0.03** | Mostly BNDES and multilateral funding. |

## 4. Applied to the ledger rows

| Rows | Face R$ m | Ratio | Subsidy R$ m |
|---|---|---|---|
| BRDE 2024 region (365.5), BRDE RS 2023 (479.8), BRDE RS 2019-22 derived (388.7) | 1,234.0 | 0.03 | 37.0 |
| BDMG 2019 (37.3), 2024 (279.2) | 316.5 | 0.03 | 9.5 |
| Desenvolve SP LEV 2019-22 (342.9) | 342.9 | 0.10 | 34.3 |
| Desenvolve SP LEV Municípios 2019-22 (22.8) | 22.8 | 0.05 | 1.1 |
| **Total** | **1,916.2** | | **≈ 82** |

The BRDE Paraná 2024 row (R$ 159m) has a blank amount because it overlaps the region-wide 2024 row.

## 5. Other non-full-value items

- **Release of accumulated ICMS credits** (São Paulo ProVeículo Verde, Paraná's R$ 300m export-credit release in 2025): these refund tax already paid. The subsidy element is the time value, roughly the credit times the Selic times the years of acceleration. A 0.10-0.20 ratio is suggested, and the ProVeículo Verde row is a ceiling (status announced) anyway.
- **ICMS deferral (diferimento) regimes** (Bahia Desenvolve for BYD, Minas Gerais TTS for lithium, São Paulo GWM): pure deferral is worth the time value. Desenvolve combines deferral with a discount on early payment of the deferred balance, which makes the discount close to full value. No amounts are published, so no ratio is needed yet.
- **State purchase of the Ford Camaçari complex for BYD**: count it at full value (1.00) if the site was ceded free or below market. If BYD paid market value, count the price gap only. The terms are not found.
