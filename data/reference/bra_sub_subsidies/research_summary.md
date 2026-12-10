# Brazil states and municipalities: subsidy-value ledger summary

- **File:** `bra_sub_awards.csv`, 90 rows, with the briefed columns. All amounts are in full BRL, nominal. Every row's notes name the state.
- **How to rebuild:** run `python -I tools/build.py .` from this folder. It loads `tools/rows_*.py`.
  - `rows_rs.py` reads `dl/rs/rs_agg.tsv`, which `tools/rs_agg.py` builds from the RS open-data CSV (172 MB, kept in `dl/rs/`).
- **Overlap with the federal file:** none. Federal items (DGT tax expenditures, BNDES direct operations, REPETRO federal taxes, SUDENE/SUDAM, IPI automotive regimes, Lei do Bem) were left out on purpose.
- **Status counts:** awarded 80, binding 8 (state-bank loans), announced 2 (São Paulo ProVeículo Verde R$ 500m ceiling; Pernambuco H2V pilot R$ 20m).
- **Memo rows:** 20 rows have no amount. They record a benefit that exists but whose value is not published:
  - BYD Desenvolve ICMS (BA) and GWM ICMS suspension (SP);
  - Vale do Lítio (MG) and Stellantis Goiana ICMS (PE);
  - REPETRO ICMS in RJ, ES and SP;
  - IPVA for EVs in PE, MA, RN, PI, CE, RJ, MG, AL, TO, BA, PR (2023) and RS item 2.005;
  - BRDE Paraná 2024, an overlap row.
- **2026 items (listed separately, not in the totals):** 3 rows.
  - São Paulo hybrid IPVA exemption 2026: R$ 206m (state projection).
  - Distrito Federal EV/hybrid IPVA exemption 2026: R$ 352m (estimate).
  - Tocantins IPVA law: memo row.
  - Total R$ 558m.
- **Programme-year rows** use award_date YYYY-12-31, and their notes say so. Two rows cover several years: BRDE RS 2019-22 and Desenvolve SP LEV 2019-22.

## Face value counted, 2018-2025 (status awarded or binding)

| Block | Rows with amount | Face R$ m | Notes |
|---|---|---|---|
| **Biofuels** (RS biodiesel presumed credit) | 8 | 4,607.1 | Rises from 259.7 (2018) to 1,117.0 (2025) |
| **Clean energy, EV, H2, minerals (tax and other)** | 28 | 1,984.7 | RS Convênio 101/97 wind/solar equipment 1,675.5; RS Convênio 16/2015 DG 133.1; RS small hydro 5.7; RS grid transformers 5.4; BA Ford/BYD site 150.0 (upper estimate, verify); CE Pecém H2 hub area 15.0 |
| **State development-bank loans** (face) | 7 | 1,916.2 | BRDE 1,234.0; Desenvolve SP 365.7; BDMG 316.5. Subsidy at the proposed ratios is about R$ 82m (`bra_sub_ratios.md`) |
| **Non-EV automotive** (tagged "Vehicle assembly (general automotive)") | 8 | 1,499.4 | RS FOMENTAR/RS and FUNDOPEM/RS credits to CNAE 29 (GM Gravataí, inferred) |
| **Fossil** | 11 | 645.1 | RS refining presumed credit 557.6 (2020-23); RS REPETRO-SPED ICMS 87.5 |
| **EV purchase incentives (IPVA, municipal refund)** | 4 | 369.6 | SP hybrid IPVA 2025 163.0; DF 2025 estimate 201.6; SP city IPVA refund 2022 2.0 (1.667 paid) and 2023 budget 3.0 |
| **Total** | 66 | **11,022.1** | Tax and other about 9,106; loans 1,916 face |

**By state (face, 2018-2025):**

| State | R$ m |
|---|---|
| RS | 9,439.8 (incl. BRDE RS loans 868.5) |
| BRDE region (RS/SC/PR, unsplit) | 365.5 |
| SP | 533.7 (loans 365.7, IPVA 163.0, municipal 5.0) |
| MG | 316.5 (loans) |
| DF | 201.6 |
| BA | 150.0 |
| CE | 15.0 |

All other states are memo rows only.

**RS ICMS by year (R$ m), from the Receita Estadual RS open data by legal item:**

| Item | 2018 | 2019 | 2020 | 2021 | 2022 | 2023 | 2024 | 2025 |
|---|---|---|---|---|---|---|---|---|
| Biodiesel presumed credit | 259.7 | 263.4 | 412.1 | 577.1 | 481.3 | 593.5 | 903.1 | 1,117.0 |
| Conv. 101/97 wind/solar equipment (exemption + credit non-reversal) | 180.8 | 154.4 | 135.2 | 240.7 | 385.9 | 219.2 | 215.3 | 143.9 |
| Conv. 16/2015 distributed generation | 31.3 | 1.1 | 2.5 | 3.9 | 33.3 | 21.9 | 19.5 | 19.7 |
| Refining presumed credit (fossil) | – | – | 49.0 | 392.8 | 97.8 | 18.0 | – | – |
| REPETRO-SPED and E&P goods (fossil) | 0.1 | 0.1 | 0.1 | 0.2 | – | 68.3 | 12.7 | 6.1 |
| Auto (CNAE 29) FOMENTAR/FUNDOPEM | 372.4 | 316.0 | 174.2 | 75.3 | 239.1 | 223.5 | 60.3 | 38.6 |

The 2024-25 values are the latest release and may be revised.

## Gaps (largest first)

1. **Only Rio Grande do Sul has item-level ICMS data in the ledger.** No other state's energy or minerals ICMS lines were found in machine-readable form.
   - **SP:** publishes item-level tables (1.1-4.2) on the SEFAZ-SP "Benefícios Fiscais Concedidos" page, but the files load by script. Filling them in is the single biggest improvement; download them by hand.
   - **RJ:** the SEFAZ-RJ portal blocks this machine's IP. The ba.gov.br Seplan LDO annexes were unreachable, and sefaz.pa and set.rn timed out.
   - **MG:** publishes actual forgone revenue, but only by modality and region, not by sector or benefit.
   - **GO:** the IMB reports give only totals and sector shares.
   - **SC:** the LDO annex is item-level, but its PDF table layout is scrambled (biodiesel credits about R$ 80-130m/yr visible). Parsing it is worth doing.
   - **PE and BA:** SEFAZ pages list beneficiaries, not values.
   - The PR LDO annex download failed.
   - **So the large state lines are missing:**
     - REPETRO ICMS in RJ, ES and SP (likely billions a year in RJ);
     - Bahia Desenvolve and Proauto (Ford to 2021, then BYD) and the Camaçari petrochemicals;
     - PE Stellantis and RNEST/PetroquímicaSuape;
     - GO automotive and ethanol;
     - CE FDI (wind, Pecém steel);
     - Convênio 101/97 and 16/2015 in BA, CE, RN, PI and MG.
2. **Convênio 16/2015 (distributed generation):** RS's estimate (about R$ 20m/yr) looks low relative to its multi-GW DG fleet (verify the method). MG, SP and the other large DG states are not quantified.
3. **IPVA:** only the SP official estimate and DF fleet-based estimates are quantified.
   - DF method: fleet × assumed average value (R$ 180k in 2025, R$ 170k in 2026) × the 3.5% rate.
   - Paraná's 2022-23 exemption has only a 2024 counterfactual (about R$ 49m).
   - Other states are memo rows. Their law numbers and start years need verifying.
4. **Named packages without values:**
   - BYD ICMS (Desenvolve to 2032), plus the terms on which the Ford site passed to BYD;
   - GWM ICMS suspension, and actual ProVeículo Verde credit releases;
   - lithium TTS regimes in MG;
   - ICMS packages for wind and solar factories in CE, BA and PE, which were not found at all;
   - Suape and Pecém H2 ICMS packages (no binding project yet).
5. **State-bank lending** is partial:
   - BRDE 2019-24 for RS and the region only;
   - BDMG 2019 and 2024;
   - Desenvolve SP 2019-22 aggregate;
   - Badesul, AgeRio and Desenbahia have no volumes;
   - state interest-equalisation outlays (e.g. Paraná) were not found.
6. **Excluded on purpose:** general vehicle-sale ICMS base reductions and credit non-reversal in RS (consumer-side, about R$ 0.8-2.4bn over 2018-25), steel and fertiliser credits, constitutional immunities (interstate energy and exports), and RS IPVA item 2.005 (EVs bundled with farm machinery).

## Sources

- Receita Estadual RS, Desonerações Fiscais open data: https://receitadados.sefaz.rs.gov.br/Arquivos/Desoneracoes_RS_completa.csv. Methodology: Demonstrativo das Desonerações Fiscais 2023, https://receitadados.sefaz.rs.gov.br/media/annkkhrj/demonstrativo-das-desonera%C3%A7%C3%B5es-fiscais-2023.pdf
- SEF-MG, renúncias (checked, not usable by sector): https://www.fazenda.mg.gov.br/transparencia/renuncias/
- SEF-SC LDO 2024 renúncia annex (not parsed): https://sef.sc.gov.br/api-portal/Documento/Ver/6767
- IMB Goiás, Relatório de Renúncia Fiscal 2023/2024 (totals only)
- BRDE Relatório de Administração e Socioambiental 2024; RS government on BRDE 2023; Paraná AEN on BRDE 2024
- BDMG (Diário do Comércio, Agência Minas); Desenvolve SP LEV (semil.sp.gov.br)
- ALESP Lei 18.065/2024 (SP hybrid IPVA) and the state's R$ 163m / R$ 206m estimates (SBT News)
- Prefeitura de SP IPVA refund (Agência Brasil 2022; IstoÉ Dinheiro 2023)
- DF IPVA (Correio Braziliense; Correio da Manhã, Sep 2026 fleet); Paraná EV IPVA end (Gazeta do Povo)
- BYD/Ford Camaçari (Bahia Notícias, Forbes Brasil); GWM / ProVeículo Verde (ALESP Decreto 66.610/2022, iCarros)
- Pecém ZPE (O Povo, May 2024); Suape H2V pilot (Movimento Econômico, Dec 2023); Vale do Lítio (SEF-MG); Stellantis Goiana (Movimento Econômico); REPETRO ICMS (eixos, legisweb)
