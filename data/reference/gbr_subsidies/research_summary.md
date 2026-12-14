# United Kingdom subsidy-value ledger: summary

- **File:** `gbr_awards.csv` has 218 rows and 17 columns. It is built by `tools/build_gbr.py` (run `python -I tools/build_gbr.py gbr_awards.csv`).
- **Scope:** UK Government only, energy and critical minerals, 2018-2025. 2026 items are listed separately (26 rows).
- **Units:** amounts are in **full GBP**, not millions.
- **Status counts:**

  | Status | Rows |
  |---|---|
  | awarded | 171 |
  | binding | 20 |
  | consumer_levy | 14 |
  | announced | 6 |
  | devolved | 3 |
  | cancelled | 2 |
  | conditional | 2 |

  `devolved` is an extra status, like France's `eu_level`. It marks Scottish rows that are recorded but not counted.
- **Rows without an amount:** 15. These are EPL allowances, RO/FiT/CM/ECO memo rows, the SZC FID equity, the SMR contract, Agratas 2023 and HAR2.
- **Foreign assets:** 5 rows, all UKEF (EUR deals converted to GBP at annual-average rates, derived).

## Counting rules
- **What counts:** status awarded or binding, with an award year from 2018 to 2025.
- **Production-contingent contracts** (HAR1 HPBM, CCUS T&S, ICC, waste ICC) count at `disbursed_amount`, which is 0 to date.
- **RHI** counts at its in-year payments.
- **R&D:** the block is the IEA RD&D UK total for each year. Programme R&D rows flagged `rd_overlap` (GBP 2.07bn, e.g. Faraday, NZIP, RR SMR GBP 210M, FOW demo) sit inside it and are not added.
- **Rows marked "do not add"** are already inside an aggregate row and are not added either.
- **Dates:** rows dated "FY" use the financial-year midpoint (1 Oct). Year aggregates from the UK Subsidy Database carry "(year aggregate)" in `award_date`.

## Face value counted, 2018-2025 (GBP m)

| Block | Rows | Face GBP m | Subsidy estimate GBP m* |
|---|---|---|---|
| Nuclear (SZC pre-FID funding 6,490; NWF SZC loan 36,600; Wylfa/Oldbury 160; FNEF 64; Nuclear Fuel Fund 35; Cavendish 3) | 14 | 43,352 | 102 |
| Demand side (RHI 5,704; PSDS 2,875; Warm Homes allocations 1,790; LAD/HUG 1,480; SHDF 1,019; heat networks 948; PiCG 2018-21 805; BUS 560; GHG vouchers 314; LEVI 242; ORCS 84; RCF pilot 70; ECG 2025 38) | 45 | 15,928 | 15,862 |
| R&D, IEA RD&D UK totals 2018-25 | 8 | 9,185 | 9,185 |
| UKEF clean growth (2020 2,400; 2021 3,600; FY24-25 2,300; Changhua 125), **foreign** | 4 | 8,425 | 0 |
| NWF / UKIB finance (retrofit guarantees 1,300; SSEN guarantee 800; ScottishPower 600; Fidra 200; CIIF 200; Highview 165; NeuConnect 150; South Bank Quay 107; Orkney 62; Haventus 50; Cornish Lithium 55; Cornish Metals 29; Invinity 12) | 14 | 3,730 | 0 |
| Industrial decarbonisation & CCUS (CCUS development 630; IDC 210; IETF 202; Advanced Fuels Fund 192; Rough 3; CCUS revenue contracts paid 0) | 11 | 1,236 | 1,236 |
| Batteries & automotive (AESC 148.5 + 150; Nissan 101; Vauxhall 35.8; Ford 30.9; Astemo 22.2; JATCO 12.2; JM 12.1; LeMond 7.5; Dana 3.1; NWF + UKEF AESC guarantees 544) | 12 | 1,067 | 523 |
| Steel (Tata Port Talbot EAF 500; British Steel 2025 operating support 377; British Steel eRGF 2022 120) | 3 | 997 | 997 |
| Great British Energy (solar on schools/NHS 255; devolved community 21.5; MSAs 16; community 5; Pentland 5.8) | 5 | 303 | 298 |
| Hydrogen (NZHF strand 1 24.8, strand 2 13.4, strand 3 HAR1 capex 83; HPBM paid 0) | 22 | 121 | 121 |
| Offshore wind & ports (FLOWMIS Cromarty 55.7; OWMIS SeAH 17, JDR 14, Smulders 7; OCSS 13.3) | 5 | 107 | 107 |
| Critical minerals (Pensana ATF 4.0; NWF minerals are in the NWF block) | 1 | 4 | 4 |
| Fossil tax reliefs (EPL IA/DIA, ring-fence allowances: no published cost) | 3 | 0 | 0 |
| **Total** | | **84,456** | **28,435** |

\* **Subsidy estimate:** grants, tax and production payments at 100%. HNIP loans at 15%. NWF, UKEF and GBE finance and SZC equity at 0%. See `gbr_ratios.md`.

**Totals excluding R&D:** face GBP 75.3bn, of which GBP 36.6bn is the SZC NWF loan. Subsidy estimate **GBP 19.2bn** ex-R&D.

**By instrument (face):**

| Instrument | GBP m |
|---|---|
| Loan | 37,648 |
| Grant | 22,342 (incl. IEA R&D 9,185) |
| Guarantee | 11,069 |
| Equity | 6,991 |
| Production payments (RHI) | 5,704 |
| Other | 702 |
| Tax credit | 0 |

**Subsidy estimate by year (GBP m):**

| 2018 | 2019 | 2020 | 2021 | 2022 | 2023 | 2024 | 2025 |
|---|---|---|---|---|---|---|---|
| 1,640 | 2,026 | 2,655 | 3,853 | 3,401 | 6,318 | 3,564 | 4,978 |

The 2023 spike is a dating effect: multi-year allocations (PSDS phase 3 1,800; SHDF 2.1 778; HUG2 630) are booked when awarded.

## Not counted
- **Production contracts signed but unpaid** (status binding, counted at paid = 0):
  - HAR1 HPBM, 10 contracts, max GBP 2.104bn. Exchequer-funded pending a hydrogen levy (verify).
  - CCUS T&S RIM: NEP GBP 7bn and Liverpool Bay GBP 6bn.
  - ICC Padeswood GBP 2.452bn and Waste ICC Protos GBP 1.113bn, both Exchequer.
  - Track-1 envelope "up to GBP 21.7bn over 25 years" (Oct 2024) is recorded as announced.
- **Consumer levy (GBP 90.0bn where an amount is known):**
  - CfD AR4 14.5bn, AR5 4.9bn, AR6 17.8bn (lifetime subsidy estimates from the database).
  - NZT Power DPA 10.05bn.
  - Drax bridging CfD 1.8bn.
  - SZC RAB levy (0.3bn in 2025-26).
  - AR7 40.7bn (2026).
  - RO, FiT, Capacity Market (~GBP 3.8bn/yr), Green Gas Levy (~0.2bn/yr), ECO and the EII/Supercharger exemptions are recorded without amounts.
- **Announced (GBP 22.7bn):** Track-1 envelope, GIGA GBP 960M, Critical Minerals Strategy GBP 50M (Nov 2025). Also without amounts: Agratas 2023, SMR selection (Jun 2025) and HAR2 shortlist.
- **Conditional (GBP 271M):** BMW Oxford ~GBP 75M (paused 2025); Urenco HALEU GBP 196M ("subject to final approvals").
- **Cancelled (GBP 600M):** Britishvolt ATF offer ~GBP 100M; British Steel/Jingye GBP 500M offer.
- **Devolved (GBP 32M, not counted):** Scottish IETF, XLCC (Scottish Enterprise), Scottish hydrogen innovation.

## 2026 items (26 rows; face GBP 4.03bn counted-type)
- **Batteries and automotive:** Agratas DRIVE35 GBP 380M (13 Mar 2026; leverages ~GBP 5bn). Vishay Newport GBP 21.2M. DRIVE35 scale-up GBP 22M. DRIVE35 innovation GBP 65.8M and Battery Innovation GBP 15.1M (rd_overlap).
- **Demand:** ECG GBP 208M and ZEV van grant GBP 68.5M, both database lower bounds. PSDS phase 4 GBP 816.6M (date verify). GHNF GBP 155M.
- **Hydrogen:** ITM Power DESNZ grant GBP 46.5M and GBE equity GBP 40M.
- **Offshore wind and solar:** FLOWMIS ABP Port Talbot GBP 64.2M. Vestas eRGF GBP 20M. GBE Naked Energy GBP 7.5M.
- **CCUS:** Viking/Acorn development grants GBP 77.6M.
- **Nuclear:** SMR technology partner contract, value not published (SR2025 ~GBP 2.6bn). NWF Rolls-Royce SMR up to GBP 599M.
- **NWF:** Norfolk Vanguard GBP 1bn, Gridserve GBP 75M, Hemerdon GBP 71M, Nexeon GBP 52.6M, Cornish Metals loan GBP 35M, Invinity GBP 25M.
- **Steel:** British Steel Jan-Jun 2026 ~GBP 238M (derived).
- **Other:** Advanced Fuels Fund GBP 9.1M. CfD AR7 GBP 40.7bn (consumer levy).

## Excluded consumer energy-price relief (totals only; not in the CSV)
From the OBR Forecast Evaluation Report (Oct 2023), 2022-23:

| Scheme | GBP bn |
|---|---|
| Energy Price Guarantee | 23.0 (initially 24.8) |
| Energy Bills Support Scheme (GBP 400 discount) | 12.0 |
| Energy Bill Relief Scheme (non-domestic) | 6.7 (initially 18.4) |
| Fuel duty 5p cut | 2.4/yr, as costed Mar 2022 |

- The fuel duty cut was maintained to 2025-26, so the cumulative cost is roughly GBP 10bn+ (verify).
- The 2023-24 net cost of energy support was GBP 11.3bn, covering the EPG tail and the Energy Bills Discount Scheme.
- Cost-of-living payments (GBP 9.2bn) are not energy-specific.
- Energy-intensive industries compensation and exemptions are treated as levy or price relief and are not counted.

## Gaps
- **EPL Investment Allowance and Decarbonisation Investment Allowance:** no HMT/HMRC cost is published. A derived range of ~GBP 0.4-0.7bn/yr (2022-24) is given in the notes and not counted. Ring-fence field allowances are also not costed.
- **RHI** FY2024-25 and FY2025-26: not published (~GBP 1.1bn/yr expected).
- **Plug-in Car Grant:** 2022 (Jan-Jun) payments and the van, taxi and motorcycle grants are missing. The FY2018-19 alignment needs checking. ECG 2025 is a lower bound, because only awards above the database threshold are listed.
- **Allocations, not outturn:** LAD, HUG, SHDF, Warm Homes and PSDS phase 3 are recorded at allocation values, and HUG2 underspent.
- **UKEF** clean growth totals for FY2022-23, FY2023-24 and FY2025-26 were not found. The domestic/foreign split is not published.
- **NWF:** per-deal amounts are missing for Pentland (NWF share), Eelpower, Pacific Green, Peak Cluster, ZeroAvia, Geopura, Port of Tyne, ABP ports and the further ScottishPower loans. NWF impact-report sector totals at 2026 were: power grid 2.17bn, retrofit 1.9bn, storage 963M, SMR 599M, green transport 569M, battery supply chain 524M, ports 422M, solar 410M, critical minerals 190M, EV charging 190M, offshore wind 87M, hydrogen 78M, CCUS 29M.
- **Not compiled:** SZC HMG equity at FID (new money net of pre-FID funding) and the SR2025 ~GBP 14.2bn allocation (verify).
- **Missing from the database:** 2021 OWMIS port awards, Workplace Charging Scheme and EV Homecharge spend, workforce/skills programmes (Clean Energy Jobs Plan 2025), and GBN's SMR competition running costs.
- **Pre-2021 awards:** the database starts in 2021, so earlier ATF/OWMIS awards rely on press sources.
- **Verify flags:** Britishvolt and BMW amounts, South Bank Quay GBP 107M, CIIF GBP 200M, Haventus and Invinity dates, and the Wylfa/Oldbury GBP 160M purchase. These are marked "verify" in notes.

## Sources
- **UK Subsidy Database:** public search API. I exported all 2,594 standalone awards and ran scheme- and beneficiary-name queries one at a time (`dl/` in this folder). Entry page: https://www.gov.uk/guidance/view-subsidies-awarded-by-uk-government
- **Agencies and reports:**
  - NWF annual reports 2024-25 and 2025-26 and impact reports 2025 and 2026.
  - GBE ARA 2025-26.
  - Sizewell C summary business case and FID VfM assessment.
  - NAO: CCUS (2024), chargepoints (2024), Green Homes Grant (2021), British Steel (2026).
  - DESNZ IETF benefits report (2026).
  - Ofgem BUS annual reports.
  - DESNZ RHI budget-cap publication (Mar 2024).
  - UKEF releases and ARAs.
  - OBR environmental levies box (Nov 2025) and FER energy-support box (Oct 2023).
  - CMA SAU reports (Agratas, ECG, Sizewell C).
  - APC DRIVE35 releases.
  - Vision 2035 Critical Minerals Strategy.
- **IEA RD&D:** OSI `data/processed/subsidy_comparison/iea_rdd_lcu.csv`, GBR "TOTAL" in GBP.
- **Builder and intermediates:** `tools/build_gbr.py`, `tools/sd_query.py`, `tools/sd_agg.py`.
