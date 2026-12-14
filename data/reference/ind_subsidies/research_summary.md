# India (Union government) subsidy-value ledger: summary

File: `ind_awards.csv`, 332 rows, amounts in INR (rupees, not crore). It is built by
`scratchpad\indtools\build_ind.py` from Union Budget "Notes on Demands for Grants" xlsx files for budgets 2020-21 to 2026-27,
saved in `ind\src\b*\`. Those files give actuals for FY2018-19 to FY2024-25, RE for FY2025-26 and BE for FY2026-27. Award rows
come from SECI, MNRE, MHI, Coal and IEEFA sources.

Row status counts: awarded 184, conditional 69, announced 45, consumer_relief 25, binding 8, cancelled 1.
156 rows carry "verify" in their notes.

Conventions
- Programme-year rows: award_date is the FY end (FY2023-24 -> 2024-03-31), and max_amount equals disbursed_amount. FY2025-26 uses the
  Revised Estimate (not an actual). FY2026-27 BE rows are dated 2027-03-31 with status announced, listed separately and not counted.
- MNRE lines from FY2022-23 use the "Programme Component" figure and exclude parking transfers to the Sovereign Green Fund.
- PLI/SIGHT/ACC award rows hold allocated ceilings (status conditional) with disbursed 0 where nothing has been paid.
  Count them at amount paid. Ceilings flagged ESTIMATE are pro-rata or rate-based.
- Scheme outlays (PM Surya Ghar 75,021, KUSUM 34,422, NGHM 19,744, PM E-DRIVE 10,900, ACC PLI 18,100, PLI Auto 25,938,
  offshore wind VGF 7,453, BESS VGF 3,760 + 5,400, NCMM 16,300, recycling 1,500, coal gasification 8,500, Nuclear Energy
  Mission 20,000 crore) are announced memo rows and are excluded.

## Totals by block (Rs crore, face value, counted statuses, FY2018-19..FY2025-26)

| block | rows | FY18-19 | FY19-20 | FY20-21 | FY21-22 | FY22-23 | FY23-24 | FY24-25 | FY25-26 (RE) | total | ceilings (cond./binding) | FY26-27 BE |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| RD&D | 19 | 1,641 | 1,762 | 1,242 | 1,864 | 1,779 | 1,553 | 1,320 | 1,320 | 12,482 | 0 | 2,457 |
| Manufacturing/production incentives (PLI, SIGHT) | 80 | 0 | 0 | 0 | 0 | 6 | 3 | 692 | 1,633 | 2,334 | 43,197 | 0 |
| Demand-side purchase incentives (FAME, PM E-DRIVE, PM Surya Ghar, KUSUM) | 28 | 145 | 500 | 318 | 1,206 | 3,204 | 4,922 | 12,489 | 24,481 | 47,265 | 0 | 28,500 |
| Deployment grants and production payments (solar/wind GBI/SHP/bio/NGHM/DAE projects) | 72 | 3,723 | 3,235 | 2,456 | 3,506 | 5,581 | 6,120 | 4,786 | 3,549 | 32,956 | 0 | 7,641 |
| Enabling infrastructure / storage (GEC, NE transmission, NEF interest subsidy, BESS VGF, hydro support) | 38 | 500 | 929 | 678 | 2,753 | 1,957 | 2,097 | 1,939 | 1,969 | 12,821 | 0 | 1,918 |
| Public equity, face (NPCIL, BHAVINI, IREDA, SECI) | 17 | 4,695 | 3,000 | 2,670 | 10,827 | 6,551 | 8,554 | 8,361 | 8,242 | 52,900 | 200 (KABIL) | 5,500 |
| Fossil producer support (coal exploration/R&D/gasification, SPR, BCPL feedstock) | 53 | 1,155 | 798 | 4,582 | 1,816 | 655 | 1,201 | 1,202 | 2,510 | 13,919 | 7,150 | 4,792 |
| **Counted grant-type total (excl. equity, consumer relief)** | | 7,164 | 7,224 | 9,277 | 11,145 | 13,182 | 15,895 | 22,428 | 35,463 | **121,777** | | |
| Consumer relief (LPG, kerosene, OMC LPG grants, fertiliser), not counted | 25 | 95,387 | 119,673 | 164,703 | 156,104 | 280,056 | 200,004 | 196,964 | 213,951 | 1,426,843 | | 199,239 |

Equity at the proposed ratios in ind_ratios.md (NPCIL 20%, BHAVINI 100%, IREDA 5%, SECI 25%) adds about Rs 11,100 crore.
Most of the growth after FY2023-24 comes from PM Surya Ghar (7,818 crore FY24-25, 17,000 RE FY25-26) and PM-KUSUM. FY2025-26 is
an RE: PIB reported only Rs 13,464.6 crore of PM Surya Ghar CFA released cumulatively by 6 Dec 2025, so the FY25-26 RE of 17,000
may overstate the outturn (verify).

## Key findings
- PLI solar: Tranche I 3 awardees (Rs 4,455 crore, 8,737 MW) and Tranche II 11 awardees (Rs 13,937.6 crore, 39,600 MW). A
  Parliament reply (PTI) said zero was disbursed as of 28 Feb 2026.
- ACC PLI: Ola 20 GWh, Reliance 5 + 10 GWh, Rajesh Exports 5 GWh, with 10 GWh unallocated after Hyundai withdrew. Zero incentives
  paid by Oct 2025 (IEEFA). Penalties accrued to 31 Oct 2025: Ola Rs 38 crore, Reliance and Rajesh Rs 15.2 crore each. Budget line spending is admin only.
- PLI Auto: about Rs 322 crore paid in FY24-25 for PY2023-24. For PY2024-25, Rs 1,999.94 crore went to Bajaj 625.65, Tata 403.18, Ola 366.78, TVS 320.51 and M&M 283.82 (all EV), paid in FY25-26.
- SIGHT: electrolyser T-I 1,500 MW (8 awardees) and T-II 1,500 MW (11), each about Rs 2,220 crore ceiling. Green H2 Mode 1 T-I 412,000 t (10)
  and T-II 450,000 t (9, Rs 2,239 crore). Green ammonia Mode 2A 724,000 t (13 auctions; ACME 370,000 t). Nothing paid; NGHM programme
  spend was only Rs 46 crore in FY24-25.
- FAME: FAME-I FY18-19 Rs 145 crore; FAME-II FY19-20..FY25-26 Rs 10,237 crore cash. EMPS 2024 has no separate outturn (memo row).
- Coal gasification: 7 binding awards (Cat I 3 x 1,350, Cat II 3 x 1,000, Cat III 100) worth Rs 7,150 crore in ceilings; FY25-26 RE cash 285.

## Gaps
- Tax expenditures are not extracted: the Receipt Budget "Statement of Revenue Impact of Tax Incentives" (80-IA power, customs
  exemptions on solar/battery inputs, the concessional 15% rate for new manufacturing under 115BAB). The customs revenue foregone by commodity is not split.
- DST/CSIR/DSIR energy R&D is not separable in the budget heads, and ANRF/RDI is general. Only MNRE, Coal and DAE R&D lines are included.
- BHAVINI FY19-20..FY22-23, FAME/NEF FY2018-19 lines (2020-21 MHI/MoP demand files not located), small-hydro/bio splits.
- Per-company SIGHT bid incentives and ACC PLI bid subsidies are not public, so ceilings are estimates.
- RDSS / distribution reform, Saubhagya/DDUGJY electrification, ethanol interest subvention (DFPD) and CBG schemes are not included (scope call).
- EXIM IDEAS interest equalisation, PSDF-funded payments, and states' own schemes are not counted (states are out of scope by brief).
- Offshore wind VGF and the 2025 BESS tranche have no awards or payments yet; they appear as announced rows only.

## Sources
- Union Budget Notes on Demands for Grants (indiabudget.gov.in, doc/eb/sbe{3,6,9,48,69,71,76,79}.xlsx and archives budget2020-21..2025-26).
- SECI PLI Tranche II allocation: https://www.seci.co.in/Upload/New/638155988723467696.pdf ; SECI NGHM/SIGHT awards: https://www.seci.co.in/nghm
- MNRE Tranche I list: https://cdnbbsr.s3waas.gov.in/s3716e1b8c6cd17b771da77391355749f3/uploads/2023/08/2023080887.pdf
- IEEFA ACC PLI assessment (Jan 2026); PIB "India's Solar Momentum" (6 Dec 2025); MHI FAME-I parliamentary answer; Coal PIB 2079799 and 2099549;
  KNN/Business Standard on PLI-Auto payouts; pv magazine India on BESS VGF 2025; Deccan Herald / Ministry of Mines on KABIL-CAMYEN.
