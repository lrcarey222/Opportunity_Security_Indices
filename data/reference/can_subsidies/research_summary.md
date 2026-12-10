# Canada federal subsidy-value ledger: summary (built 2026-11-30)

**Scope.** Federal government only. Provincial support (Ontario, Quebec, BC, Alberta) is excluded and is mentioned only in notes. Coverage follows the NEIS policy framework:
- RD&D, demonstration, capital grants and contributions;
- investment tax credits, production incentives, carbon contracts;
- concessional loans, guarantees and public equity;
- enabling infrastructure;
- demand-side purchase and retrofit incentives;
- fossil producer support, kept as its own block.

Consumer energy-price relief (fuel-charge rebates, heating rebates) is excluded.

**Period.** Awards dated 2018-2025 are in scope. 2026 items are in the same file, tagged `2026 item` in `notes`. Programme-year rows from the Public Accounts are dated at the fiscal-year start (YYYY-04-01; Canada FY is Apr-Mar). FY2025-26 is counted in 2025, although it includes Jan-Mar 2026.

**Rules (MIT CEEPR RC-2026-10)**
- Grants and tax benefits count at full value.
- Loans, guarantees and equity count at their below-market element (`can_ratios.md`).
- Production-contingent contracts count at amounts paid.
- `announced`, `conditional` and `cancelled` rows are excluded from totals.

## Files

- `can_awards.csv`: **463 rows**. It is UTF-8 with BOM and has the same 17 columns as the Japan and Korea files. Amounts are in full CAD. Each `notes` field starts with a block tag such as `[A ISED SIF]`.
- `can_ratios.md`: subsidy-ratio evidence.
- `can_summary.md`: this file.
- Build scripts (re-runnable) in `scratchpad/can_tools/`: `build_can.py` and `totals_can.py`. Raw pulls are in `can/dl/`: G&C registry extracts, Public Accounts transfer payments FY2018-19 to FY2025-26, tax expenditure xlsx (2024/25/26 editions), CIB and CGF reports, OECD FFS Canada.

**Rows by period:** 2018-25: 391; 2026: 67; undated: 5.

**Rows by status:** awarded 330, binding 96, announced 28, conditional 4, cancelled 5.

**Rows by instrument:** grant 237, tax_credit 90, loan 80, equity 16, conditionally_repayable 15, repayable_contribution 14, production_payment 10, guarantee 1.

## Totals by block

Counted rows only (`awarded`/`binding`), C$ million. Face = max_amount, except production contracts, which are taken at paid. The indicative subsidy column applies the `can_ratios.md` ratios.

| Block | Rows (2018-25) | Face 2018-25 | Indicative subsidy 2018-25 | Disbursed recorded | 2026 face |
|---|---|---|---|---|---|
| A ISED SIF / Net Zero Accelerator / EV battery production incentives | 38 | 5,413 | 3,736 | 2,970 (PA) | 560 (A3, 9 rows) |
| A2 SIF Steel and Aluminum Program 2018-19 (scope marginal) | 10 | 259 | 137 | n/a | - |
| B Tax expenditures (Finance Canada) | 54 | 7,079 | 7,079 | = face | 8,920 (2026-27 projections; excluded) |
| C Canada Infrastructure Bank (clean power, ZEB, retrofits, charging, SMR) | 66 | 10,194 | 2,217 | n/a | 502 |
| D Canada Growth Fund | 11 | 1,003 | 0 | 410 | 409 |
| E NRCan programmes (G&C registry, award basis) | 130 | 4,875 | 4,875 | n/a | 729 |
| E2 SDTC transfers (R&D/demo) | 7 | 837 | 837 | 837 | - |
| F INFC Zero Emission Transit Fund | 8 | 1,107 | 1,107 | n/a | - |
| G Demand side (iZEV, home retrofits, LCEF, Greener Homes Loan) | 26 | 10,097 | 7,962 | 7,197 | - |
| I BDC Climate Tech Fund (programme level) | 2 | 600 | 0 | n/a | - |
| **Subtotal excluding fossil** | | **41,462** | **27,949** | | |
| H Fossil producer support (TMX, LNG, orphan wells, ERF, oil and gas tax) | 29 | 46,404 | 10,614 | 23,892 | 4 |
| **Total** | 381 | **87,866** | **38,563** | | 2,200 counted |

Counted non-fossil face by award year (C$m):

| Year | Face |
|---|---|
| 2018 | 1,070 |
| 2019 | 1,303 |
| 2020 | 1,538 |
| 2021 | 3,984 |
| 2022 | 9,619 |
| 2023 | 8,550 |
| 2024 | 7,830 |
| 2025 | 7,570 |

### Block details (face, 2018-25, C$m)

**A ISED SIF (largest rows):**
- NextStar 500 (paid 491);
- PowerCo capex 700 (paid 27);
- FCA/Stellantis 529 (paid 222);
- Dofasco 450 repayable (paid 17);
- Dow Path2Zero 400;
- Air Products 300;
- Ford 295;
- GM 259;
- RTFT 222;
- Algoma 200;
- Linamar 169;
- Ultium CAM 148;
- Honda 132;
- CRIN 110;
- BHP 100.

Production incentives:
- NextStar: ceiling C$14.556bn, paid C$97.3m (FY2024-25 40.6m + FY2025-26 56.6m). The payee is "name withheld" in the Public Accounts and is attributed to NextStar (**verify**).
- PowerCo: ceiling C$13.15bn, paid 0.

**B Tax (2018-2025):**
- flow-through share deductions 1,855;
- CT ITC 1,845;
- CE ITC 1,170;
- CMETC 540;
- METC 540;
- CTM ITC 500;
- legacy CMEDTC 223;
- CCUS ITC 220;
- ZEV CCA 100;
- zero-emission manufacturer rate cut 86;
- Clean Hydrogen ITC "S" (< C$0.5m).

Three lines have no value:
- 43.1/43.2 accelerated CCA ("n.a.");
- EV Supply Chain ITC (no estimate yet);
- the confidential ("X") fossil lines (Atlantic ITC for oil/gas, LNG CCA).

The 2026 edition revised early ITC estimates sharply down from the 2025 edition:
- CT ITC 2023: 350 vs 795;
- CTM ITC 2024: 200 vs 805.

2024-2025 values are projections.

**C CIB (face by technology):**
- building retrofits 1,787;
- ZEB 1,229 plus 445 school buses;
- wind 1,097;
- Darlington SMR early works 970;
- district energy 910;
- transmission 708;
- Irving pulp-mill modernisation 660;
- storage 656 (Oneida 518, NS 138);
- EV charging 639 (FLO 235, Parkland 210, JOLT 194);
- hydro 417 (Mactaquac 218 is dated 2026);
- Varennes carbon recycling 277;
- solar 216;
- Algoma 220 (undrawn).

Dates are CIB "originated in" years, with financial-close dates still to **verify**.

**D CGF:**
- Hydrostor 235;
- Entropy 200 debenture, plus a CCO with notional max 212 and paid 0;
- Foran 156;
- Eavor 138;
- NMG ~112;
- dcbel 57;
- Longbow 50;
- Cascadia 31;
- RTIT 25;
- CP CfD with notional max 19 and paid 0.

Darlington SMR equity (up to C$2bn, conditional) is excluded.

**E NRCan (award basis, incl. 2026):**
- SREPs 1,627;
- Energy Innovation Program 661;
- Clean Fuels Fund 498;
- CERRC 382;
- CMIF / First and Last Mile 362;
- energy-efficiency contributions 328;
- Biofuels Production Incentive 323 (all 2026, production_payment, paid 0);
- ZEVIP 278 plus 117 earlier EV infrastructure plus 264 legacy clean fuels/transport;
- Electricity Predevelopment 223;
- ERPP 156;
- Clean Growth 138;
- GIFMP 134;
- CM Innovation & Global Partnerships 133;
- CM RD&D 115;
- Smart Grid 87;
- Green Freight 65;
- Enabling SMR 29.

The Emissions Reduction Fund (203) is in H.

**G Demand side:**
- Greener Homes Loan 2,900 committed (loan; 26.4% → ~766 subsidy);
- iZEV 2,892 (FY2019-20 to FY2025-26; peak 1,185 in FY2024-25; paused 2025-01-13);
- LCEF 1,889;
- home-retrofit contributions 1,369 (Greener Homes delivery partners, OHPA via provinces, CGHAP);
- home-retrofit grants 1,046 (Greener Homes Grant + OHPA).

iMHZEV (C$547.5m envelope) is listed but excluded, because its outturn is not separated in the Public Accounts.

**H Fossil:**
- TMX guarantee 20,500 (ceiling);
- TMX Canada Account refinancing 18,700;
- TMX purchase 4,400;
- Site Rehabilitation Program grants 1,520 + AOWA loan 200;
- LNG Canada SIF 220 (paid 220);
- Cedar LNG SIF 200, partially repayable (paid 112);
- NL offshore worker support 320;
- Emissions Reduction Fund 203;
- oil/gas/coal flow-through deductions 95;
- TMX accommodation measures 45.

CKPC (C$49m) was terminated with nothing paid.

The OECD FFS inventory for Canada lists only 7 federal measures: oil/gas flow-through deductions C$77m 2018-24, Indigenous oil and gas participation C$12m, Syncrude remission, earned depletion and others. It omits TMX, Site Rehab, ERF and the LNG SIF awards, so this ledger is much broader.

### Excluded from totals

| Item | Status | C$ |
|---|---|---|
| Northvolt Six SIF capex | cancelled, 0 paid | 1.34bn |
| Northvolt Six production incentive (federal two-thirds of 4.6bn) | cancelled | 3.07bn |
| Umicore Loyalist | cancelled, 57.6m paid FY2023-25 | 551m |
| E-One Moli | terminated 2025, 1.1m paid | 204m |
| Honda EV supply chain (via ITCs) | announced, postponed 2025-05-13 | 2.5bn |
| EcoPro CAM Becancour (SIF half of 644m) | conditional, no agreement or payment found | 322m |
| Nemaska Lithium, Nouveau Monde Graphite | conditional (SIF project numbers referenced, values undisclosed) | - |
| CGF Darlington SMR equity | conditional | 2bn |
| iMHZEV envelope | announced | 548m |
| Honda Alliston 2026 retooling | announced | 313m |
| CKPC | cancelled | 49m |
| 2026-27 tax-expenditure projections | announced | 8.9bn |

If you follow CEEPR and count cancelled awards at award, Umicore and Moli add C$755m to the battery block. If you count them at amounts paid, they add C$58.7m.

## CEEPR cross-check

CEEPR reports US$2.6bn of Canadian manufacturing subsidies for batteries, EVs, rare earths and wind over 2018-2025. Grants are 87% of that, and production contracts paid about US$30m through 2025. Awards concentrate in 2022-23, about US$1.8bn.

The awards below most likely make up that figure (C$, valued at CEEPR ratios):

| Award | Date | Face | CEEPR value | Note |
|---|---|---|---|---|
| PowerCo capex (non-repayable) | 2023 | 700 | 700 | battery |
| NextStar capex (non-repayable) | 2022 | 500 | 500 | battery |
| Umicore pCAM/CAM (non-repayable) | 2022 | 551 | 551 | battery; CEEPR likely counts at award (**verify**) |
| E-One Moli (type O) | 2022 | 204 | 204 | battery; same caveat |
| Ultium CAM (GM-POSCO) | 2022 | 148 | 148 | battery |
| FCA/Stellantis Windsor-Brampton | 2022 | 529 | 529 | EV |
| Ford Oakville (non-repayable) | 2020 | 295 | 295 | EV (later repurposed) |
| Honda Alliston retool | 2022 | 132 | 132 | EV/hybrid (may be excluded) |
| GM Oshawa/CAMI (partially repayable) | 2022 | 259 | 130 | EV, 50% |
| Lion Electric (partially repayable) | 2021 | 50 | 25 | battery packs |
| Nova Bus (Volvo) | 2018 | 15 | 15 | electric buses |
| LM Wind Power blades | 2021 | 25 | 13 | wind, 50% |
| RTFT critical minerals (partially repayable) | 2021/23 | 222 | 111 | probably the "rare earths" item (scandium) |
| NextStar production incentive paid | 2024-25 | - | ~41-80 | CEEPR ~US$30m ≈ C$41m (FY2024-25 class total 40.6m) |
| **Total** | | | **~3.39bn CAD** | ≈ **US$2.5bn** at ~0.74 USD/CAD (2024 USD adjustment brings it near 2.6bn) |

On this reconstruction:
- **Grant share:** non-repayable C$3.07bn / 3.39bn ≈ 91%, against CEEPR's 87%. The gap is probably the CTM ITC battery share (C$500m CTM ITC 2024-25, all sectors) or a different split of partial repayments.
- **Rare earths:** CEEPR's US$54m is ≈ C$73m. RTFT at 50% is C$111m, so CEEPR probably applies a smaller grant share or counts only the scandium part. Other candidates: CIB C$55m Torngat Metals Sept-Iles infrastructure (2025, ~C$12m subsidy at 22.6%), NRCan CM RD&D Saskatchewan Research Council Dy/Tb separation C$5m, and CGF Cyclic Materials (equity, 0). **Verify.**
- **2022-23 concentration:** NextStar, Umicore, Moli, Ultium, FCA, GM, Honda (2022) and PowerCo (2023) give about C$3.0bn face, or about US$1.8-2.2bn after ratios. This is consistent with CEEPR's US$1.8bn.

## Public Accounts cross-check

These are actual payments, FY2018-19 to FY2025-26, against registry awards (C$m):

| Programme | PA payments | Registry awards (incl. 2026) |
|---|---|---|
| SIF (all sectors) | 7,097 | n/a |
| EV battery manufacturers | 97 | - |
| SREPs | 1,191 | 1,627 |
| Clean Fuels Fund | 376 | 498 |
| ZEVIP | 443 | 278 |
| EV/alt-fuel infrastructure (legacy) | 83 | 117 |
| Energy Innovation Program | ~462 | 661 |
| CERRC | ~350 | 382 |
| Electricity Predevelopment | 217 | 223 |
| CMIF | 51 | 362 |
| Emissions Reduction Fund | 204 | 203 |
| iZEV | 2,892 | - |
| Home retrofits (grants + contributions) | 2,415 | - |
| LCEF | 1,889 | - |
| SDTC | 837 | - |

The registry undercounts ZEVIP. The CMIF/FLMF awards are mostly undisbursed.

## Gaps and caveats

1. **Registry coverage.** Several flagship SIF deals have no disclosed agreement: Northvolt, EcoPro, Nemaska, NMG. The ZETF registry also omits TTC and Brampton (**verify**).
2. **Repayability not stated.** FCA C$529m, Ultium C$148m, Moli, LNG Canada, General Fusion, Carbon Engineering, Siemens and Heidelberg are treated as grants (an upper bound).
3. **Partially repayable splits** are not published (GM, RTFT, Air Products, Lion, LM Wind, Hitachi). 50% is applied.
4. **ISED 15.5% URC ratio** is taken from CEEPR and not re-derived. The Public Accounts Section 9 tables were unreachable (TLS).
5. **CIB dates** are origination years, and the CIB amounts are commitments, not drawn amounts. The concessionality ratio is derived from terms. The CIB books concessionary cost only above 25%.
6. **CGF.** Amounts for Exiro, Teck, Kanin and NMG's instrument split were not captured. These are 2026 rows apart from NMG.
7. **EDC/BDC** have no deal-level data. EDC financing of assets abroad (which would be foreign_asset=TRUE) is not quantified. All rows in this file are Canadian assets (foreign_asset=FALSE). Foreign-owned recipients are noted in `notes`.
8. **Trans Mountain.**
   - The 2019-2022 Canada Account construction loans are not quantified (about C$12-13bn, **verify**).
   - The equity/loan split of the 2024-25 C$18.7bn is disputed (reported as C$14.7bn equity / C$3.3bn debt).
   - No impairment was found in the 2024-25 Annual Financial Report.
9. **Tax expenditures** are Finance Canada estimates or projections. Several fossil lines are confidential ("X"). Accelerated CCA 43.1/43.2 is not estimated.
10. **Scope-marginal rows** are kept but flagged in notes: SIF Steel & Aluminum Program 2018-19, Honda 2022 hybrid retool, Linamar, Michelin, P&W hybrid-electric, Volvo 2026 bus platform. The Ford 2026 Super Duty (C$464.5m) and Algoma Tubes 2026 (C$76.2m) Strategic Response Fund awards are excluded as ICE/non-energy.
11. **Not covered:** Indigenous Loan Guarantee Program (CDEV, C$5-10bn), Clean Electricity ITC claims by Crown utilities (inside the TE line), provincial incentives, Atomic Energy of Canada Ltd and CNL nuclear lab budgets, and IEA RD&D-style intramural R&D (NRCan labs, NRC).

## Sources

- G&C proactive disclosure (open.canada.ca datastore API, resource 1d15a62f-5656-49ad-8c88-f40ce689d831); per-agreement URLs are in `source_url`.
- Public Accounts transfer payments, FY2018-19 to FY2025-26: https://open.canada.ca/data/en/dataset/69bdc3eb-e919-4854-bc52-a435a3e19092
- Report on Federal Tax Expenditures 2024, 2025 and 2026 (xlsx): https://www.canada.ca/en/department-finance/services/publications/federal-tax-expenditures/2026.html
- CIB project pages (cib-bic.ca sitemap), Annual Report 2024-25, Q1 2026-27 market update.
- CGF Annual Reports 2024 and 2025, portfolio pages and news (cgf-fcc.ca).
- ISED Question Period notes: Northvolt (ISI-2024-QP-00025), Honda delays (IND-2025-QP-00003).
- PMO Honda release (2024-04-25); ISED Ford/EcoPro release (2023-08-17).
- Finance Canada COVID-19 response (2020-04-17, orphan wells).
- Annual Financial Report 2024-25; PBO RP-2425-021-S.
- OECD FFS Canada: sdmx.oecd.org DF_FFS_CAN.
- MIT CEEPR RC-2026-10.
