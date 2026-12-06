# Canada provincial and municipal ledger: summary (built 2026-12-05)

**Scope.** Provincial (and a few municipal) support for energy and critical minerals, 2018-2025. It sits alongside the federal ledger (`osi-worktrees/ausub/data/reference/can_subsidies/awards_source.csv`, 463 rows); no federal rows are repeated.

**Dating rules**
- Provincial fiscal years run Apr-Mar. FY rows are dated at the FY end, so FY2024-25 is dated 2025-03-31.
- FY2025-26 rows are therefore dated 2026-03-31. They are listed as 2026 items, even though they cover Apr-Dec 2025.
- Calendar-year tax-expenditure rows are dated 31 December.
- Deal rows carry the announcement or agreement date.

**Valuation rules (MIT CEEPR RC-2026-10)**
- Grants and tax benefits count at full value.
- Loans, equity and guarantees count at their below-market element (see `can_sub_ratios.md`).
- Production incentives count at amounts paid.
- Rows with status `announced`, `conditional` or `cancelled` are excluded.
- `consumer_relief` and `consumer_levy` rows are listed but not counted.

## Files
- `can_sub_awards.csv`: **216 rows**, UTF-8 with BOM, the 17 requested columns, full CAD. Every `notes` field names the province and starts with a block tag such as `[QC-A battery]`.
- `can_sub_ratios.md`: loan, equity and guarantee terms, write-offs and proposed ratios.
- `can_sub_summary.md`: this file.
- Build scripts (re-runnable, `python -I`):
  - `scratchpad/cs_tools/build.py` assembles the CSV from `rows_on.py`, `rows_qc.py` and `rows_west.py`.
  - The generators are `gen_qc.py` and `gen_west.py`; `rows_on.py` is hand-written.
  - `totals.py` produces the totals in this file.
- Raw pulls are in `scratchpad/cs_dl/`:
  - Ontario PA detailed payment schedules FY2018-19 to FY2025-26 (CSV) and the 2025-26 ministry statements.
  - VGQ June 2026 ch. 2; the Roulez vert transaction file; the Quebec climate-action synthesis 2024-25; Quebec Dépenses fiscales 2024.
  - Alberta EPA/AEP and Energy annual reports, FY2018-19 to FY2024-25.
  - BC Budget and Fiscal Plans 2019, 2020 and 2022-2025.

## Row counts
- **By period:** 2018-25: 206; 2026 items: 10.
- **By status:** awarded 172, binding 12, consumer_relief 12, announced 6, conditional 5, consumer_levy 5, cancelled 4.
- **By instrument:** grant 100, tax_credit 55, other 25, equity 12, loan 10, convertible_note 7, production_payment 6, guarantee 1.
- **By province:** Quebec 83, Ontario 52, Alberta 43, British Columbia 24, Newfoundland and Labrador 6, Saskatchewan 3, Nova Scotia 2, PEI 1, New Brunswick 1, Manitoba 1.

About 20 rows are coverage placeholders with no amount (some SK, NS, PEI, NB, MB, NL and BC programmes). They are listed under Gaps.

## Totals (counted rows: awarded or binding, dated 2018-2025; C$ million)

Face value is max_amount, except production incentives, which are taken at amounts paid. The indicative column applies the `can_sub_ratios.md` ratios.

| Block | Rows | Face | Indicative subsidy | What it is |
|---|---|---|---|---|
| ON-A battery (incl. site and grid works) | 10 | 1,567.1 | 1,567.1 | NextStar 500 capital + 111.4 production paid; VW PowerCo 500 (0 paid); St. Thomas land 307.3; MEDJCT-to-Hydro One 148.3 |
| ON-B auto retooling / steel | 4 | 1,198.6 | 1,198.6 | Stellantis ~513, Ford 295, GM 259, Honda 131.6 (323.4 paid to FY2024-25) |
| ON-I Northern Energy Advantage Program | 7 | 795.1 | 795.1 | Industrial power-price support to mines and smelters (proxy) |
| ON-T Mining Tax processing allowance | 5 | 310.0 | 310.0 | 2021-2025 |
| ON-H fossil (NOVA Chemicals) | 1 | 98.0 | 98.0 | Petrochemical grant payments |
| ON-G demand (EHVIP wind-down 2018-19) | 1 | 72.7 | 72.7 | Lower bound |
| ON-C Ring of Fire roads | 2 | 64.3 | 64.3 | FY2023-24 and FY2024-25 |
| **Ontario subtotal** | 30 | **4,105.9** | **4,105.9** | |
| QC-A battery/minerals finance (IQ) | 22 | 1,949.5 | 761.2 | Nemaska 825, Northvolt 507.7, Lion, Ultium 151.9, Volta 150, NMG, etc. (1,744.8 disbursed) |
| QC-G demand and deployment (FECC) | 30 | 2,725.5 | 2,725.5 | Roulez vert 2018-FY2024-25 (incl. two estimated FYs, 720), FY2024-25 FECC programmes |
| QC-T tax expenditures | 21 | 1,708.9 | 1,708.9 | Resource credit + flow-through, 2019-2025 |
| QC-E RD&D (CAE) | 1 | 150.0 | 75.0 | Scope marginal |
| **Quebec subtotal** | 74 | **6,533.8** | **5,270.6** | |
| AB-TIER fund grants | 7 | 2,157.5 | 2,157.5 | FY2018-19 to FY2024-25; carbon-pricing funded |
| AB-C CCUS (Quest/ACTL payments) | 2 | 222.8 | 222.8 | FY2023-24 and FY2024-25 only |
| AB-H fossil | 29 | 10,510.1 | 10,342.6 | Sturgeon net losses 4,052.9; crude-by-rail 2,181; legacy royalty programmes 1,743.3; KXL 1,500 face / 1,332.5 loss; coal phase-out 776; APIP 257 |
| **Alberta subtotal** | 39 | **12,890.4** | **12,722.9** | |
| BC-H fossil (deep-well + infrastructure royalty credits) | 7 | 3,822.0 | 3,822.0 | FY2018-19, FY2019-20, FY2021-22 to FY2024-25 |
| BC-T mining tax credits | 11 | 404.0 | 404.0 | METC + flow-through |
| BC-G demand (Go Electric budget allocations) | 3 | 161.0 | 161.0 | 2021 and 2022 only |
| **BC subtotal** | 22 | **4,387.0** | **4,387.0** | |
| NL-D Muskrat Falls rate mitigation (budget) | 1 | 190.0 | 190.0 | FY2022-23 only; counted as support to hydro/grid |
| SK, NS, PEI, NB, MB | 10 | 0 | 0 | Placeholders, amounts not compiled |
| **Total** | 177 | **28,107.1** | **26,676.4** | |
| of which fossil (`-H` blocks) | | 14,430.1 | 14,262.6 | |
| of which non-fossil | | 13,677.0 | 12,413.8 | |

### Counted face by award year (C$ million)

| Year | Non-fossil | Fossil |
|---|---|---|
| 2018 | 104.4 | 261.4 |
| 2019 | 952.8 | 3,454.0 |
| 2020 | 1,384.9 | 3,310.0 |
| 2021 | 1,748.5 | 2,060.1 |
| 2022 | 2,489.6 | 266.1 |
| 2023 | 2,719.2 | 1,981.7 |
| 2024 | 1,962.8 | 2,090.6 |
| 2025 | 2,314.8 | 1,006.1 |

Fossil 2022 is low because the Sturgeon FY2021-22 gain (-2,055m) nets against it.

### Not counted (listed only)
- **consumer_relief: 39.2bn.**
  - Ontario electricity price mitigation FY2018-19 to FY2024-25: 35.7bn. This covers the OER, the Comprehensive Electricity Plan (which moves legacy FIT/RESOP renewable contract costs to the tax base), OESP, RRRP, DRP, NOEC and Fair Hydro Trust financing.
  - NL Rate Mitigation Plan 2024-2030: 3.5bn.
  - Ontario FY2025-26 (6.9bn) is in the 2026 rows.
  - Alberta and Hydro-Québec relief rows carry no amounts.
- **consumer_levy:** IESO Save on Energy / Home Renovation Savings, Enbridge DSM, Hydro-Québec LogisVert and Circuit électrique, BC Hydro/FortisBC DSM. No amounts.
- **announced 2.5bn, conditional 2.3bn, cancelled 2.4bn.** Examples: Honda Ontario 2.5bn (postponed); Umicore Ontario 424.6m; Dofasco Ontario 500m; EcoPro Quebec 322m; Vale 55m; Northvolt Quebec production share ~1.53bn and unpaid capital ~0.86bn; ACCIP; Bay du Nord option.

### 2026 items (10 rows)
- Six Ontario FY2025-26 rows, counted face 448.0m:
  - St. Thomas land 65.7m;
  - MEDJCT-to-Hydro One 118.8m;
  - NEAP 155.3m;
  - Focused flow-through credit 16.4m;
  - Critical Minerals Innovation Fund (OCMIF) 7.5m;
  - Ring of Fire roads 70.4m;
  - OVIN 14.0m.
- Ontario electricity relief FY2025-26: 6.86bn (consumer relief).
- Announced: Honda Ontario 2026 retooling 156m; Nemaska final Quebec investment ~275m.
- Further Ontario payments in FY2025-26 are given in notes only: NextStar 317.5m, GM 8.5m, Honda 19.7m.

## Co-funded deals: federal vs provincial split, and federal-ledger check

| Deal | Federal ledger | Provincial row(s) here | Check |
|---|---|---|---|
| NextStar (Stellantis-LGES), Windsor: capital | SIF 500m (490.8m paid) | Ontario 500m (293.97m PA FY2024-25; 611.4m incl. FY2025-26) | Separate, fine |
| NextStar: production incentive (2/3 federal, 1/3 Ontario; cap 15bn) | max **14.556bn** (registry), paid 97.25m | Ontario ceiling ~5bn in notes; paid 111.4m derived (to Mar 2026) | **Federal max_amount looks like the combined figure** (federal share ~10bn). Disbursed is federal-only. Fix: set federal max to ~10.0bn |
| VW PowerCo, St. Thomas: capital | SIF 700m (27.1m paid) | Ontario 500m (0 paid) + St. Thomas land 307.3m (to FY2024-25) | Separate |
| VW PowerCo: production incentive (cap ~13.2bn, 1/3 Ontario) | max **13.153bn**, paid 0 | Ontario ~4.4bn ceiling in notes, 0 paid | **Federal max looks combined** (federal ~8.8bn); no effect on paid totals |
| Honda Alliston 2022 retooling | SIF 131.6m (103.2m paid) | Ontario 131.6m (76.8m paid to FY2024-25) | Separate |
| Honda 2024 EV project | 2.5bn ITC (announced) | Ontario 2.5bn (announced) | Both excluded |
| Honda 2026 retooling | 313m (A3, 2026) | Ontario 156m (2026, announced) | Separate |
| Northvolt Six, Quebec | SIF 1.34bn + production ~3.07bn (federal 2/3); 0 paid | Quebec 510m paid (270m written off; ~200m of the 240m land loan recovered); production 1/3 ~1.53bn cancelled; ~0.86bn capital unpaid | Federal shares correct; no overlap |
| Ford/EcoPro BM, Bécancour | SIF 322m (announced, 0 paid) | Quebec 322m partially forgivable loan (conditional) | Federal-only; fine |
| GM/POSCO Ultium CAM, Bécancour | SIF 147.7m (126.8m paid) | Quebec 151.9m interest-free loan (121.5m paid) | Separate |
| E-One Moli, Maple Ridge BC | SIF 204.5m (1.1m paid; terminated) | BC row cancelled, amount verify | No overlap |
| Umicore, Loyalist ON | SIF 551.3m | Ontario 424.6m (conditional) | Separate |
| Stellantis Windsor/Brampton retooling | SIF 529.3m (222.4m paid) | Ontario ~513m (55m paid) | Separate |
| Ford Oakville / Dofasco / Lion | Federal rows | Ontario 295m / Ontario 500m / Quebec IQ files | Separate |

### Other overlap checks
- **Federal-funded provincial schemes are excluded here.** These are the Site Rehabilitation Program (AB/SK/BC) and federal LCEF passed through ERA (27m in FY2022-23) and other provincial programmes.
- **Federal Home Retrofit transfers** to Quebec/PEI/NB delivery partners are federal money. Not repeated here.
- **Quest/ACTL:** the 20.3m TIER-funded payment in FY2023-24 may also sit inside the Energy CCS program expense (109.9m). Possible double count of up to ~20m (verify).

## Gaps and caveats (largest first)
1. **Ontario NextStar split.** Ontario's PA shows payments to NextStar but not the capital/production split; the 111.4m production figure is a residual and includes Jan-Mar 2026. Hydro One and St. Thomas payments are assumed to serve the EV/battery sites (verify).
2. **Quebec Roulez vert FY2022-23 and FY2023-24 are estimates** (230m and 490m), from rebate counts. Other FECC programmes are captured for FY2024-25 only. Earlier FYs of ÉcoPerformance, Technoclimat, Chauffez vert, Rénoclimat, transit and school-bus electrification are missing.
3. **Missing Quebec tax items.** Quebec 2018 tax expenditures and mining-tax (impôt minier) provisions; the C3i credit and the large-project tax holiday are excluded as generic.
4. **Alberta.**
   - Not compiled:
     - Modernized Royalty Framework incentives (EHRP, ERP), whose forgone royalty is not published;
     - REP CfD net payments;
     - PDP royalty credits;
     - APIP before FY2023-24;
     - CCS program before FY2023-24.
   - TIER rows are fund-level grants and include small adaptation items. FY2019-20 column alignment needs a check.
   - The Sturgeon series includes onerous-provision swings: the 2019 and FY2023-24 losses are mostly provisions, and FY2021-22 is a 2.06bn gain. Net 2018 to FY2024-25 ≈ 4.05bn.
5. **BC.**
   - FY2020-21 royalty credits are missing (2021 fiscal plan not retrieved).
   - Go Electric actual spending and CleanBC Better Homes amounts are missing.
   - LNG Canada concessions are not valued.
   - CleanBC Industrial Incentive and the ICE Fund are not compiled.
6. **Saskatchewan.** OGPII/SPII/CMPII/HALI credits issued are not published; no amounts entered.
7. **Atlantic provinces and Manitoba.**
   - EV rebates and heat-pump programmes are placeholders.
   - NL OilCo capital calls, Bull Arm costs and rate mitigation after FY2022-23 are not compiled.
8. **Municipal.** Only the St. Thomas land assembly (Ontario-funded via the city) is captured. Not compiled: Windsor and Bécancour site incentives, property-tax abatements, municipal EV/charger programmes, and Toronto/Montreal building-retrofit loan programmes.
9. **Ontario.**
   - Not compiled:
     - Focused flow-through credit before FY2025-26;
     - OCMIF and OVIN before FY2025-26;
     - Ontario EPS-proceeds programmes (e.g. a 51.2m Environment-ministry payment to Algoma Steel in FY2025-26, purpose unverified);
     - Indigenous Opportunities Financing Program guarantees (~646m guaranteed; ratio in ratios file).
   - NEAP is a proxy from payee sums (100-120m/yr vs 167m Estimates).
10. **Hydro-Québec preferential industrial power blocks** for battery projects are not quantified.

## Main sources
- **Ontario**
  - Public Accounts, detailed schedule of payments, FY2018-19 to FY2025-26 (data.ontario.ca dataset `public-accounts-detailed-schedule-of-payments`).
  - Public Accounts 2025-26 Ministry Statements and Schedules.
  - Taxation Transparency Reports 2021-2025 (budget.ontario.ca).
  - Canada-Ontario Auto Pact release (2023-07-06); PBO break-even report (2023); ISED/Ontario Umicore release (2023-10).
- **Quebec**
  - Vérificateur général du Québec, June 2026, ch. 2, battery-sector aid (annex table of 29 files).
  - Données Québec Roulez vert transaction file (to 2022-03-31).
  - Tableau synthèse budgets et dépenses 2024-2025 (Action climatique); Bilans 2021-22 and 2023-24.
  - Dépenses fiscales édition 2024.
  - quebec.ca releases (Nemaska 2020-2026; Northvolt end 2025-09-02; Ford/EcoPro 2023-08-17).
- **Alberta**
  - Environment and Parks / Environment and Protected Areas annual reports FY2018-19 to FY2024-25 (CCEMF/TIER fund statements).
  - Energy / Energy and Minerals annual reports FY2018-19 to FY2024-25: royalty program adjustments, APMC Sturgeon and KXL segment results, crude-by-rail costs, CCS and APIP expenses, coal phase-out note.
- **BC.** Budget and Fiscal Plans 2019, 2020, 2022-2025: natural gas royalty tables and tax expenditure tables.
- **Newfoundland and Labrador.** Government release on the Rate Mitigation Plan (2024-05-16); CBC (2023) on the 190m budget payment.
- **Not used (refused or blocked automated access):** ontario.ca Estimates pages (403), IEA policy pages (403), and ola.org legacy PDFs.
