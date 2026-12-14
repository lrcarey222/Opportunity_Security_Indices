# India state-government subsidy ledger, 2018-2025 (Indian FY2018-19 to FY2025-26): summary

## Files
- `ind_sub_awards.csv`: 62 rows, 17 columns as specified, amounts in full INR. It is built by `tools/build.py` from
  `tools/rows_*.py` (run `python -I tools/build.py .`).
- `ind_sub_ratios.md`: valuation conventions (state loan/equity terms, SGST reimbursements, multi-year packages,
  road-tax method, KUSUM share estimate).
- `src/`: text extracts of the IEEFA (Sep 2025) and CSEP (Mar 2025, Jan 2026) PDFs used.

## Scope and conventions
- **Union rows are excluded.** PLI, FAME, PM E-DRIVE, PM Surya Ghar and PM-KUSUM central CFA, SIGHT and Union budget
  lines are not repeated. They are in `osi-worktrees/ausub/data/reference/ind_subsidies/awards_source.csv`. The
  PM-KUSUM memo rows here reference the Union CFA only to scale the state share.
- **Dates:** programme-year rows are dated at the end of the Indian FY (April to March), so FY2023-24 is dated
  2024-03-31. Cumulative rows are dated at the end of the last FY they cover, and their notes say so. FY2026-27 items
  are dated after 2026-03-31 and listed separately.
- **What is counted:** `disbursed_amount` on awarded, binding and conditional rows dated on or before 2026-03-31.
  Ceilings, budget allocations, percentage packages, memo rows (status `announced`) and `consumer_relief` rows are
  not counted.
- **Uncertain facts:** 56 of 62 rows carry "verify". Most rest on press reports of assembly replies or ministers'
  statements, or on CSEP model estimates.

## Row counts
| Status | Rows |
|---|---|
| awarded | 16 |
| binding | 5 |
| conditional | 17 |
| announced (memo, allocations, ceilings, FY2026-27) | 15 |
| consumer_relief | 9 |
| **Total** | **62** |

| Block | Rows |
|---|---|
| State EV demand incentives (purchase grants, road-tax waivers) | 21 |
| State packages for named battery, EV and solar plants | 15 |
| State shares of KUSUM and rooftop solar; state solar programmes | 12 |
| State support to fossil producers | 5 |
| Consumer relief (state power subsidies, DISCOM takeovers) | 9 |

## Counted totals by block and FY (Rs crore, face value)
| Block | FY21-22 | FY22-23 | FY23-24 | FY24-25 | FY25-26 | Total |
|---|---|---|---|---|---|---|
| EV demand incentives: all-India MV-tax forgone (CSEP; FY21-22 holds the FY18-19 to FY21-22 residual; FY23-24 onward are projections) | 565 | 1,035 | 1,705 | 1,992 | 2,468 | 7,765 |
| EV demand incentives: state cash purchase incentives | - | - | 177 | 304.66 | 338.81 | 820.47 |
| KUSUM state share and rooftop top-ups | - | - | - | - | 2,752.38 | 2,752.38 |
| Named-plant packages (no payments disclosed) | 0 | 0 | 0 | 0 | 0 | 0 |
| Fossil producer support (no payments counted) | 0 | 0 | 0 | 0 | 0 | 0 |
| **Counted total** | **565** | **1,035** | **1,882** | **2,296.66** | **5,559.19** | **11,337.85** |

- No rows fall in FY2018-19 to FY2020-21. Small early amounts sit inside the FY2021-22 CSEP residual and the
  cumulative state rows.
- FY2024-25 cash: Odisha 232.45 (cumulative 2021 to Mar 2025), Gujarat 60 (student and e-3W schemes, cumulative
  since 2015-16) and Goa 12.21 (cumulative to Jun 2024).
- FY2025-26 cash: UP 173 (cumulative Jul 2023 to Mar 2026), Odisha 101.86 (Apr-Nov 2025), Maharashtra 56 and the
  Delhi backlog payment 7.95.
- FY2025-26 KUSUM and rooftop:
  - Haryana KUSUM state share, ESTIMATE, cumulative to Jun 2025: 1,828.98.
  - UP rooftop top-up, cumulative FY2024-25 to FY2025-26: 920.
  - Rajasthan rooftop: 3.40.

**Not counted (Rs crore):**
- Conditional/binding ceilings with an amount: 8,189. Breakdown:
  - HRRL equity ESTIMATE 6,886;
  - HRRL first-year interest-free loan 1,123 (FY2026-27);
  - Delhi backlog 140;
  - Rajasthan SGST refunds 40.
- AP BPCL refinery package: ceiling about 72,600, ESTIMATE in notes only.
- Announced, memo and allocation rows: about 33,000. This includes:
  - KUSUM all-India memo 9,772;
  - Maharashtra Magel Tyala 15,000;
  - state road-tax memos (UP 950, Telangana 1,483, Karnataka 259);
  - Surya Gujarat 912;
  - Assam 450;
  - FY2026-27 items: CSEP 3,039, Gujarat top-up 1,000, Delhi 200.

## Counted totals by state (Rs crore, FY2018-19 to FY2025-26)
| State | Counted | What |
|---|---|---|
| All states (aggregate, CSEP) | 7,765.00 | EV road/MV-tax forgone |
| Haryana | 1,828.98 | KUSUM state share (ESTIMATE) |
| Uttar Pradesh | 1,093.00 | Rooftop top-up 920; EV purchase subsidy 173 |
| Odisha | 334.31 | EV purchase incentives |
| Delhi | 184.95 | EV Policy 2020 incentives 177 + backlog 7.95 |
| Gujarat | 60.00 | Student e-2W and e-3W subsidies |
| Maharashtra | 56.00 | EV 2021-policy arrears 30 + 2025-policy 26 |
| Goa | 12.21 | EV purchase subsidy |
| Rajasthan | 3.40 | Rooftop top-up (ESTIMATE) |
| Tamil Nadu, Telangana, Karnataka, Andhra Pradesh | 0 | Packages recorded as conditional, no payments disclosed |

## Consumer relief (status consumer_relief: noted, not counted)
All-India tariff subsidy paid by state governments to DISCOMs (PFC "Report on Performance of Power Utilities"):

| FY | Rs crore | Source |
|---|---|---|
| 2018-19 | 98,653 | Prayas citing PFC |
| 2019-20 | 1,14,832 | IEEFA citing PFC |
| 2020-21 | 1,11,978 | IEEFA citing PFC |
| 2021-22 | 1,57,166 | IEEFA citing PFC (PRS: ~1.54 lakh crore) |
| 2022-23 | 1,83,521 | IEEFA citing PFC (Powerline: ~1,835 bn) |
| 2023-24 | 2,05,300 | IEEFA citing PFC (Powerline: ~2,053 bn) |
| 2024-25 | not located | PFC 2024-25 report: 98.9% realisation; Business Standard: ~Rs 2.3 lakh crore expected FY2025-26 |
| **FY2018-19 to FY2023-24** | **8,71,450** | |

- About 77 times the counted clean-energy and EV total.
- Also noted:
  - state takeover of DISCOM losses, about Rs 26,837 crore across seven states, FY2016-17 to FY2022-23 (Prayas);
  - UDAY debt takeover of about Rs 2.32 lakh crore in FY2015-16 and FY2016-17 (pre-window, context only).
- The IEEFA table values come from a PDF whose layout garbles in text extraction, so verify them against the PFC
  reports.

## FY2026-27 items (listed separately, not counted)
- CSEP projected MV-tax forgone: Rs 3,039 crore.
- Delhi EV Policy 2026 budget: Rs 200 crore. The policy life is to 2030, with press totals of Rs 15,000 crore
  including more than Rs 3,000 crore in tax forgone.
- Gujarat rooftop top-up (October 2026): about Rs 1,000 crore.
- HRRL interest-free loan: first Rs 1,123 crore tranche (binding; grant-equivalent about 65%).

## Gaps
1. **EV purchase incentives with no disbursement data found:** Tamil Nadu, Karnataka, Telangana, Kerala, West
   Bengal, Andhra Pradesh, Punjab, Haryana (car and 2W incentives under the 2022 policy), Bihar, Assam, Gujarat
   (EV Policy 2021, Rs 870 crore outlay) and Rajasthan (2022 fund).
   - Most of these states mainly waive road tax, which is inside the CSEP all-India row.
   - Maharashtra's 2021-policy payouts (outlay Rs 930 crore) are known only as arrears releases.
   - Delhi has no FY split, and its road-tax waiver has not been valued.
2. **Named plants:** no rupee payment found for any of them, including Ola, Agratas, Amara Raja, First Solar,
   TP Solar, Hyundai, VinFast, Premier, Waaree and the Odisha/Maharashtra packages.
   - Company annual reports (deferred government grant notes) and the Ola DRHP/RHP would settle this, but NSE and
     BSE PDFs returned 403 to this session.
   - No package was found for Reliance (Jamnagar giga complex), Adani (Mundra, an SEZ), Exide (Karnataka), Avaada,
     ReNew (Odisha/Telangana) or Vedanta/Hindalco battery materials. These are not in the CSV.
   - Tata Motors EV lines (Gujarat Sanand) are also not covered.
3. **KUSUM state shares by state and FY:** only Haryana is estimated, and the all-India figure is a memo.
   Maharashtra, Rajasthan, UP and MP state-share actuals need state Finance Accounts or MNRE state-wise data.
4. **State RD&D:** none found. Coal-state support to state miners and gencos (equity in TSGENCO Yadadri, UPRVUNL,
   Mahagenco, OPGC, SCCL) is not quantified; CAG State Finances Audit Reports carry "budgetary support to power-sector
   SPSEs" but not split by fuel. Gujarat and Odisha refinery/petrochemical packages, other than AP BPCL and
   Rajasthan HRRL, were not found.
5. **PFC tariff subsidy for FY2024-25:** the rupee figure was not located, and the state-wise FY2023-24 split
   (IEEFA tables) is garbled.

## Sources (main)
- PFC Report on Performance of Power Utilities (via IEEFA, Sep 2025:
  https://ieefa.org/sites/default/files/2025-09/Increasing%20State%20Government%20Accountability-%20Financial%20Transparency%20is%20Key_1.pdf;
  Powerline 2025-07-08 and 2026-10-27; Prayas https://energy.prayaspune.org/images/pdf/subsidy-in-electricity-supply-prayaswebsite.pdf;
  PRS https://prsindia.org/theprsblog/what-is-fuelling-power-sector-losses).
- CSEP, The Fiscal Impact of India's EV Transition (Mar 2025):
  https://csep.org/wp-content/uploads/2025/03/The-Fiscal-Impact-of-Indias-EV-Transition-Tax-Revenue-Losses-Go-Beyond-Fuel-2.pdf;
  CSEP, Fiscal Support for EVs in India (Jan 2026):
  https://csep.org/wp-content/uploads/2026/01/Fiscal-Support-for-Electric-Vehicles-in-India.pdf.
- State EV disbursements:
  - Odisha Assembly replies (OdishaTV, 14 Mar 2025 and later);
  - UP Transport Department (Free Press Journal, 9 Jul 2026);
  - Delhi (Deccan Herald, Pioneer, 19 Mar 2026);
  - Maharashtra committee release (humansofev);
  - Goa (The Goan);
  - Gujarat (IANS via Sakshi Post);
  - Rajasthan (Inc42);
  - Telangana (Siasat, Deccan Chronicle);
  - Karnataka (Free Press Journal);
  - UP road tax (Business Standard via Magzter).
- Plants: Odisha cabinet (Outlook Business, Powerline, Energetica); Maharashtra cabinet sub-committee (Deccan
  Chronicle 26 May 2026, Free Press Journal 23 Apr 2026); Gujarat land (DeshGujarat 15 Dec 2023); TN MoUs (The News
  Minute, Business Today, Autocar Pro); Telangana (Business Today, The Wire/PTI).
- Solar: HAREDA; Lok Sabha AU2937 (KUSUM releases); IISD Solar Agri Bulletin 2025; pv magazine India (Surya Gujarat);
  DeshGujarat 21 Oct 2026; Free Press Journal (UP rooftop); Business Standard (Rajasthan, Jan 2026).
- Fossil: Tribune and Business Standard (HRRL), Elets eGov (AP BPCL GO, Oct 2025).
- Not retrieved: state Finance Accounts and CAG SFARs (not opened), NSE/BSE company filings (403).
