# India state-government subsidy ledger: valuation ratios and conventions

Companion to `ind_sub_awards.csv`. Valuation follows MIT CEEPR RC-2026-10. Grants and tax benefits count at full
value when they are paid or forgone. Loans and equity count at their below-market element. Announcements and ceilings
are excluded. All amounts are in full rupees (1 crore = 10,000,000; 1 lakh = 100,000).

## Dates
- Programme-year rows are dated at the end of the Indian fiscal year (April to March). FY2023-24 is dated 2024-03-31.
- Some rows are cumulative over several years with no annual split, for example Delhi EV payouts from August 2020 to
  2023, and UP rooftop top-ups across FY2024-25 and FY2025-26. These are dated at the end of the last fiscal year they
  cover, and the notes say so.
- FY2026-27 items have dates after 2026-03-31. They are listed separately and are not counted.

## Counting rule
- **Counted:** `disbursed_amount` on rows with status `awarded`, `binding` or `conditional`, dated on or before
  2026-03-31.
- **Not counted:**
  - `max_amount` (ceilings, budget allocations, percentage entitlements).
  - `announced` rows. These include rows labelled "(memo)", which carry state-level road-tax or KUSUM estimates
    that are already inside an all-India counted row.
  - `consumer_relief` rows.
- `binding` marks a commitment the state treats as an obligation: a court-ordered liability (the Delhi EV backlog),
  a JV equity or loan agreement (HRRL), or accrued claims backed by a budget sanction (Rajasthan SGST refunds).
- `conditional` marks a cabinet- or committee-approved package that pays only after investment or production
  milestones. None of the plant packages had disclosed payments, so none adds to the counted total.

## State loans and equity
| Item | Terms | Below-market element used |
|---|---|---|
| Rajasthan: HPCL Rajasthan Refinery (HRRL), 26% equity | Pari-passu JV equity with HPCL (74%). Revised project cost Rs 79,459 crore. HPCL equity Rs 19,600 crore, so the state's share is an ESTIMATE of about Rs 6,886 crore. | 0 for the equity itself (co-invests on the same terms as HPCL). Recorded at face as `binding` with disbursed blank, so nothing is counted. Annual infusions are in the Rajasthan Finance Accounts, Statement 19 (verify). |
| Rajasthan: HRRL interest-free loan | Rs 1,123 crore a year for 15 years after commissioning (revised MoU, April 2017), replacing the earlier Rs 3,736 crore a year in lieu of tax breaks. Commissioned July 2026, so the first year is FY2026-27 and is listed separately. | Grant-equivalent of a 15-year interest-free loan repaid at maturity: 1 - 1/(1+r)^15. That is 58% at r = 6.0%, 65% at r = 7.2% (recent state development loan yields) and 66% at r = 7.5%. Central value about 65%, so roughly Rs 730 crore per annual tranche. Repayment schedule unverified. |
| Andhra Pradesh: BPCL Ramayapatnam refinery | 6,000 acres "on cost basis" (no concession on the face of the GO). In-principle incentives up to 75% of capex over 20 years: 43.5% capital subsidy in 15 instalments, SGST and state-share IGST/CGST refunds in construction, 100% SGST refund in operation, stamp-duty waiver. | Count each instalment at full value when paid (grant / tax_credit). ESTIMATE ceiling about Rs 72,600 crore (75% of Rs 96,862 crore), not counted. |
| Gujarat: Agratas land, Sanand | 50-year lease of 22.5 lakh sq m. First-year rent Rs 69.52 crore, rising 10% a year. State valued the land at Rs 1,158.81 crore. | 0 unless a discount to the Jantri/market rate is shown. Recorded with blank amounts. |

No state loan at a concessional rate to a clean-energy manufacturer was found. State soft-loan schemes, such as
interest subvention in Gujarat, Maharashtra and Telangana industrial policies, are percentage entitlements. They
would count at the subsidy actually paid each year.

## SGST reimbursements and multi-year packages
State packages are expressed as entitlements, not rupee grants. Typical forms:
- capital (investment) subsidy as a percentage of eligible fixed capital investment (FCI), paid in instalments;
- net SGST reimbursement, capped at a percentage of FCI or for a number of years;
- electricity-duty exemption for N years, and sometimes a power-tariff subsidy in Rs/kWh;
- stamp-duty and registration-fee waiver, and land-cost subsidy;
- interest subsidy.

Valuation:
1. **SGST reimbursement** is a grant equal to the SGST the firm paid and the state refunded, counted in the fiscal
   year of refund. It is not a tax expenditure on the firm's own liability, because the firm pays SGST and gets
   cash back. Accruals and claims under scrutiny are not counted.
2. **Capital subsidy** instalments count at face when disbursed. A package approval with only a percentage of FCI is
   a ceiling and is not counted. Where a percentage and an investment figure are public, the notes give an ESTIMATE
   upper bound (percentage x investment), for example Odisha/Tata Power at 20-30% of Rs 10,000 crore. That bound
   overstates, because not all investment is eligible FCI.
3. **Electricity-duty, stamp-duty and registration waivers** count as tax_credit at the rate times the realised base,
   in the year forgone. None of these was quantified for a named plant.
4. **Land concessions** count at (market or guideline value minus price paid) when the state discloses it. Leases at
   state-set rent are recorded with no amount.
5. **Multi-year packages** are recorded once, at the approval date, with status `conditional` and amounts blank
   unless the state publishes a binding rupee ceiling. Payments, if later disclosed, should be added as separate
   rows dated at the FY end of payment.

Policy parameters cited in notes (verify against the notifications):

| Policy | Terms |
|---|---|
| Tamil Nadu EV Policy 2023 | 20% capital subsidy on eligible fixed assets for ACC cells over 15-20 years, or a turnover subsidy; 25% subsidy on government land. |
| Tamil Nadu EV Policy 2019 (Ola Futurefactory) | 100% SGST reimbursement to 2030, plus capital subsidy and electricity-tax and stamp-duty exemptions (exact rates to verify). |
| Odisha IPR 2022 / Tata Power Gopalpur package | 20-30% capital investment subsidy, Rs 2/kWh power subsidy, 20-year electricity-duty waiver, 100% net SGST for 15 years. |
| Telangana EV and ESS Policy 2020 | Capital subsidy, SGST and power-cost reimbursement, stamp-duty and land concessions for mega projects. |
| Maharashtra mega/ultra-mega packages | Industrial promotion subsidy linked to SGST, electricity-duty and stamp-duty exemptions, power-tariff and interest subsidies. |

## EV road-tax and registration waivers
- **Counted figure:** the all-India CSEP estimate (Kaur, Das and Tongia, March 2025). It applies an 8% average ICE
  MV-tax rate to the estimated ex-showroom value of EV registrations, for two-wheelers and cars only. It excludes
  three-wheelers, buses and goods vehicles, and does not value registration-fee waivers.
- **FY2018-19 to FY2022-23:** CSEP gives about Rs 1,600 crore in total and Rs 1,035 crore for FY2022-23. The ledger
  carries Rs 565 crore as a FY2018-19 to FY2021-22 residual.
- **FY2023-24 to FY2025-26:** CSEP projections of Rs 1,705, 1,992 and 2,468 crore, flagged as model estimates.
- **State figures are memo rows,** used to check the all-India figure and not counted:
  - UP: about Rs 950 crore, October 2022 to September 2025.
  - Telangana: about Rs 900 crore (January 2026 report) to Rs 1,483 crore (to June 2026).
  - Karnataka: about Rs 259 crore a year.
- Telangana and UP alone suggest the CSEP projection may be low for FY2025-26.

## Co-funded schemes
- **PM-KUSUM state share (all-India):** memo ESTIMATE equal to the Union CFA released in each fiscal year, because
  Components B and C-IPS are 30% central, 30% state and 40% farmer in general-category states. This is not counted.
  - It overstates because Component A and C-FLS carry no state share, NE and hill states get 50% CFA, and an MNRE
    office memorandum of 20 November 2023 made the state share optional.
  - It understates because Haryana pays 45% and Maharashtra (Magel Tyala) roughly 85-90%.
- **Haryana, counted ESTIMATE:** central release to 30 June 2025 of Rs 1,219.32 crore, scaled by 45/30, gives
  Rs 1,828.98 crore.
- **Rooftop top-ups:** counted only where DBT payments are reported: UP about Rs 920 crore, Rajasthan about
  Rs 3.4 crore. Per-kW top-up rates times household caps (Assam, Gujarat 2026) are ceilings.

## Consumer relief (noted, not counted)
- Annual totals are the tariff subsidy that state governments paid to DISCOMs, from the PFC "Report on Performance
  of Power Utilities" as cited by Prayas (FY2018-19) and IEEFA (FY2019-20 to FY2023-24).
- These subsidies pay for agricultural and household consumption. They are not producer or clean-tech support.
- UDAY (FY2015-16 and FY2016-17) and later loss takeovers are shown for context.
