# Canada federal subsidy-value ledger: subsidy-ratio evidence (built 2026-11-30)

The ratios below turn face values in `can_awards.csv` into subsidy values under MIT CEEPR RC-2026-10:
- Grants and tax benefits count at full value when awarded.
- Loans, guarantees and equity count at their below-market element.
- Production-contingent contracts count at amounts paid.

All figures are in CAD. Uncertain items are marked **verify**.

## Summary table (recommended ratios)

| Instrument / lender | Ratio | Basis | Confidence |
|---|---|---|---|
| ISED non-repayable contribution (SIF, Strategic Response Fund) | 100% | Grant | high |
| ISED unconditionally repayable contribution (URC) | **15.5%** | CEEPR: reported discounts relative to the gross repayable portfolio | medium (not re-derived) |
| ISED conditionally / partially repayable contribution | **50%** | CEEPR: 50% recovery assumption (Technology Partnerships Canada history) | low-medium |
| NRCan / INFC / ECCC contributions | 100% | Mostly non-repayable. Some Clean Fuels Fund and Energy Innovation Program for-profit contributions may be conditionally repayable (**verify**) | medium |
| EV battery production incentives (NextStar, PowerCo) | amounts paid | CEEPR rule | high |
| CIB loans: market benchmark (recommended) | clean power 22.6%, public transit/ZEB 17.4%, green infrastructure 16.8%, portfolio 23.0% | Grant element, CIB effective rates vs 5.5% commercial project debt | medium |
| CIB loans: fiscal-cost floor | 1.6-8.2% | Same terms, discounted at the Government of Canada (GoC) rate (3.3%) | medium |
| CIB "significantly concessional" loans | ~31.6% | CIB 2024-25: C$27.1m concessionary cost on C$85.8m deployed | high (small base) |
| Canada Growth Fund equity, convertibles, royalties | 0% | Market-return mandate; 4-5% annual returns; capital-preservation target | medium |
| CGF carbon contracts (CCO, CP CfD) | amounts paid (0 to end-2025) | CGF AR2025 | high |
| EDC Corporate Account, BDC | 0% | Commercial mandate | medium |
| Canada Greener Homes Loan (0%, 10 yr) | **26.4%** | Grant element vs 6% consumer rate (range 16-31%) | medium |
| TMX Canada Account loan (3.01%, Dec 2024) | **22.9%** | Grant element vs 5.5% (range 19-30%; 3.2% vs GoC) | low-medium |
| TMX loan guarantee (C$20.5bn ceiling) | **9.2%** of face | 150 bp spread saved for ~7 years (range 6-12%) | low |
| TMX equity (C$4.4bn purchase plus injections) | 22-67% of equity; 45% mid | Write-down implied by PBO 2024 values | low |

## 1. ISED repayable contributions

**What the registry tells us.** The G&C proactive-disclosure registry (open.canada.ca resource `1d15a62f-...`) states each agreement's repayability in `additional_information_en`. The wording is one of:
- "non-repayable";
- "repayable" / "fully repayable" (= unconditionally repayable, URC);
- "partially repayable" / "partially unconditionally repayable" / "conditionally repayable".

The ledger maps these to `grant`, `repayable_contribution` and `conditionally_repayable`. Where the registry is silent, the agreement is treated as a grant and flagged "repayability not stated". This applies to:
- FCA/Stellantis C$529m;
- Ultium CAM C$148m;
- E-One Moli C$204m;
- LNG Canada C$220m;
- General Fusion, Carbon Engineering, Siemens and Heidelberg.

**15.5% URC ratio (CEEPR).** CEEPR applies 15.5% to ISED unconditionally repayable contributions, "derived from reported discounts relative to the gross repayable portfolio". These are the concessionary-terms discounts that ISED records when it books URCs as loans receivable. Public Accounts Volume I, Section 9 states the policy: "other loans and advances are initially recorded at cost and, where applicable, are discounted to reflect any concessionary terms".

I could not re-derive the 15.5% here:
- The Section 9 tables on tpsgc-pwgsc.gc.ca failed TLS verification from this machine, and an insecure fetch was refused by the sandbox.
- ISED's 2024-25 Departmental Results Report gives only gross loans receivable of C$1.6bn (up C$124m year on year), with no discount split.

**Verify** by dividing the ISED discount for concessionary terms by the gross URC balance in the ISED departmental financial statements (note on loans receivable) or in Public Accounts Volume I Section 9. Use 2022-23 to 2024-25.

**50% for conditionally repayable contributions (CEEPR).** Repayment depends on project revenues. CEEPR assumes 50% recovery, informed by Technology Partnerships Canada history (TPC recovered well under half of its disbursements). So the subsidy value is 50% of face.

The ledger also applies 50% to "partially repayable" agreements, because ISED does not publish the repayable/non-repayable split. This covers:
- GM C$259m;
- Rio Tinto Fer et Titane C$222m;
- Air Products C$300m;
- Lion Electric C$50m;
- LM Wind C$25m;
- Hitachi Energy C$40m.

This is a **verify** item. If the split were known, use 100% on the non-repayable part, plus 15.5% or 50% on the repayable part.

**Effect of CEEPR's rules on Canada's battery/EV block** (counts at award, before ratios):
- non-repayable SIF awards: C$2.32bn;
- plus Umicore and E-One Moli if counted before cancellation: C$3.07bn;
- partially repayable at 50%: C$0.28bn;
- production paid: ~C$41m in FY2024-25.

That totals about C$3.4bn, or about US$2.5bn, against CEEPR's US$2.6bn (see `can_summary.md`).

## 2. Canada Infrastructure Bank (CIB)

**Sources:**
- CIB Annual Report 2024-25: statement of operations, notes 2(e) and 4.
- CIB Q1 2026-27 market update.

**Reported concessionality.** The CIB books a "concessionary cost" only when a loan or portfolio investment is "deemed to be significantly concessionary (exceeding 25%) relative to its face value, discounting using the Government of Canada average cost of borrowing". It says this measure "is not a complete reflection of the concessionary lending provided by the CIB".
- 2024-25: C$27.1m concessionary cost on C$85.8m deployed to significantly concessional investments, which implies **31.6%** for that subset.
- 2023-24: nil.
- Loan valuation allowance rose by C$199.0m in 2024-25:
  - C$37.6m general allowance, higher for EV charging and hydrogen-refuelling loans where the CIB shares demand risk;
  - C$161.4m specific allowance on one defaulted loan (carrying value C$181.3m, recoverable C$19.9m). The borrower is not named; **verify** whether it is a ZEB or charging deal.
- These are credit-loss provisions, not ex-ante subsidy. The ledger does not add them to the ratio.

**Grant element from terms.** Note 4 gives weighted average effective interest rates and terms by sector at 2025-03-31. The text extraction is column-misaligned, so the mapping below is my best reading (**verify**):

| Sector | Effective rate | Term (yrs) | Grant element at GoC 3.3% | at 5.5% (market) | at 6.5% |
|---|---|---|---|---|---|
| Public transit | 1.7% | 10 | 7.9% | 17.4% | 21.2% |
| Clean power | 2.8% | 22 | 4.9% | 22.6% | 29.1% |
| Green infrastructure | 3.1% | 17 | 1.6% | 16.8% | 22.6% |
| Portfolio | 2.3% | 18 | 8.2% | 23.0% | 28.6% |

Method: level-annuity loan, annual payments. Grant element = 1 - PV(payments at the benchmark rate) / principal.

The CEEPR concept is the gap with what a private lender would offer, adjusting for maturity, seniority and risk. CIB loans are long and often subordinated, and some take demand risk. So the market benchmark is the right one. 5.5% is roughly the GoC rate plus 200-250 bp for long-dated infrastructure/project debt in 2023-25.

**Recommended:**
- loans, by sector: clean power and green-industry 22.6%; ZEB 17.4%; portfolio default 23%;
- Indigenous equity loans: same as the parent sector;
- project-acceleration funding: grant, 100%.

Two rows are special cases:
- **Algoma (C$220m):** never drawn, so subsidy ≈ 0 (keep the commitment as face).
- **Darlington SMR early works (C$970m):** completed. Use the clean-power ratio.

## 3. Canada Growth Fund (CGF)

**Sources:** CGF 2024 and 2025 annual reports; CGF portfolio pages.

**Mandate and returns.** CGF "is not concessional on aspects related to climate physical risks". It deliberately absorbs technology, market and policy risk, but targets capital preservation on a portfolio basis. Net return was about 5% in 2025 and 4% in 2024. Commitments were C$4.9bn by end-2025, with C$814m deployed.

Deals are convertible notes, private and public equity, a royalty, and fund commitments. They are priced alongside private co-investors (Brookfield in Entropy, Goldman Sachs/CPPIB in Hydrostor, Foran's placement). So the recommended ratio is **0%**, with **verify** for any deal-specific concession. Sensitivity: 5-10% on first-of-a-kind notes (Hydrostor, Eavor) if a policy-risk premium is assumed.

**Carbon contracts.**
- **Entropy CCO:** first signed project up to 163,119 t/yr at C$86.50/t (indexed) for 15 years, in the Alberta TIER market. The framework allows up to 1 Mt/yr; 27% of a 600 kt/yr tranche is signed.
- **CP CfD:** up to 18,900 t/yr at C$100/t for 10 years, in the Ontario EPS market.

Both terms start at first injection or commercial operation, which had not happened by 2025-12-31. No credits were purchased and no CfD payment was made, so the **subsidy to date is 0** (paid basis). The CSV's max_amount for these rows is a notional strike × volume × term ceiling. It is not a value.

**Darlington SMR equity (up to C$2bn, 2025-10-23):** conditional. Excluded from totals; 0% at commercial terms (**verify**).

## 4. EDC and BDC

- **EDC Corporate Account:** commercial, self-sustaining. Ratio 0%. EDC publishes no deal-level clean-tech list suitable for this ledger (a gap).
- **EDC Canada Account:** used for Trans Mountain (section 5).
- **BDC:** commercial; Climate Tech Fund venture equity at 0%.

## 5. Trans Mountain (fossil producer support)

**Sources:**
- Annual Financial Report 2024-25 (Finance Canada);
- PBO RP-2425-021-S (2024-11-08);
- PBO blog BLOG-1920-002;
- Public Accounts 2025 Section 1 (via search excerpt).

**Purchase (2018-08-31): C$4.4bn equity via CDEV.**
- The PBO (Nov 2024) values the system at C$29.6bn (cost-of-service) to C$33.4bn (contracts renewed).
- TMC's 2023 balance sheet: assets C$35.2bn, liabilities C$26.9bn, equity C$8.3bn.
- So a sale would leave a write-down of about C$1.8-5.6bn of the C$8.3bn equity: **22-67%; mid ≈ 45%**.
- The PBO excludes sunk costs and gives no single loss figure. The range is my arithmetic on its numbers.
- No impairment of the investment was found in the 2024-25 Annual Financial Report (**verify** Public Accounts 2025 Volume I note on enterprise Crown corporations).

**Guarantee (C$10bn 2022, raised to C$20.5bn by 2024-05-17).** The guarantee let TMC borrow from banks near sovereign spreads. Benefit ≈ spread saved × average life:
- 150 bp over ~7 years, discounted at 3.3% → **9.2%** of face;
- range 6-12% for 100-200 bp.

**Canada Account refinancing (2024-12-13).** Non-revolving loan to TMP Finance at **3.01%**; loans to TMC rose C$18.7bn in 2024-25. A stand-alone TMC would plausibly borrow at 5-6.5% (BBB-type midstream, long tenor, with an auditor going-concern emphasis in earlier years). Grant element over 25 years:
- vs 5.0%: 19.0%;
- vs 5.5%: **22.9%**;
- vs 6.5%: 29.9%;
- vs the GoC rate (3.3%): 3.2% (fiscal cost).

National Observer (April 2025) reports that about C$14.7bn was advanced as equity and C$3.3bn as debt. If so, the equity treatment above applies to that part (**verify**).

The 2019-2022 Canada Account construction loans are not quantified (amount **verify**; it was about C$12-13bn before the 2022 switch to a guaranteed bank syndicate).

## 6. Canada Greener Homes Loan (CMHC)

The loan is interest-free, up to C$40,000, over 10 years. Grant element vs a 6% consumer/HELOC benchmark (Bank of Canada prime was 4.45-7.2% in 2022-25; unsecured rates are higher) is **26.4%**:
- 31.4% at 7.5%;
- 16.0% at the GoC 3.3% fiscal-cost rate.

CMHC committed C$2.9bn to more than 120,000 loans by the close on 2025-10-01, giving about C$0.77bn subsidy at 26.4%.

## 7. Other loans

- **Alberta Orphan Well Association (C$200m, 2020):** repayable. Terms are not public, so a 15.5% placeholder is used (**verify**).
- **NRCan Clean Fuels Fund / Energy Innovation Program repayable streams:** not separated in the registry. Kept at 100% (an upper bound).

## Sources

- G&C registry API: https://open.canada.ca/data/en/api/3/action/datastore_search?resource_id=1d15a62f-5656-49ad-8c88-f40ce689d831
- Public Accounts transfer payments: https://open.canada.ca/data/en/dataset/69bdc3eb-e919-4854-bc52-a435a3e19092
- CIB Annual Report 2024-25: https://cdn.cib-bic.ca/files/documents/reports/en/CIB-2024-25-Annual-Report.pdf
- CGF Annual Report 2025: https://medias.cgf-fcc.ca/images/cgf-2025-annual-report.pdf
- CGF Annual Report 2024: https://medias.cgf-fcc.ca/images/CGF-2024-annual-report.pdf
- Annual Financial Report 2024-25: https://www.canada.ca/en/department-finance/services/publications/annual-financial-report/2025.html
- PBO Trans Mountain 2024: https://www.pbo-dpb.ca/en/publications/RP-2425-021-S
- MIT CEEPR RC-2026-10 (methods appendix, Canada paragraph): local copy `scratchpad/ceepr/paper.txt`
