# South Africa subsidy-value ledger: summary

- **File:** `zaf_awards.csv`, 91 rows, with the columns as briefed. The builder is `../zaf_tools/build_zaf.py` (`python -I build_zaf.py <zaf_dir>`); totals come from `../zaf_tools/tot.py`. Downloaded sources are in `dl/`: Budget Review Annexure B for the 2021-2026 editions, the full Budget Reviews for 2023-2026, and 2023 Annexure W3.
- **Scope:** national government only, in full ZAR at nominal prices, except two donor rows in USD.
- **Dating:** fiscal years run Apr-Mar and each row is dated at its FY end. Calendar 2018-2025 is therefore FY2017/18 (2018-03-31) through FY2024/25 (2025-03-31). FY2025/26 rows fall on 2026-03-31 and are listed separately as 2026 items.
- **Status counts:** awarded 46, consumer_relief 25, announced 11, binding 8, consumer_levy 1.
- **Rows dated 2026 or later:** 5 (excluded from the totals below):
  - Eskom debt relief 2025/26, R80bn, as two capital/interest rows
  - Eskom 2028/29 advance, R10bn
  - EV/hydrogen vehicle allowance, R500m estimate for 2026/27
  - Necsa Multi-Purpose Reactor (BFI)
- **Memo rows:** 20 rows have no amount (see Gaps).

## Face value, awarded and binding, dated 2018-2025 (ZAR bn)

| Block | Rows | Face R bn | Proposed ratio | Subsidy R bn |
|---|---|---|---|---|
| Eskom equity injections 2019/20-2022/23 (49 / 56 / 31.7 / 21.9; verify) | 4 | 158.6 | 1.0 | 158.6 |
| Eskom debt relief 2023/24 (76) and 2024/25 (64); capital about 92.6, interest about 47.4 | 4 | 140.0 | 1.0 | 140.0 |
| APDP/MIDP customs duty forgone (general automotive), FY17/18-23/24 | 7 | 238.4 | 1.0 | 238.4 |
| Diesel refund (fossil, primary sectors), FY17/18-23/24 | 7 | 45.9 | 1.0 | 45.9 |
| s12BA enhanced renewable deduction (ex-ante 2023 Budget estimate) | 1 | 5.0 | 1.0 | 5.0 |
| s6C rooftop-solar credit (ex-ante estimate) | 1 | 4.0 | 1.0 | 4.0 |
| s12L energy-efficiency allowance, FY17/18-23/24 | 7 | 3.4 | 1.0 | 3.4 |
| s12I strategic industrial projects (general industry), FY17/18-21/22 | 5 | 0.9 | 1.0 | 0.9 |
| CEF guarantee | 1 | 3.4 | 0.05 | 0.2 |
| Eskom guarantee framework (exposure about R338bn, cap R350bn) | 1 | 350.0 | memo (see ratios) | 0 (already in debt relief) |
| APDP EV share | 1 | 0 | – | 0 |

- **All blocks:** excluding the Eskom guarantee face value, face value is **R599.6bn** and subsidy is about **R596.4bn**.
- **Energy and minerals proper:** excluding APDP (general transport) and the diesel refund, face value is about **R315bn**. Of this, **R298.6bn (95%) is Eskom** support.
- **Clean-energy tax lines:** 12BA + 6C + 12L ≈ R12.4bn, of which R9bn is ex-ante.

**Tax expenditure by fiscal year (R million):**

| Line | 17/18 | 18/19 | 19/20 | 20/21 | 21/22 | 22/23 | 23/24 |
|---|---|---|---|---|---|---|---|
| 12L | 611 | 1,934 | 181 | 130 | 274 | 277 | 18* |
| 12I | 563 | 337 | 16 | 2 | 0 | – | – |
| APDP | 28,754 | 31,250 | 34,107 | 26,189 | 34,165 | 42,738 | 41,198 |
| Diesel refund | 3,025 | 5,846 | 8,767 | 7,090 | 7,347 | 6,508 | 7,280 |

\* incomplete assessments; will be revised. FY2024/25 is not yet in any TES (2027 Budget).

## Not counted (recorded)
- **consumer_relief:**
  - VAT zero-rating of petrol, diesel and paraffin: R216.8bn over FY17/18-23/24 (paraffin alone R10.8bn).
  - 2022 fuel-levy relief: R10.5bn.
  - Fuel-levy freezes 2022-2025: no amount.
  - FBE via the LGES: no amount.
  - Municipal Debt Relief: no amount.
- **consumer_levy:** REIPPPP and other IPP purchases, paid through Eskom tariffs.
- **announced/ceilings:**
  - Energy Bounce Back envelope: R10bn.
  - AIS new-energy-vehicle allocation: R728.8m.
  - IDC-DMRE exploration fund: R400m.
  - PetroSA recapitalisation, Land Bank, ECIC (foreign) and NTCSA transmission (note).
  - JET-IP: USD 8.5bn, donor cost.
- **Donor/foreign cost:** JET-IP; World Bank Komati, USD 497m; DBSA EGIP, which is GCF-funded.

## Gaps (verify next)
1. **Eskom equity amounts.** The 2019/20-2022/23 figures come from Budget announcements; check them against ENE Vote Public Enterprises outcomes and Eskom integrated reports. The capital/interest split per year is estimated.
2. **12BA and 6C outturns.** No SARS or Treasury outturn has been published, and the ledger uses ex-ante estimates. The standard s12B allowance, 12U and carbon-tax allowances are not costed in the TES.
3. **INEP and EEDSM by year.** The Budget Review tables did not extract cleanly; get the figures from the DoRA schedules or ENE.
4. **Energy Bounce Back uptake.** Loans guaranteed and claims are unknown.
5. **AIS disbursements by year.** Also unknown: the EV share of APDP (set to 0), and the NEV allocation spend.
6. **IDC, DBSA and Land Bank energy portfolios.** Annual approvals, terms and equity stakes are missing (IDC annual reports).
7. **RD&D budget lines.** DSI HySA, SANEDI, CSIR energy, Mintek and Necsa transfers: amounts not extracted (memo rows).
8. **PetroSA/CEF.** No budget recapitalisation was found. The guarantee year-mapping is uncertain.
9. **Provinces and municipalities.** Not counted, by design (e.g. Western Cape and City of Cape Town small-scale embedded generation programmes).

## Sources
- National Treasury Budget Review Annexure B (Tax Expenditure Statement), editions 2021, 2022, 2023, 2024, 2025 (March) and 2026: https://www.treasury.gov.za/documents/National%20Budget/<year>/review/Annexure%20B.pdf
- National Treasury Budget Review 2023, 2024, 2025 (May) and 2026, full PDFs: Eskom debt relief, fuel-levy relief, EV allowance, AIS NEV allocation, Bounce Back scheme, guarantees, BFI.
- 2023 Budget Review Annexure W3 (Eskom debt-relief terms): https://www.treasury.gov.za/documents/National%20Budget/2023/review/Annexure%20W3.pdf
- SARS solar tax rebate pages, and the 2023 Budget coverage of the R9bn renewable incentives (Engineering News).
