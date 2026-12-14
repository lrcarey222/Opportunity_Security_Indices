# Saudi Arabia subsidy-value ledger: summary

## The file

- **`sau_awards.csv`** has 65 rows, with the columns as briefed.
- **Builder:** `..\sau_tools\build_sau.py`. Run it from the scratchpad folder with `python -I sau_tools/build_sau.py sau`. Totals come from `python -I sau_tools/totals_sau.py sau/sau_awards.csv`. Downloaded sources are in `sau/dl/`.
- **Units and scope:** amounts are in full SAR, nominal. Rows are in USD where the instrument is denominated in USD: the Lucid equity and DDTL, the NIF tranche, the NEOM equity, Manara and the Hyundai JV. The SAR is pegged at 3.75 per USD.
- **Entities covered:** central government and its funds (MoF, MISA, MIM, SIDF, NDF/NIF, PIF). SEC and Aramco appear where the government pays or recapitalises them.
- **Status counts:**

  | Status | Rows |
  |---|---|
  | awarded | 33 |
  | consumer_relief | 19 |
  | binding | 7 |
  | announced | 4 |
  | conditional | 2 |

- **Instrument counts:** equity 19, loan 15, production_payment 12, grant 9, other 8, tax_credit 2.
- **Foreign assets:** 14 rows are flagged TRUE: Lucid (a US company, with its AMP-2 plant in KSA), Manara/Vale Base Metals, and Saudi EXIM.
- **2026 items: 3 rows, outside the totals below.**
  - Lucid Series C preferred, USD 550 m (April 2026).
  - Lucid DDTL commitment increases of USD 2.25 bn, with USD 2.1 bn drawn April-October 2026.
  - Memo: the SIDF Lucid loan is still undrawn at 30 Sep 2026.
- **Pre-2018 context row: 1.** These are the SEC interest-free government loans of 2010-2014. They were folded into the 2020 Mudaraba instrument.
- **Memo rows with no amount: 21** (listed under Gaps).
- **Programme-year rows** use award_date YYYY-12-31, and each row's notes say so. The two Citizen's Account rows are cumulative periods dated at the period end (May 2021, May 2024).

## Face value counted, 2018-2025 (status awarded or binding)

| Block | Rows | Face | Subsidy at proposed ratios (sau_ratios.md) |
|---|---|---|---|
| **SEC recapitalisation (fossil-dominated power):** Mudaraba conversion 2020 (SAR 167.92 bn) and 2025 settlement (SAR 5.687 bn) | 2 | SAR 173.61 bn | SAR 9.05 bn |
| **Green hydrogen (NGHC):** SIDF tranche | 1 | SAR 4.69 bn | SAR 1.41 bn |
| **Green hydrogen (NGHC):** NIF tranche (USD 1.5 bn) and NEOM equity (USD 0.77 bn, derived) | 2 | USD 2.27 bn | USD 0.15 bn |
| **Power developer:** PIF share of the ACWA Power 2025 rights issue (derived) | 1 | SAR 3.14 bn | 0 |
| **SIDF energy (2022) and mining (2022, 2024) approvals** | 3 | SAR 0.59 bn | SAR 0.18 bn |
| **EV, Lucid:** MISA capex grants 2022-23 | 2 | SAR 0.73 bn | SAR 0.73 bn |
| **EV, Lucid:** PIF/Ayar equity 2018-2025 | 8 | USD 7.53 bn | 0 (sensitivity: USD 1.6 bn) |
| **EV, Lucid:** DDTL commitments 2024-25 | 2 | USD 1.98 bn | USD 0.40 bn |
| **EV, Hyundai CKD JV:** PIF 70% (derived) | 1 | USD 0.35 bn | 0 |
| **Critical minerals:** Manara 10% of Vale Base Metals | 1 | USD 2.50 bn | 0 |
| **Total SAR** | 9 | **SAR 182.76 bn** | **SAR ~11.4 bn** |
| **Total USD** | 14 | **USD 14.63 bn** | **USD ~0.55 bn** |

- **Combined:** about SAR 237.6 bn face, and about SAR 13.4 bn subsidy at the proposed ratios.
- **Excluding the SEC recapitalisation:** SAR 9.15 bn plus USD 14.63 bn face, and about SAR 4.4 bn subsidy.
- **Excluded from totals:**
  - **Lucid SIDF loan:** SAR 5.19 bn, `conditional`, never drawn.
  - **Ceilings and announcements (`announced`):** EEP exploration incentives (SAR 685 m), the Standard Incentives Program (SAR 10 bn), and the government's Lucid EV purchase agreement.
  - **SIDF 2024 engineering-industries approvals:** SAR 9.19 bn in 25 loans. This is a lead only: it probably includes an unnamed large automotive loan.

## Noted, not counted (consumer_relief)

| Item | Period | Amount |
|---|---|---|
| **Aramco price equalization:** government compensation for regulated domestic prices of liquids, LPG, crude for power and other products | 2018-2025 | **SAR 1,271.3 bn** |
| SEC balancing account: 9M-2022 SAR 2.3 bn, 9M-2023 SAR 1.3 bn, 2024 ~SAR 10.6 bn (derived from Fitch) | partial | SAR 14.2 bn |
| Citizen's Account cash transfers: energy component not separable | Dec 2017-May 2024 | SAR 202 bn |
| IMF total fossil-fuel subsidies, explicit + implicit, not comparable | 2022 | USD 253 bn |

- **Aramco equalization by year (SAR bn):**

  | 2018 | 2019 | 2020 | 2021 | 2022 | 2023 | 2024 | 2025 |
  |---|---|---|---|---|---|---|---|
  | 152.6 | 131.1 | 94.0 | 154.8 | 259.4 | 203.1 | 164.4 | 111.9 |

- **Memo rows without amounts:** the 2021 gasoline price cap (its cost is inside the equalization), regulated residential tariffs, regulated methane/ethane feedstock prices, and the IEA price-gap database.

### How fossil support is split

1. **Aramco is compensated, not left to bear the loss.** Under the 2017/2019 implementing regulations, the Government pays Aramco the gap between an equalization price and the regulated domestic price. Aramco books this as "other income related to sales", and it is settled by offset against Aramco's income tax and royalties. **So domestic price caps cost the budget, as forgone revenue, rather than Aramco.** This corrects the brief's premise.
   - The amount is taxable to Aramco, so the net fiscal cost is lower than the gross figure.
   - Aramco does not say which equalized prices go to which users, but it does split the amount into **upstream** (crude/gas sold at regulated prices) and **downstream** (refined products). 2024: SAR 55.0 bn upstream, SAR 109.4 bn downstream. 2025: SAR 40.3 bn upstream, SAR 71.6 bn downstream.
2. **Classification.** Because the payment's incidence is below-market prices to users (motorists, power and desalination plants, industry), the equalization is recorded as `consumer_relief`, instrument `production_payment`. That is noted, not counted. The SEC balancing account is treated the same way. Switching these rows to `awarded` would count every producer-compensation channel, which would add about SAR 1.3 trillion and swamp everything else.
3. **What is counted as producer support:** support not tied to user prices. That means the SEC Mudaraba recapitalisation and settlement, at their below-market element.
4. **Implicit industrial feedstock advantage.** Methane and ethane at about USD 1.75/MMBtu is recorded as a memo row (`consumer_relief`, no amount). It is not a budget outlay, and no official estimate exists.

## Gaps

- **SIDF sector splits:** energy and mining approvals for 2018-2021, 2023 and 2025 were not retrieved. The 2023 report is not downloadable (the site returns HTML). The SIDF loans to Ma'aden and renewables are not itemised.
- **PIF amounts not published:** equity in Ceer, EVIQ and the PIF-ACWA renewable IPPs (Sudair, Shuaibah, Rabigh, etc.).
- **Ma'aden:** no PIF injection was found for 2018-2025.
- **NIF/NDF:** no lending other than NGHC was itemised.
- **Saudi EXIM:** no energy split.
- **Tax expenditures:** none are published (SEZ 5% corporate tax rate, customs exemptions for industrial inputs).
- **RD&D:** KACST, KAUST, KAPSARC and RDIA energy budgets are not published, and Saudi Arabia does not report to the IEA RD&D database.
- **MIM programmes:** EEP award results are not found, and the geological survey budget was not retrieved.
- **SEC:**
  - Balancing account full-year 2019-2023 and 2025 figures are not retrieved.
  - The FY2020 statements could not be downloaded (ESMAP blocks automated download), so the SAR 8.75 bn fair-value figure comes from a secondary reading.
- **Lucid DDTL:** the interest rate is not disclosed in the 10-K/10-Q.
- **IEA price-gap estimates:** the database needs a login.
- **SAIBOR:** annual averages are approximate (verify against SAMA).
- **Demand side:** no national EV purchase incentive exists. The government Lucid fleet purchase is an offtake commitment, recorded as a memo.

## Sources (main)

- **Aramco:** FY2019, FY2024 and FY2025 full financial statements (aramco.com), and the ARA 2023 five-year table.
- **SEC:** FY2024 earnings release and Q3-2023 interim statements (se.com.sa). Mudaraba reporting via Zawya, Argaam and Mubasher. FY2020 statements (ESMAP RISE copy).
- **Lucid:** 10-K FY2024 and FY2025, and 10-Q Q3 2026 (sec.gov EDGAR). These cover the SIDF, MISA, Ayar and DDTL items.
- **SIDF:** Annual Report 2024 (sidf.gov.sa); 2022 approvals news release; Argaam on 2023.
- **NGHC:** ACWA Power financial-close release; IEA policy 28677 (NIF USD 1.5 bn, SIDF USD 1.25 bn).
- **PIF:** press releases (Lucid 2018, Ceer 2022, Hyundai JV 2023, EVIQ 2023); Argaam on the PIF 2024 annual report return.
- **Other:** Vale/Manara closing (mining.com); ACWA rights issue release; EEP (IEA policy 20089); SIP (Asharq Al-Awsat); 2021 gasoline cap (Argaam); IMF via Zawya; Citizen's Account via Arab News and Argaam.
