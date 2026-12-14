# China: below-market ratio evidence (loans, relending, guidance-fund equity, SOE injections)

The method follows CEEPR RC-2026-10. Loans, guarantees and equity count only at their below-market element. For China,
CEEPR takes loans as the gap between a firm's reported borrowing cost and a benchmark for comparable firms, and equity as the
shortfall of state-backed firms' return on capital against a global sector benchmark (see the QC rows in `chn_awards.csv`).
China publishes no policy-cost or subsidy-element accounts for its policy banks, unlike Japan's MOF policy-cost analysis or
Australia's EFA valuation adjustments. Every ratio below is therefore derived from pricing evidence. Treat them as proposals
and mark them "verify".

## 1. PBOC Carbon Emission Reduction Facility (CERF, 碳减排支持工具)

**Terms**
- Started Nov 2021.
- One-year relending at 1.75%, rolled up to twice.
- Covers 60% of the principal of each qualifying loan.
- Banks lend first and borrow afterwards.
- Banks must price the underlying loans at about the LPR.
- The rate was cut to 1.50% in May 2025 and to 1.25% in Jan 2026.
- Annual operations are capped at 8,000 yi.

**Market comparison:** the 1-year MLF rate was 2.95% at launch, 2.75% in 2022, 2.50% in 2023 and 2.0% in 2024. 1-year AAA
bank NCDs traded at about 2.3-2.7% in 2021-23 and 1.7-2.0% in 2024-25. The funding concession is therefore about 0.5-1.2
percentage points a year on the relending balance. Measured against the underlying loan principal it is about 0.3-0.7 pp,
because the facility covers only 60%.

**Who gets it:** the requirement to lend at the LPR means part of the concession should reach borrowers. Banks keep part of
it as margin, and the share is not observable.

**Proposed ratio:** 1.0% of the year-end relending balance per year (range 0.5-1.2%), applied to each year's stock row. The
CERF rows are balances, not new lending. At 1.0%, the 2021-2024 balances (855 + 3,097 + 5,410 + 5,351 yi) give about
**147 yi (14.7 bn CNY)**. This is an upper-bound reading for borrowers.

## 2. PBOC special relending for clean and efficient coal use (2021-2023)

**Terms:** 1.75% one-year relending covering 100% of loan principal. The quota was 2,000 yi plus 1,000 yi added in May 2022.
The facility ended at end-2023.

**Proposed ratio:** 1.0% per year on the outstanding balance (range 0.75-1.2%), on the same funding-gap logic as the CERF.
The balances were not retrieved (verify in the Q4-2022 and Q4-2023 Monetary Policy Reports), so the row has no amount. This
is fossil producer support.

## 3. China Development Bank (domestic energy lending)

**Evidence (CDB 2024 annual report)**
- Interest income on loans: 533.8 bn CNY in 2024 and 555.4 bn in 2023.
- Gross loans: 14.69 trn at end-2024 and 14.24 trn at end-2023.
- Implied 2024 average loan yield: about **3.69%**. For 2023, using an estimated 2022 balance, it was about 3.9-4.0%.

**Market comparison:** the 1-year LPR was 3.45% falling to 3.10% in 2024, and the 5-year LPR 4.20% falling to 3.60%. The
PBOC weighted-average rate on new corporate loans was roughly 3.7-3.9% in 2024 and about 3.4% in Dec 2024.

**Reading:** CDB's yield sits at or above market corporate rates. CDB benefits from quasi-sovereign funding at about 2.0-2.5%
on its bonds, but keeps that advantage as spread rather than passing it to borrowers on average. Project-level concessions
exist (longer tenors, grace periods), but the price gap on the portfolio is about zero.

**Proposed ratio:** **0%** for portfolio-level rows, with a 0.5% sensitivity. For named concessional programmes with
documented sub-LPR pricing, use bespoke estimates.

## 4. Export-Import Bank of China

**Domestic and green credit:** priced near commercial terms. The green credit balance was 6,569.68 yi at end-2024. Proposed
ratio **0-1%**, central 0.5%.

**Overseas concessional instruments**
- "Chinese government concessional loans" (援外优惠贷款) carry about a 2% fixed rate, 15-20 years and a 5-7 year grace
  period. MOF covers the interest gap from the foreign-aid budget.
- At a 5-6% discount rate, the grant element is about 25-35%.
- "Preferential export buyer's credits" (优惠出口买方信贷) are USD loans priced near commercial levels: about 0-5%.

**Overseas proposal (CGEF rows):** **10%** blended (range 5-25%), because most CGEF energy volume was large CDB or
buyer's-credit lending rather than concessional loans. Flag these rows foreign. Two of the three 2023 CEXIM loans were
concessional, so 2023 could take 20%.

## 5. Agricultural Development Bank green lending

No energy-specific series was compiled. ADBC green loans are mostly water conservancy and forestry. If added, use 0%
(market-priced).

## 6. Government guidance funds (equity)

This covers the National Manufacturing Transformation and Upgrading Fund (MOF 22.5 bn CNY), the National Green Development
Fund (MOF 10 bn CNY) and provincial NEV and battery funds.

**Terms:**
- State LPs commonly accept capped or subordinated returns: profit concessions (让利) to private LPs, buy-back options at
  principal plus a deposit-like rate, and first-loss tranches.
- The policy objective explicitly ranks above return.
- CEEPR's China method values equity at the shortfall against a benchmark return.

**Evidence of returns:** national guidance funds rarely disclose IRRs. Hefei's NIO stake (devolved) gained in value. Many
provincial funds report low realised returns.

**Proposed ratio:** **15%** of paid-in central subscriptions (range 0-30%). At 15%, the two national funds give 4.9 bn CNY
on face value (verify paid-in amounts and the energy share first).

## 7. Central SOE capital injections (state capital operating budget)

**Face values:** 610.42 yi (2024) and 656.05 yi (2023), all sectors. The energy share is not itemised, so these rows are
memo rows and not counted.

**Benchmark:** central energy SOEs (generators, grids, coal groups) earned ROE of about 4-8% in 2018-2025, against a cost of
equity of about 8-10% for listed Chinese utilities and miners.

**Proposed ratio:** **40%** of the injection face value once an energy share is set (range 25-60%). This is the PV of a
perpetual 3-4 pp return shortfall on 8-10% required equity.

**Link to CEEPR:** CEEPR's equity estimate is much larger in scope (45.7 bn USD for EVs alone, 65% of China's EV subsidies)
because it applies the return shortfall to the whole state-backed capital stock of carmakers, not just new injections. We do
not replicate that firm-level estimate here.

## 8. Settlement-company financing of renewable arrears (2022-)

The grid-owned settlement companies borrow from banks and repay from the surcharge. If the borrowing is at preferential
policy-bank rates, the concession is small, about 0.3-0.5 pp. Electricity consumers bear it, so it stays **consumer_levy**
and is not counted.

## Summary table

| Instrument | Rows | Proposed ratio | Range | Basis |
|---|---|---|---|---|
| PBOC CERF (stock, per year) | 5 | 1.0% of balance/yr | 0.5-1.2% | 1.75% relending vs 2.0-2.95% MLF / NCD |
| PBOC coal relending (stock, per year) | 1 | 1.0% of balance/yr | 0.75-1.2% | same; 100% coverage |
| CDB domestic | 1 | 0% | 0-0.5% | 2024 loan yield 3.69% at or above market corporate rate |
| CEXIM domestic/green | 1 | 0.5% | 0-1% | near-commercial pricing |
| CDB/CEXIM overseas (CGEF) | 6 | 10% | 5-25% | mix of 2% concessional loans and near-commercial credits |
| National guidance funds (MOF stakes) | 2 | 15% | 0-30% | capped/subordinated state LP returns |
| Central SOE capital injections | 2 (memo) | 40% | 25-60% | ROE 4-8% vs cost of equity 8-10% |
