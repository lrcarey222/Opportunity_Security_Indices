# EU level: subsidy-ratio evidence (CEEPR RC-2026-10)

Under CEEPR, grants count at 100% of face value and production-contingent schemes (European Hydrogen Bank) count at the amounts paid. Loans, guarantees and equity count only at their below-market element. `eu_awards.csv` records **face values** for loans, guarantees and equity. This note gives the evidence for choosing a ratio for each. "Verify" marks figures not confirmed against a primary document.

## 1. What CEEPR itself does for EU instruments

The CEEPR report (scratchpad `ceepr/paper.txt`, region notes for Europe) says:

- **EIB loans backed by InvestEU: 40% of the signed amount.** CEEPR uses InvestEU's statutory provisioning rate as "a proxy for a portfolio-wide concessionality average". Its worked example is the EIB loan to Verkor: USD 360m with USD 145m of subsidy, or about 40 cents per dollar lent.
- **EIB wind power package: about USD 1.3bn of subsidy in 2024.** This is consistent with 40% x EUR 1bn bank-guarantee portfolio x 3 deals signed in 2024 (Deutsche Bank, Intesa Sanpaolo, Commerzbank). In other words, CEEPR applied 40% to the guarantee portfolio the counter-guarantee enables (EUR 1bn per deal), not to the EUR 500m counter-guarantee itself.
- **RRF:** CEEPR keeps RRF-financed national programmes **national**, because member states report them and do not report the EU-reimbursed share. To stay consistent with CEEPR, the RRF rows here are best treated as a memo (see `eu_summary.md`).
- CEEPR does not publish a ratio for non-InvestEU EIB own-resource lending.

## 2. EIB senior lending without an InvestEU guarantee (blocks J, M, N)

**How the EIB prices.** The EIB lends on a non-profit basis (Art. 309 TFEU; EIB Statute Art. 17). Loan rates are its AAA cost of funds plus a margin covering administrative costs and credit risk, not a market rate. Tenors run to 20-30 years, which commercial banks rarely offer, and the EIB usually finances up to 50% of project cost.

**Funding advantage.** EIB EUR benchmarks (EARNs and Climate Awareness Bonds) price close to mid-swaps and roughly in line with or slightly above Bunds/KfW. BBB-rated European utilities pay about 100-150 bp over swaps on 10-year paper, and single-A borrowers about 60-100 bp. These are typical 2019-2025 levels, not a sourced series: verify against Bloomberg/IBoxx if needed.

**Official benchmark: the Commission Reference Rate Communication (2008/C 14/02).** The aid element of a State loan is the gap between its rate and base rate + margin. The margin depends on the borrower's rating and collateral:

| Borrower | Margin |
|---|---|
| Strong/good rating, normal collateral | 60-100 bp |
| Satisfactory (BBB) | 220 bp |
| Weak (BB/B) | 400-650 bp |
| Bad, low collateral | up to 1,000 bp |

**Grant equivalent for typical EIB borrowers.** Energy loans in Table D go mostly to investment-grade utilities, TSOs and DSOs. Against the reference-rate margin, the EIB's price advantage is about 0.4-1.2 percentage points a year. Over a 10-12 year average life, discounted at 3-4%, that gives a grant equivalent of about **3-10% of face value**.

**Cross-check against national ledgers.** The DEU ledger (`deu/deu_ratios.md`) reads aid elements from TAM:
- KfW Investitionskredit Nachhaltige Mobilitat: 6.4%;
- federal guarantees: 4.9%;
- L-Bank loans: 2.4-6.0%.

The ITA ledger shows SACE guarantees at 0-3%. EIB pricing for investment-grade borrowers sits in the same range.

**Suggested ratio for EIB energy programme-year rows (J): 5% (range 3-10%).** Apply it to the face values in `max_amount`.

**Gas lending (fossil) carries the same 5%.** That covers the 2018-2021 gas transmission and distribution rows and TANAP (EUR 932m, Turkey, 2018). TAP and TANAP were Southern Gas Corridor projects, priced like other EIB senior loans (verify).

## 3. EIB loans to high-risk clean-tech manufacturers (block M)

These borrowers are pre-revenue or early-revenue firms: Northvolt (2018 demonstration line, 2020 Ett, 2024 expansion) and Verkor (2024, InvestEU). Their reference-rate margin would be 400-1,000 bp. EIB pricing on such loans is not published.

- **Ex-ante.** CEEPR's 40% for Verkor (InvestEU) is the best comparable. Without InvestEU (Northvolt 2018 and 2020), the reference-rate gap gives roughly **15-30%** for an 8-10 year loan at a 3-5 pp rate advantage (verify).
- **Ex-post, Northvolt.** Northvolt filed for Chapter 11 (Nov 2024) and Swedish bankruptcy (Mar 2025). The EIB's exposure was about EUR 1.3bn (EUR 52.5m + EUR 319m + EUR 942.6m). Part of the 2024 loan carried an EKN (Swedish export credit agency) guarantee, so the national share of the loss sits in Sweden, not the EU (verify share). Recovery from the Lyten asset sale is unknown. The DEU ledger used 75% for KfW's Northvolt convertible.

**Suggested ratios:**
- Verkor: 40% (CEEPR).
- Northvolt 2018 and 2020: 25% ex-ante, up to 75-100% ex-post (verify recovery).
- Northvolt 2024: 25% ex-ante, applied to the non-EKN-covered share.

## 4. InvestEU guarantee and InvestEU-backed EIB/EIF operations (block K and part of J)

- **Statutory facts.** The InvestEU EU guarantee is EUR 26.2bn, provisioned at **40%** (about EUR 10.5bn) from the EU budget under Regulation (EU) 2021/523. The Investment Committee had approved EUR 29.7bn of maximum EU guarantee and 412 operations by July 2026 (InvestEU key figures, all windows). By 28 Feb 2025, signed InvestEU operations totalled EUR 41.0bn (Council WK 7604/2025).
- **Wind counter-guarantees (EUR 500m each, five banks, 2024-25).** Two ways to value them:
  - CEEPR-consistent: 40% x EUR 1bn portfolio = **EUR 400m per deal**, or 80% of the counter-guarantee face value. This is a high-end proxy.
  - Fee-based: a counter-guarantee priced below the market guarantee fee by about 50-100 bp a year over a 3-5 year bond life gives **2-5%** of the guaranteed amount (verify; fee not published).
  - **Suggestion:** use the CEEPR approach for cross-country comparability with the CEEPR totals. Report the fee-based value as a sensitivity.
- **Overlap.** InvestEU-backed EIB loans already sit inside the EIB programme-year rows (J), and InvestEU is not a separate row. To use CEEPR's 40% for the InvestEU-backed part, the InvestEU share of EIB energy signatures is needed (gap: not published by year). From 2022 onward, a 20-30% share is plausible (verify).

## 5. Equity and venture debt (block L)

- **EIC Fund** (EUR 2bn signed in total; energy and climate share estimated at EUR 0.5bn). The fund invests at the same terms as private co-investors (pari passu) but takes early, high-risk tickets that private VCs avoid. Before any portfolio write-downs, the below-market element is the expected-return shortfall against a VC hurdle of about 20-25%. Suggested **10% (range 0-30%)** (assumption; verify against EIC Fund annual accounts and write-downs).
- **Innovation Fund blending via EIB** (EUR 320m committed, EUR 100m paid by June 2025). This is first-loss or venture-debt style, so suggest **40%**, the same InvestEU provisioning proxy.
- **EIB venture debt** (InnovFin / EGFF, warrants attached) is priced close to market for its risk class. Suggest 10-20% if any individual rows are added later.

## 6. Production-contingent: European Hydrogen Bank (block C)

The fixed premium (EUR/kg) is paid only on certified production for 10 years. No winning project was producing by end-2025, so **amounts paid are 0 for 2018-2025** (verify with CINEA). Face values (EUR 694.5m pilot, EUR 270.6m second auction) are ceilings and are excluded under CEEPR.

## 7. Summary of suggested ratios

| Block / instrument | Face value 2018-25 (EUR m) | Ratio (central, range) | Subsidy value (central, EUR m) |
|---|---|---|---|
| J EIB energy loans, EU (2018-23 Table D; 2024 all-region; 2025 Group energy security) | 100,327 | 5% (3-10%) | 5,016 |
| J EIB critical raw materials 2025 | 1,200 | 5-40% (InvestEU share unknown); central 10% | 120 |
| J EIB energy outside EU 2023 | 1,393 | 5% | 70 |
| M Northvolt (3 loans) | 1,314 | 25% ex-ante (ex-post up to 75-100%) | 329 |
| M Verkor (InvestEU) | 270 | 40% (CEEPR) | 108 |
| K Wind counter-guarantees | 2,500 (EUR 5bn portfolios) | CEEPR 40% of portfolio; fee method 2-5% | 2,000 (CEEPR) / 75 (fee) |
| L EIC Fund equity (energy share, estimate) | 500 | 10% (0-30%) | 50 |
| L IF blending (paid) | 100 | 40% | 40 |
| N TANAP (fossil) | 932 | 5% | 47 |
| C Hydrogen Bank | 965 (ceilings) | paid only | 0 |

**Sources**
- CEEPR RC-2026-10 (scratchpad `ceepr/paper.txt`, p.4 and p.13).
- Commission Communication 2008/C 14/02 on reference and discount rates.
- Regulation (EU) 2021/523 (InvestEU), Art. 4 provisioning rate.
- EIB Statute.
- ECA SR 11/2026 (Innovation Fund), Annex II.
- EIB press releases cited in `eu_awards.csv`.
- National ledgers' ratio notes (`deu/deu_ratios.md`, `ita/ita_ratios.md`, `fra/fra_ratios.md`).
