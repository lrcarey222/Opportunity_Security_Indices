# Italy ledger: subsidy-ratio evidence

Under CEEPR RC-2026-10, loans, guarantees and equity count only at their below-market element. This note collects what Italian sources say about that element, and suggests a central ratio and a range for each instrument. `ita_awards.csv` records **face values** throughout, except where TAM publishes an aid element (two loan rows: the max_amount is the aid element and the nominal is in notes). "Verify" marks figures not checked against a primary document.

## 1. SACE Garanzia Green (Green New Deal guarantees)

| Evidence | Value | Source |
|---|---|---|
| Guarantees issued/perfected in 2024 | EUR 1,479M (EUR 1,864M financed) | Corte dei conti, SACE 2024 report (Doc. XXXV n. 3), section 7 |
| Green portfolio, stock at 31/12/2024 (SACE + MEF) | EUR 5.9bn | same, note 20 |
| Premium commissions on Green business in 2024 | EUR 27.3M | same, item viii |
| Implied average premium | about 0.46% a year on the stock (27.3 / 5,900) | derived |
| Risk split | SACE 20% / MEF 80% (counter-guarantee) | Corte dei conti SACE reports |
| EU State aid treatment | Garanzia Green does not appear in TAM. SACE's Temporary Framework guarantees do appear, booked at aid = nominal. Green operations are run as market-conform. | TAM pull (this ledger) |

**Reading.** The State takes about 0.46% a year on a portfolio that covers up to 80% of loans to mostly investment-grade or near-IG Italian corporates. Bank guarantee or CDS pricing for comparable Italian mid-caps is plausibly 0.6-1.2% a year (comparator not sourced: verify). Over a 5-6 year average tenor, that gap gives a grant equivalent of roughly **0-3% of face value**.
**Suggested ratio:** 0% central (market-conform, as SACE and MEF claim), with a sensitivity of 2-3%. Applied to 2021-24 issuance of ~EUR 9.9bn, that is EUR 0-0.3bn.

## 2. SACE export credit (energy projects abroad; foreign_asset TRUE)
- Premiums follow the OECD Arrangement minimum premium rates, and 90% of Export & Strategic risk is co-insured by MEF (MEF plafond EUR 60bn). The Arrangement is designed to rule out a below-market element, so the **suggested ratio is ~0%**. These rows are flagged foreign and can be dropped from domestic totals.
- The rows are Mozambique LNG (~USD 950M, 2020), Sakarya Phase II (USD 715M, 2024) and Mexicali Oriente (USD 527M, 2024), all fossil. The Amur GCC share is unpublished. **Verify all four.**

## 3. Invitalia / MIMIT subsidised loans (contratti di sviluppo, PNRR CISAF)
TAM aid elements where both nominal and aid amount are published:

| Beneficiary | Scheme | Nominal (EUR M) | Aid element (EUR M) | Ratio |
|---|---|---|---|---|
| Italian Green Factory (PV components) | Contratto di sviluppo SA.118553, 22/09/2025 | 37.65 | 5.07 | 13.5% |
| Eni Storage Systems (batteries) | RRF-CISAF SA.120488, 13/04/2026 | 99.30 | 13.36 | 13.5% |
| Salumeria di Monte San Savino (control, non-energy) | RRF agro CdS SA.107569, 29/07/2025 | 10.64 | 1.74 | 16.3% |

- **Mechanism.** CdS subsidised loans carry a rate equal to 20% of the EU reference rate, over 10-15 years (verify). At a 3.1% reference rate the loan pays 0.62%. Over 10 years that gives a 12.2% grant equivalent; at 4.1% it gives 16.5%. That is consistent with TAM's 13.5%.
- **Warning.** Many Italian TAM loan entries report aid = nominal: COVID Invitalia "underwritten loans", CDP SA.57612 loans, and some CdS repayable advances (EMINA, Acropolis, De Cecco). This is a reporting convention, not a 100% subsidy. Do not use those entries for ratios.
- **Suggested ratio for CdS/CISAF loans: 13.5%** (range 12-17%).

## 4. CDP concessional funds (Fondo Kyoto, FNEE, FRI)
- Fondo Kyoto and FNEE lend at about 0.25% (verify). Against a market or reference rate of 4-5% over 10-15 years, the grant equivalent is **18-29%** (computed: 0.25% vs 4.0% over 10y = 17.8%; vs 5.0% over 15y = 29.4%).
- No award-level TAM entries were found for these funds in the >=EUR 1M pulls, so the ledger carries them only as notes in the summary (no rows).

## 5. Acciaierie d'Italia (ex-Ilva)

| Instrument | Terms | EU assessment | Suggested ratio |
|---|---|---|---|
| Bridge loan EUR 320M (24 Apr 2024) + EUR 100M (2025) | 11.6% a year | EC comfort letter, Jul 2024; government says it is not aid | **0%** |
| State loan up to EUR 200M (DL 92/2025) | "market rate", 5-year maximum | not notified | 0% central. Company in extraordinary administration, so recovery risk is high (verify). |
| ILVA loan EUR 149M (2026) and rescue loan ceiling EUR 390.8M (EC C(2026) 891, SA.121569) | reference 2.19% + 400 bp = 6.19%; 6-month tenor | approved as rescue aid | Against an 11.6% "market" comparator (the 2024 bridge rate): 5.4 pp a year, about **2.7% of principal per 6-month tenor**. Higher if rolled over. |
| Invitalia shareholder loan EUR 680M (Feb 2023), convertible | terms unpublished | not notified | Unknown. 0% if lent at market terms. If written off in the extraordinary administration, the effective subsidy approaches 100%. **Verify the outcome.** |
| Invitalia equity EUR 400M (Apr 2021) | 38% stake, 50% voting rights | not notified (MEO not assessed) | 0% central. Most of the value was likely lost by 2024 (verify). |
| Pre-2018 benchmark | 2015 State-guaranteed EUR 400M loans and the 2016 EUR 300M loan at Euribor+300 bp | EC Decision (EU) 2018/1498 found aid. Guarantee aid was measured at a 3.12% premium shortfall. | Shows the EC's method for ADI-type instruments |

## 6. Other equity
- Ansaldo Energia (CDP Equity, 2023 recapitalisation, EUR 400-580M), the Green Transition Fund (EUR 250M) and Invitalia's 49% of Italian Green Factory (2026): no below-market evidence was found. **Suggested ratio 0%**, consistent with how the France and Germany ledgers treat State-shareholder equity.

## 7. What changes in the counted total
Applying these ratios to the 2018-25 counted rows takes off:

| Rows | Face value | Ratio | Subsidy value |
|---|---|---|---|
| SACE Green guarantees | EUR 9.88bn | 0% | 0 |
| SACE export credit (foreign) | EUR 2.0bn | 0% | 0 |
| Equity | EUR 1.23bn | 0% | 0 |
| ADI loans | EUR 0.62bn | 0% | 0 |
| ADI convertible | EUR 0.68bn | unresolved | not valued |

About **EUR 13.7bn** of face value would fall to near zero, apart from the unresolved ADI convertible.
