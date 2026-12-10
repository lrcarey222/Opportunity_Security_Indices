# Germany: subsidy-ratio evidence (CEEPR RC-2026-10)

Grants, tax benefits and `other` (coal compensation) count at 100%. Production-contingent contracts (Klimaschutzverträge, EEG transfers, H2Global) count at the amounts paid. Loans, guarantees, equity and the Northvolt convertible note count at their below-market element, as set out below. Items marked "verify" are not fully confirmed.

## 1. EU State Aid Transparency Award Module (TAM): aid element vs nominal

TAM gives both a nominal amount and an aid element only for loans and guarantees. Grants show the aid element alone. The data comes from Germany exports pulled 2026-11-30 (scratchpad `deu/dl/tam*`), non-COVID rows only.

| Measure (granting authority) | Rows | Nominal EUR m | Aid element EUR m | Ratio |
|---|---|---|---|---|
| Hydrogen core network amortisation-account soft loans, SA.113565 (BMWK) | 10 | 276.8 | 72.7 | **26.3%** (every row 26.2-26.4%) |
| KfW Investitionskredit Nachhaltige Mobilität (268) | 1 | 11.4 | 0.73 | 6.4% |
| Federal guarantees with parallel Land guarantees (BMWK) | 1 | 92.0 | 4.54 | 4.9% |
| L-Bank BW resource-efficiency / innovation loans (state) | 19 | 259 | 9.2 | 2.4-6.0% |
| Land guarantees, NRW recycling plants (state) | 3 | 67 | 4.7 | 6.1-7.9% |
| Landwirtschaftliche Rentenbank loans | 4 | 57 | 0.55 | 0.7-1.2% |
| Repayable development loans to civil aircraft suppliers (BMWK) | 1 | 94.8 | 14.8 | 15.6% |
| Condor restructuring soft loan (rescue) | 1 | 570 | 321 | 56% (rescue aid, not comparable) |

**Ledger rule:** the H2 core-network loans use **26.3%**. Ordinary federal or KfW promotional loans and guarantees on GBER terms fall in the 3-7% range.

## 2. KfW promotional loans: interest subsidy

- KfW energy programmes in TAM report only an aid element, with no nominal amount, so TAM gives no ratio for them. These programmes are 270 Erneuerbare Energien, 292 and 293 Klimaschutzoffensive, Energieeffizienzprogramm, and the BEG credit lines. In 2018-26, aid elements of at least EUR 10m per entry total about EUR 92m (293), EUR 157m (Energieeffizient Bauen/Sanieren) and EUR 32m (292).
- **BEG and earlier building programmes.** The federal cash in these programmes is the grant and repayment-bonus (Tilgungszuschuss) component paid from the KTF (title 893 10). It is already counted in full in the BEG programme-year rows. The KfW loan itself is refinanced at KfW's federally guaranteed funding cost (KfW Law §1a), and its below-market element is not published.
- **KfW 270 (renewables).** This is priced close to market (KfW margin plus a risk-class surcharge). Suggested ratio is 0-3% (assumption, verify). Annual 270 volumes could not be read reliably from the KfW Förderreport tables (see gaps), so 270 is not in the ledger as rows.
- **Federal compensation to KfW.** KTF titles 871 01 and 871 02 ("Entschädigungen ... aus Deckungszusagen des Bundes gegenüber der KfW ... zinssubventionierte Darlehen") paid EUR 2.9m in 2020 and EUR 12.5m in 2022. That is direct evidence that the explicit federal interest-subsidy and default cost is small.

## 3. Hermes export credit guarantees: fee adequacy

- Hermes is self-financing overall. Cover was EUR 18.4bn in 2023 and EUR 17.2bn in 2024, and BMWK reports a positive contribution of about EUR 740m to the federal budget in 2023 (BMWK export credit guarantee pages and annual report 2024).
- Renewable-energy covers on improved terms under the climate strategy: 10 single covers, EUR 457m cumulative to mid-2024, 8 of them on eased conditions (Bundestag hib 552/2024).
- **Ledger rule: 0%.** Premiums are OECD-Arrangement minimum premium rates, and the scheme is in cumulative surplus. This is the same treatment as JBIC (Japan) and EDC (Canada).
- UFK untied loan guarantees for raw materials follow the same fee logic, so 0% applies. No UFK raw-materials transactions were captured (see gaps).

## 4. KfW convertible bond to Northvolt and its loss

- In early 2024 KfW lent Northvolt a EUR 600m convertible bond for the Heide gigafactory. The Bund and Schleswig-Holstein each guaranteed half; SH holds a EUR 300m counter-guarantee to the Bund.
- After Northvolt AB went bankrupt (March 2025), the Bund paid KfW about EUR 600m plus about EUR 20m of interest and costs. SH reimburses EUR 300m. EUR 153m was recovered in the sale of the German unit to Lyten, and up to EUR 69m more may come back in liquidation (Bundestag Drucksache 21/4927; press).
- **Ex-post loss** ≈ (620 - 153) / 600 ≈ **78%** of principal, or about 66% if the further EUR 69m is recovered. **Ledger ratio: 75%** (range 66-78%).
- The federal net share is about half once SH pays its share.
- Ex-ante evidence: the Bundesrechnungshof reportedly found that the default-probability simulation "systematically underestimated" the risks to the Bund (press reports of a confidential report; verify).
- The EUR 564m federal share of the EUR 700m TCTF grant is recorded as cancelled (reported unpaid; verify).

## 5. Federal and KfW equity: market or below?

| Holding | Terms | Ratio used | Evidence |
|---|---|---|---|
| TenneT Germany 25.1% (KfW for the Bund, signed 2026-02-03, closed 2026-07-03) | Same price per share as APG, NBIM and GIC; ~EUR 3.3bn price, commitment up to EUR 5.762bn | **0** | Dutch government and BMWK releases |
| 50Hertz 20% (KfW, 2018) | Negotiated purchase from IFM (~EUR 1bn, verify) | **0** | Strategic stake on commercial terms |
| TransnetBW 24.95% (KfW, ~2023, verify) | Purchase alongside a private consortium | **0** | Same terms as co-investors (verify) |
| KfW Rohstofffonds → Vulcan (EUR 150m, ~14%), Arafura (up to EUR 50m) | Minority equity, mandate to invest on market terms | **0** (sensitivity 20.7%, the JOGMEC ex-post loss proxy used for Japan) | KfW / BMWE |
| Uniper recapitalisation (TAM SA.103791, EUR 34.5bn ceiling; ~EUR 13.5bn injected Dec 2022 at EUR 1.70/share) | Rescue recapitalisation. TAM books the full amount as aid element under the Temporary Crisis Framework, because the state-aid "aid element" for a recapitalisation is the whole injection | **0 ex post** (sensitivity 25-100%) | Uniper returned to profit in 2023-24 and repaid excess aid (~EUR 2.6bn, 2025, verify). The Bund must cut its stake to 25%+1 share by 2028, and the stake's value exceeds the capital injected (verify). Ex ante, it was distressed-equity risk. |
| SEFE recapitalisation (TAM SA.105001, EUR 6.3bn) | Nationalisation of former Gazprom Germania | **0 ex post** (verify) | Profitable 2023-24 (verify) |

Uniper, SEFE, the Rosneft trusteeship, LNG terminals and coal payments sit in the fossil and gas-security block (K). That block is reported separately and is not part of the clean-energy totals.

## 6. Production-contingent contracts

- **Klimaschutzverträge**, first round 2024-10-11: 15 contracts, maximum EUR 2.79bn in TAM. They count at amounts paid. Payments are not published, so the ledger records 0 paid (verify). KTF title 892 01 paid EUR 39.7m in total in 2025, including the BIK programme.
- **EEG account transfers** count at paid. These are Haushaltsplan and Haushaltsrechnung outturns: 2021 EUR 10.8bn; 2022 and 2023 nil, because the account was in surplus; 2024 EUR 18.5bn; 2025 EUR 16.5bn.
- **H2Global.** The EUR 0.9bn window (Dec 2021) and the Fertiglobe contract (EUR 397m) are paid on delivery from 2027, so 0 so far. The 2023 core-budget outflow of EUR 504m (0904 896 02) may be the capital transfer to Hintco. It is recorded as a grant in the programme rows (verify).

## Summary of ratios used in the totals

| agency / instrument | ratio |
|---|---|
| any / grant, tax_credit, other | 1.00 |
| any / production_payment | at paid (disbursed_amount) |
| BMWK-KfW H2 core network / loan | 0.263 |
| KfW Northvolt / convertible_note | 0.75 |
| KfW (TSO stakes, Rohstofffonds), Bund (Uniper, SEFE) / equity | 0.00 (see sensitivities) |
| Hermes / guarantee | 0.00 |
| (not used) federal or KfW GBER loans and guarantees | 0.03-0.07 if needed |
