# Argentina ledger: ratio evidence for loans, guarantees and equity

Valuation follows MIT CEEPR RC-2026-10. Grants and tax benefits count at full value when awarded. Production-contingent schemes count at amounts paid. Loans, guarantees and equity count only at their below-market element. The ratios below turn face value into that element and are applied in `tools/totals_arg.py`. Items marked "verify" rest on numbers I could not confirm from an official source.

Argentina's ledger has very few loan, guarantee or equity rows. National support runs almost entirely through budget transfers and tax expenditures, so the ratios move the total by about USD 0.2bn out of USD 20bn.

## 1. Capital transfers to state enterprises: grants, not equity (ratio 1.0)

The budget separates two instruments:

- **Aportes de capital** (economic class 6.1.2, "aportes de capital a empresas públicas"). These are equity: the state receives shares.
- **Transferencias de capital** (class 5.5.7, "transferencias a empresas públicas no financieras para financiar gastos de capital"). These are non-repayable transfers. No shares are issued and no return is expected.

Almost all support to energy state enterprises in 2018-2025 used the second route: ENARSA/IEASA (GPNK pipeline, Gasoducto Norte reversal, Santa Cruz dams), Nucleoeléctrica (Atucha I life extension), Dioxitek, YCRT, Yacyretá and Salto Grande. Only ARS 88m in 2025 (the Comahue dam companies) is booked as 6.1.2.

**Proposed ratio for capital transfers: 1.0.** They are recorded as `grant` with the full amount. The recipients would fail a market-investor test:

- YCRT is a loss-making coal producer that lives on Treasury transfers.
- ENARSA's regulated resale of imported LNG runs at a structural loss, which is why it gets current transfers.
- The binational hydro entities sell at regulated tariffs.

A partial "residual asset value" offset could be argued for GPNK and the Gasoducto Norte reversal, which ENARSA owns and which earn transport tolls. I found no published valuation, so no offset is applied (verify). As a sensitivity, set the ENARSA/IEASA capital-transfer and Gasoducto Norte rows (ARS 1,281bn over 2018-2025) to 0.7: that lowers block B by about ARS 0.38 trillion.

**Comahue equity (2025, ARS 88m): ratio 0.** The capital was paid into new state vehicles created by Dec. 718/2024 to sell the Comahue dam concessions. It is a market transaction to prepare a sale, not support.

**YPF:** the state has held 51% since the 2012 expropriation. No capital contribution was found in the 2018-2026 budget files (no 6.1.2 line to YPF), so there is no equity row. The ARS 8.1bn / 1.3bn paid to YPF in 2018-19 is compensation for gasoil sold to bus operators below market, and is recorded as consumer relief.

## 2. BICE loans (ratio 0.05 central; 0.15 if pass-through concessionality counts)

BICE (Banco de Inversión y Comercio Exterior) is the state development bank. Its renewable lending in the window was funded mostly by multilateral lines:

| Line | Face | Source of funds | Pricing evidence |
|---|---|---|---|
| IDB-GCF renewables and efficiency programme (Dec. 278/2019) | USD 160m (GCF USD 100m via IDB + BICE USD 60m) | Green Climate Fund concessional money | "Preferential rate" for MiniRen bioenergy and SME efficiency loans; the rate was not published (verify) |
| AFD green line (start 8-Apr-2019) | EUR 50m, of which ≥80% (USD 44.8m) clean | AFD 15-year loan | Not published |
| Cafayate solar (Dec-2018), with CAF and Banco Ciudad | USD 50m syndicate, BICE share not published | Mixed | Not published; memo row |

Context for the benchmark:

- In 2018-2019 Argentina's sovereign spread was 600-2,000 bp. Corporate USD project loans for RenovAr projects were priced well above 8% when they could be had. Multilateral-backed BICE USD lines offered longer tenors (7-15 years) at rates near the cheap end of that range.
- Most of the concessional element comes from the multilateral or GCF money, not from the Argentine state. CEEPR counts national support, so only BICE's own margin give-up is national.

**Proposed ratio: 0.05** on face (national element). **Sensitivity: 0.15**, if the pass-through of GCF concessionality is counted as part of the national programme. Both are verify. At 0.05 the BICE rows add about USD 10m.

I found no Banco Nación energy line inside the window. The BNA/FONDEAR RenovAr line (USD 100m, 3-point rate subsidy) dates from Dec-2016. FONDEP rate subsidies on general SME lines are not energy-specific.

## 3. FODER guarantee (memo, ratio 0 in totals)

FODER (Ley 27.191; trustee BICE) guarantees CAMMESA's payments under RenovAr PPAs and a put price if the state defaults. The World Bank's USD 480m backstop was approved on 28-Feb-2017 and covers 27 projects (about 1,032 MW) from Rounds 1 and 1.5. It predates the window. Round 2 PPAs, signed in 2018, also carry the FODER guarantee.

- **No call is known.** CAMMESA delays in 2019-2020 and 2023 were paid with interest, and the put was not exercised (verify).
- **No explicit guarantee fee** charged to generators was found (verify). The below-market element is therefore the risk premium the guarantee removed from PPA prices.

A rough bound: if the guarantee lowered awarded prices by USD 2-5/MWh on about 2 GW at a 35-40% capacity factor, the value is USD 12-35m a year over 20 years. This is an estimate with no official source, so it is **not** entered. The FODER row is a memo row and counts at 0. The ARS 311m Treasury contribution to FODER in 2023 counts in full as a capital contribution to the fund.

## 4. Production-contingent schemes (ratio 1.0, at amounts paid)

- **Plan Gas.Ar / Plan Gas IV (Dec. 892/2020), Res. 46/2017 (Vaca Muerta unconventional gas), Plan Gas I-III residuals and the 2017 arrears paid in 2019 bonds** count at amounts paid (budget devengado, or bonds delivered).
- **The royalty component** (5.7.1/5.7.8 transfers to provinces and municipal companies on the same activities) counts too. The Treasury pays the royalties due on the compensation, so producers receive it net of royalty.
- **Sensitivity (important):** the Plan Gas.Ar Treasury payment is the gap between the auction price (about USD 3.5/MMBtu in 2020-21) and the lower price distributors pass to households. The auction price was below LNG import parity throughout, so on a price-gap reading this money is consumer relief, not producer support. Counting it as producer support follows the brief. Moving Plan Gas.Ar (ARS 984.6bn incl. royalties over 2021-25, about USD 1.84bn at annual average FX) to consumer_relief would cut block A by about 30%. Res. 46/2017 is different: its guaranteed minimum price (USD 7.5 falling to 6.0/MMBtu) was a true producer price floor, above the prices then paid by distributors.

## 5. Split rule for CAMMESA and ENARSA/IEASA transfers

| Transfer | Economic class | Treatment |
|---|---|---|
| CAMMESA, all years | 5.1.9 current (activity "Sustentabilidad del Mercado Eléctrico") | **100% consumer_relief.** It funds the gap between the seasonal price paid by distributors and the cost of supply. No capital transfer to CAMMESA exists in 2018-2026. |
| ENARSA/IEASA current, "Asistencia Financiera a Empresas Públicas" | 5.5.2 | **consumer_relief.** It funds imported LNG, Bolivian gas and fuel resold below cost. |
| ENARSA/IEASA, activity "Apoyo a la Exploración, Desarrollo y Producción de Gas Natural" (Aporte Solidario, 2021-25) | 5.5.2 and 5.5.7 | **Counted** (grant). The activity is explicitly producer and infrastructure support. |
| ENARSA/IEASA capital, hydro dams, Gasoducto Norte reversal | 5.5.7 | **Counted** (grant, enabling infrastructure). |

In short: the economic class of the transfer (current vs capital) decides, unless the budget activity itself names production or infrastructure.

Two producer elements are not separated, and both lean conservative:

- CAMMESA buys gas at Plan Gas.Ar prices and pays regulated generator remuneration. Neither is above an import-parity benchmark, so no producer premium is imputed.
- Part of ENARSA's current transfers covers its own thermal plants and E&P overheads; this was not separable (verify).

## 6. Summary of ratios applied in `totals_arg.py`

| Instrument | Ratio | Basis |
|---|---|---|
| grant (incl. capital transfers to SOEs, CNEA, budget works) | 1.0 | Full value |
| tax_credit (Gastos Tributarios lines) | 1.0 | Revenue forgone as estimated by the Ministry of Economy |
| production_payment | 1.0 | Amounts paid |
| loan (BICE) | 0.05 (0.15 sensitivity) | National margin give-up; multilateral concessionality excluded |
| guarantee (FODER) | 0 (memo) | No call, no fee, no official premium estimate |
| equity (Comahue vehicles) | 0 | Market transaction for sale |
| conditional (RIGI) / announced | excluded | No paid or costed support |
