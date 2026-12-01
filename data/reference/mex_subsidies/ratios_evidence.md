# Mexico ledger: ratio evidence for loans, equity and other non-grant rows

Valuation follows MIT CEEPR RC-2026-10. Grants and tax benefits count at full value when awarded. Loans, guarantees and equity count only at their below-market element. The ratios below turn face value into that element. They are applied in `tools/totals_mex.py`. Items marked "verify" rest on numbers I could not confirm from an official source.

## 1. Development-bank rates against TIIE and commercial banks

The cleanest evidence is Pemex's own debt-terms table in the Cuenta Pública 2024 ([52TYY.03.TCC_PEMEX](https://www.cuentapublica.hacienda.gob.mx/work/models/CP/2024/tomo/VIII/52TYY.03.TCC_PEMEX.pdf)). It lists, in pesos, credits in force at end-2024:

| Lender | Amount | Tenor | Rate |
|---|---|---|---|
| Banobras | Ps 0.2bn | 3 months | TIIE (10.64%) + 3.70 |
| Bancomext | Ps 2.8bn | 4 months | TIIE (10.66%) + 3.70 |
| Nafin | Ps 1.0bn | 6 months | TIIE (10.68%) + 3.50 |
| BBVA, Santander, Inbursa (direct and revolving) | Ps 1.0-19bn each | 1-10 months | TIIE + 1.50 to + 4.25 |

The development banks price Pemex inside the commercial range, at the cheap end of commercial pricing but not below it. **Proposed ratio for development-bank direct loans to Pemex: 0.03** (a few basis points of advantage on short tenors). Nafin's Informe Anual 2024 also shows a Ps 9.7bn first-tier balance with energy state enterprises, including the Salina Cruz refinery reconfiguration. That balance is recorded as a memo row and not counted.

For SME programmes (Nafin/FIDE Eco-Crédito Empresarial, FIFOMI mining credit) I found no published rate schedule in this pass. SME bank credit in Mexico typically prices well above TIIE (verify against Banxico's SME credit-cost indicators). Eco-Crédito is explicitly "preferential" and FIDE-backed, so **0.15** is proposed. FIFOMI lends first-tier near commercial SME terms, so **0.10** is proposed. Both are verify.

## 2. Pemex capital injections (aportaciones patrimoniales): are they market-conform?

No. The case for counting them at (nearly) full value:

- **Pemex is insolvent on a balance-sheet basis and loss-making.** The corporate entity had negative equity of Ps 2.17 trillion at end-2021 (Cuenta Pública 2021 notes). Its auditors flagged "duda sustancial" about it continuing as a going concern. The 2024 net loss was about Ps 620.6bn (IMCO). Total liabilities were Ps 4.1 trillion at end-2025 (Banco Base).
- **There is no return expectation.** The injections are booked as Certificados de Aportación "A" with no dividend policy. Roughly 63% of 2019-2024 injections, and almost all of 2025's, went to repay debt maturities rather than into projects with a return (Banco Base; IMCO).
- **No private investor would do it.** Under a market-economy-investor test, as EU state-aid practice applies it to firms in difficulty, the aid element of a capital injection into an undertaking in difficulty is the full amount.

The case for something below 1.0:

- **The state already stood behind Pemex debt.** Pemex debt sits inside the SHRFSP, Mexico's broad public-debt measure, and rating agencies equalise or link Pemex and sovereign ratings. On that view, paying Pemex's bonds turns an existing implicit guarantee into a cash cost. From the recipient's side, though, the benefit is still the full cash, because Pemex does not have to repay the state.
- **Some injections bought assets with residual value.** Dos Bocas (cost about USD 16.8-18.9bn against a USD 8.9bn budget), the Deer Park stake and refinery rehabilitation all have some going-concern value. A partial "equity value" offset could be argued for the infrastructure share (about 37% of 2019-2024 injections).

**Proposed ratio: 1.0 (central).** For a sensitivity, use 0.85: it nets about 40% of residual asset value off the roughly 37% infrastructure share. Debt-amortisation injections stay at 1.0 in every case.

## 3. Pemex tax relief

- **DUC/DEXTH stimulus credits granted by decree (IMCO: 17.1 / 65.0 / 73.3 / 91.3 / 79.3bn):** these are tax benefits at full value. **Ratio 1.0.**
- **DUC rate cuts (65% to 58 / 54 / 40 / 40 / 30%), Ps 710bn over 2020-2024 per Banco Base (IMCO: Ps 724.1bn):** the face value is a foregone-revenue estimate against the 65% statutory benchmark. The benchmark is generous to the state. Under 65% DUC plus DEXTH, Pemex's government take exceeded the take on private CNH contracts, and it exceeded Pemex's own pre-tax margin in several years. The 2025 Derecho Petrolero para el Bienestar (30% of gross value) sits close to what the 2024 regime raised. Part of the cut is therefore normalisation rather than support. Banco Base itself reports this "renta no capturada" separately and does not add it to "apoyo efectivo". **Proposed ratio 0.5 (central)**, with 1.0 as the upper bound, which equals face value. The DPB row (2025, Ps 26.6bn relief against the 2024 regime, IMCO) is in the same block at the same ratio.

## 4. Other Pemex rows

| Row | Face | Proposed ratio | Reasoning |
|---|---|---|---|
| FONADIN non-recoverable support for Deer Park (Jan 2022), Ps 23.0bn | 23.0bn | **1.0** | Explicitly non-recoverable: a grant. Foreign asset (Texas). |
| Early collection of federal pagarés (2019), Ps 38.7bn | 38.7bn | **0.10** (verify) | The cash was already owed under the 2016 pension-liability assumption. Only the acceleration is a benefit. With multi-year maturities and sovereign discount rates of about 7-8%, the present-value gain is roughly 5-15%. |
| P-Caps (Jul 2025), USD 12bn gross, USD 11.35bn recognised by Pemex | about Ps 218bn at 19.2 | **0.07** | Pemex gets 5-year funding at the P-Caps cost (5.5% coupon, about 5.58% yield) instead of its own USD cost. Pemex 2030-dated bonds yielded roughly 7.5-8% in mid-2025 (verify), a gap of about 2.2 points. Repayment is in 10 semi-annual instalments over 2026-2030, an average life of about 3 years, so the present value is about 6% of principal. Add a small amount for the sovereign contingent backstop. |
| Banobras Pemex supplier vehicle (Aug 2025), Ps 250bn facility, Ps 191.9bn paid | 191.9bn | **0.10** (range 0.05-0.15; verify) | Terms are not published. It carries a federal guarantee (in process in Aug 2025) and is at least half funded by Banobras. The alternative for Pemex is supplier arrears or bank credit at TIIE+3.5-4.25 (section 1). A guaranteed rate around TIIE+1.5-2 over a 1-8 year life gives about 10%. |
| FONADIN equity, 51% of 13 ex-Iberdrola plants (Feb 2024), Ps 45bn | 45.0bn | **0.10** (verify) | SHCP says the purchase is "soportada por los flujos del proyecto". These are operating, cash-generating combined-cycle plants with offtake. The below-market element is the gap between FONADIN's required return and a private equity hurdle (roughly 2-3 points over a long hold) plus any overpayment. The price (about USD 6.2bn for about 8.5 GW) was not widely judged above market. Gas power: counted in the fossil block. |

## 5. Rows not valued

Rows for CFE's own investment (Puerto Peñasco solar, the 2025-2030 grid plan), the AFD loan to CFE, and the Nafin first-tier balance are memo rows and are not counted. State-enterprise capex from its own revenue and debt is not a federal transfer. No budget-funded CFE transmission was found.
