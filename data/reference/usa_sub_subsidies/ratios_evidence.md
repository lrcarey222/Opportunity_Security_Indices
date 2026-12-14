# US state and local support - valuation ratios and terms

How to turn the face values in `usa_sub_awards.csv` into comparable subsidy values. The CSV keeps face/state-estimate values in `max_amount`; the adjustments below are for analysts who want a grant-equivalent view alongside other countries.

## 1. State loans and green banks

| Lender / programme | Funding source | Typical terms | Below-market (subsidy) element | CSV treatment |
|---|---|---|---|---|
| Kentucky KEDFA forgivable loan (BlueOval SK, $250m) | State General Fund (SB 5, 2021) | 0% interest, matures Mar 2038, forgiven period by period on job/wage targets; $10-25m/yr repayments if missed; full balance callable on >90-day shutdown | If forgiven: 100% of face (it is a grant). If repaid: interest forgone only - about 25-35% of face at a 5% state borrowing/market rate over ~15 years (PV of a 0% loan vs 5%) | Face $250m, status cancelled (plant closed Dec 2025; Ford assuming repayment) |
| South Carolina Scout Motors soil-stabilisation loan ($200m) | State appropriation | Terms not published (verify whether interest-bearing or forgivable) | Unknown; if 0% over ~20 yrs, ~35-45% of face; if forgivable, 100% | Face, counted (binding) |
| Michigan JMIF loan (Our Next Energy, $15m) | Michigan Strategic Fund | Not published; $3.3m repaid by 2026 | Probably concessional + high-risk; assume 20-40% of face | Face, counted |
| Connecticut Green Bank | $0.001/kWh electric surcharge (~$26-30m/yr) + RGGI (~$5-10m/yr) | Smart-E residential loans ~4.5-7% through local lenders with Green Bank rate buy-downs and loan-loss reserves; C-PACE commercial loans up to 25 years, senior lien; solar lease/PPA products | Buy-down and loss reserve typically 5-15% of loan value; surcharge-funded, so a ratepayer levy | consumer_levy, amount blank |
| NY Green Bank | $1bn of the ratepayer Clean Energy Fund (PSC order) | Market-rate senior/subordinated debt and credit facilities, 1-10+ years; designed to earn a return and be self-sustaining | Near zero on price; additionality is tenor/risk-taking. Treat 0-5% of face as subsidy element | consumer_levy, face $1bn shown, not counted |
| Colorado Clean Energy Fund | State General Fund transfer ($40m, SB 21-230 - verify) | Loans and credit enhancement to commercial, multifamily, community solar; rates modestly below market | 10-30% of face | Face $40m, counted |
| State energy revolving loan funds (e.g., Texas LoanSTAR for public buildings, ~1-3% interest, 10-yr paybacks; many state SEP RLFs) | Mostly legacy oil-overcharge settlement money and federal SEP funds (federal portions excluded) | 0-3% fixed, repaid from energy savings | PV of interest-rate gap: ~15-30% of face | Not rowed (gap; state-only capital not separated from federal SEP money) |

**Rule used**: loans are recorded at face in `max_amount` (so totals show the state's committed exposure), and the grant-equivalent is
GE = face x [1 - PV(contract payments at market rate)/face]. For a bullet/level loan: use a 5.0% discount rate for 2018-2021 awards and 6.0% for 2022-2025 (approx. BBB corporate yield; state GO yields ~3-4% would understate the subsidy to a private borrower). Forgivable loans where forgiveness conditions are met are 100% grant-equivalent; once called or repaid they revert to the interest-forgone element only.

## 2. Multi-year abatements (property tax, PILOT/FILOT, Renaissance Zones, Ch. 313, Nevada GOED)

- States and counties almost always report the **undiscounted sum of taxes abated** over the life (e.g., Michigan RZ for Ford Marshall ~$772m over 15 years; Nevada GOED Tesla $330.25m over 10-20 years; Texas Ch. 313 lifetime gross tax benefit). The CSV keeps that headline, dated at approval.
- For a present value at the award date, discount the annual stream: PV = sum_t A_t/(1+r)^t, r = 5%. Quick factors for a level stream: 10 years -> 0.77 of the undiscounted total; 15 years -> 0.69; 20 years -> 0.62; 27 years (Hyundai Metaplant) -> 0.53; 30 years (REV Illinois, Gotion RZ) -> 0.51. Back-loaded abatements (most PILOTs ramp up as the plant is built) have lower factors (subtract ~0.05).
- **Net vs gross**: subtract PILOT/leasehold payments and contractual supplemental payments when the state reports the abatement gross. Examples in the CSV notes: Hyundai pays ~$523m leasehold ad valorem payments over 27 years (the ~$472-500m abatement figure is already net of those in the press tallies); Texas Ch. 313 companies pay supplemental payments ($249.8m wind, $400.1m non-wind lifetime) and revenue-protection payments ($352.2m / $501.0m) - not netted in the CSV.
- **Who bears it**: Texas Ch. 313 school M&O losses are mostly backfilled by the state's school-finance formula, so they are state cost despite being local levies. Georgia/SC FILOT and bond-lease abatements are local cost.
- Abatements contingent on a plant being built (Ford Marshall RZ, Gotion RZ) lapse if it is not; that is why Gotion's ~$540m RZ is recorded as cancelled.

## 3. Package components

| Component | How valued in the CSV | Comparable-basis note |
|---|---|---|
| Cash grants (REBA, CIP, FastTrack, JobsOhio, Closing Fund, SOAR, Golden LEAF) | Award value; paid amounts in `disbursed_amount` where known | Full value |
| Statutory job/investment tax credits (GA $5,250/job x 5 yrs; OH JCTC; KS APEX ITC/payroll rebates; IL REV; NC JDIG; IN EDGE/HEA) | State maximum estimate at approval | Upper bound - earned only if jobs/investment are met; JDIG/REV/APEX run 10-30 years, so discount as for abatements (JDIG 32 yrs -> ~0.45) |
| Land, site prep, wetlands mitigation | Public cost (purchase + works) | Full value; offset only if the company pays for the land (it rarely does in megadeals) |
| Roads, interchanges, rail spurs, water/sewer built for the plant | Public construction cost | Full value when the asset mainly serves the plant (interchanges/roads also have wider public use - some analysts count 50%) |
| Dedicated training centres and customised training (Georgia Quick Start, TCAT, Midlands Tech) | Capital + operating cost for the stated years; in-kind recruitment (Georgia $54.8m) is the state's market-value estimate | Full value; in-kind is an estimate |
| Sales/use tax exemptions on construction/equipment (KS $60.2m, GA machinery ~$283m) | State estimate | Often generally available (statutory) - include for comparability with other countries' tax holidays |
| Foreign-Trade Zone designation (LGES AZ property tax -72.9%) | Not valued | Gap |
| Forgivable loans | Face | See section 1 |

**Paid/clawed back by 2025 (from notes)**: Ultium Lansing $120m CIP grant paid in full (2023); Gotion $23.67m SOAR land money paid then demanded back (Oct 2025, refused); ONE $15m JMIF loan disbursed, $3.3m repaid; Hyundai Metaplant REBA instalments FY23-24 ($52.75m) scheduled (payment verify); BlueOval SK KY $250m loan disbursed (verify), being recovered from Ford (2026). Most other megadeal incentives are performance-based and little had been paid by end-2025.
