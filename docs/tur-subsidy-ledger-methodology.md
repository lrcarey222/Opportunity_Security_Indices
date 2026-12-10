# Türkiye subsidy ledger: methodology (draft, 2026-12-01)

Turkish central-government support for energy and critical-minerals industrial policy at subsidy value, on the shared
engine and NEIS coverage (`docs/subsidy-comparison-methodology.md`). Built with the generic classifier
(`scripts/utils/subsidy_config/classify_generic.py tur`), `config/tur_subsidies/ratios.csv` and `overrides.csv`, and
`scripts/52_build_country_subsidies.R --country tur`. Amounts are nominal lira converted at annual average rates (OECD
MEI via FRED) and then to 2024 dollars, so lira inflation does not inflate the series.

## Sources

`data/reference/tur_subsidies/awards_source.csv`: 144 researched rows (GİB tax-expenditure reports (Vergi Harcamaları
Raporu), Treasury state-enterprise reports (Kamu İşletmeleri Raporu), Resmî Gazete incentive decisions, World Bank and
AIIB project pages, Ember); research notes in `research_summary.md` and `ratios_evidence.md`.

| Block (TRY bn, 2018-2025) | Coverage and ratio |
|---|---|
| Oil and gas exploration tax relief | VAT and special-consumption-tax exemptions for exploration 63.9 (100%) |
| Investment-certificate tax relief | VAT exemption, energy share (20% assumed) 37.3; reduced corporate tax (Madde 32/A) for electricity, gas and steam 20.7 (cross-cutting energy) and all mining 24.8 counted at **35%** (energy and critical-minerals share assumed; the line includes gold and aggregates) |
| Hard coal | TTK capital and duty transfers 2018-24, 26.0 (100%: they cover recurring operating losses); TPAO 2018 capital 0.25 (50%) |
| Clean energy | Togg VAT exemption 0.18 (2023), EV fast-charging grants, efficiency grants (VAP) |
| IFI money | World Bank / AIIB lines, USD 6.1bn face: pass-through on-lending at the Treasury guarantee's value (TKYB, ILBANK, Eximbank 3%; TSKB 6%; mixed 4%; guarantees on SOE borrowing 2%); government-spent programmes in full, with energy shares assumed for the seismic-retrofit (25%) and green-industry (50%) projects |
| Not counted | BOTAŞ, EÜAŞ and TKİ price support (about TRY 1.07trn, consumer relief); capacity mechanism, YEKDEM, YEKA and the Akkuyu purchase guarantee (paid through bills); Togg, Siro and HIT-30 caps (conditional); 2026 coal purchase guarantee |

## Results (2018-2025, 2024 USD)

Domestic face value USD 14.7bn, subsidy value USD 8.3bn (cross-cutting energy tax relief 3.2bn, oil 3.2bn, coal
1.9bn). In the 2021-2025 comparison Türkiye is **0.107% of GDP**, mostly tax expenditures (0.078%); manufacturing
stages are close to nil (only the Togg VAT exemption is published). NIPO check (December 2026): 77 of 78 national / NFI
entries match, but matching is on title words, and the many generic "investment incentive" titles make this check weak
for Türkiye.

## Limitations

- More than half the counted lira (101.5bn of 173.6bn) rests on projections or derived shares: the tax-expenditure
  reports give outturn only for 2019, 2020, 2021 and 2023; 2018 is missing and 2022, 2024 and 2025 use projections.
- Not quantified: customs-duty exemptions, budget-paid interest and social-security support under certificates, the EV
  special-consumption-tax advantage, TÜBİTAK, TENMAK and Togg / Siro support actually paid.
- TTK 2025 is missing; the mining share (35%) and certificate VAT energy share (20%) are assumptions.
