# Indonesia subsidy ledger: methodology (draft, 2026-12-01)

Indonesian central-government support for energy and critical-minerals industrial policy at subsidy value, on the shared
engine and NEIS coverage (`docs/subsidy-comparison-methodology.md`). Built with the generic classifier
(`scripts/utils/subsidy_config/classify_generic.py idn`), `config/idn_subsidies/ratios.csv` and `overrides.csv`, and
`scripts/52_build_country_subsidies.R --country idn`.

## Sources

`data/reference/idn_subsidies/awards_source.csv`: 142 researched rows (Ministry of Finance tax-expenditure reports 2020,
2023, 2024 and the 2021-2027 estimate table, IISD's February 2026 support annex, ESDM performance reports, PP and PMK
regulations, press reports of official statements); research notes in `research_summary.md` and `ratios_evidence.md`.
The research agent finished from collected material after a usage limit; secondary figures are marked "verify".

| Block (IDR tn, 2018-2025) | Coverage and ratio |
|---|---|
| Biodiesel | BPDPKS price-gap payments 218.0, counted as production payments (the palm-oil fund is public money from an export levy); 2018 is January-November and 2019 is derived |
| EV demand and imports | Luxury-tax (PPnBM) relief, EV VAT borne by government (2023 realisation, 2024 projection; 2025 allocation excluded), e-motorcycle purchase and conversion subsidies, imported-EV duty relief tied to local-production commitments (filed as EV assembly) |
| Pioneer tax holiday | Energy and minerals share 25.7: the economy-wide cost apportioned 65.6% by project count (34 basic-metals, mostly nickel, and 29 electricity of 96 projects), split 54% nickel refining / 46% cross-cutting energy |
| Geothermal | Income tax borne by government 23.0 at 50% (old contracts already pay a 34% government share), duty and land-tax relief, Geo Dipa capital 0.7 at 30% |
| PLN | Cash and non-cash capital injections 38.5 at 75% (not market-conform: PLN's profit depends on subsidies and compensation; money goes to rural grid) |
| Fossil | Upstream oil, gas and coal duty and land-tax relief 4.3; household gas networks transferred to Pertamina / PGN 5.5 (80%) |
| Not counted | Fuel, LPG and electricity subsidies and compensation (about IDR 2,200tn, consumer relief), the industrial gas price cap (HGBT), coal domestic price cap, JETP, Freeport divestment (SOE bonds), Danantara Patriot Bond, budget ceilings, PT SMI loan-book stock |

## Results (2018-2025, 2024 USD)

Domestic face value USD 24.2bn, subsidy value USD 22.6bn. In the 2021-2025 comparison Indonesia is **0.257% of GDP**
(0.251% excluding fossil); grants 0.178% are almost all biodiesel payments. Manufacturing stages 0.031% (nickel share of
the tax holiday and EV import relief). CEEPR scope (EV): USD 1.2bn. NIPO check (December 2026): 43 of 51 national / NFI
entries match.

## Limitations

- Firm-level tax-holiday costs (smelters, HLI Green Power, IBC, CATL) are unpublished; the share is by count, not value.
- 2018-2020 subsidy figures and the 2023 PLN injection are from secondary sources; the 2025 PLN injection is approved,
  disbursement unconfirmed.
- Missing: cash injections to Pertamina, MIND ID, Antam or IBC (none found), Danantara 2025 disbursements, PT SMI and
  LPEI deal terms, BRIN energy R&D, ESDM renewables spending for 2018, 2021, 2022 and 2024, government geothermal drilling
  outturn. Indonesia does not report to the IEA RD&D database.
