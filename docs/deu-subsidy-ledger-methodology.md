# Germany subsidy ledger: methodology (draft, 2026-11-30)

German federal support for energy and critical-minerals industrial policy at subsidy value, on the shared engine and
NEIS coverage (`docs/subsidy-comparison-methodology.md`). Built with the generic classifier
(`scripts/utils/subsidy_config/classify_generic.py deu`), `config/deu_subsidies/ratios.csv` and `overrides.csv`, and
`scripts/52_build_country_subsidies.R --country deu`.

## Sources

`data/reference/deu_subsidies/awards_source.csv`: 251 researched rows (239 dated 2018-2025, 12 in 2026), with source
URLs; research notes in `research_summary.md` and `ratios_evidence.md`.

| Block | Coverage |
|---|---|
| Buildings | Pre-BEG programmes 2018-19, Bundesförderung für effiziente Gebäude 2021-2025 (Climate and Transformation Fund outturns): EUR 52.3bn, flagged demand side |
| EEG budget transfers | Federal budget financing of the renewables (EEG) account: EUR 10.8bn 2021, nil 2022-23 (account surplus), 18.5bn 2024, 16.5bn 2025 (production payments) |
| EV purchase bonus | Umweltbonus EUR 10.4bn (demand side); charging, buses and trucks EUR 3.4bn (programme outturns; their TAM award rows are not added, to avoid double counting) |
| IPCEI | Batteries (BMW, BASF, Varta, Northvolt Heide; cancelled: Tesla, Northvolt grant, Cellforce) and hydrogen (federal share taken as 70% of the federal-plus-state TAM figure, verify) |
| Steel | SALCOS EUR 0.7bn, tkH2Steel 1.3bn, Stahl-Holding-Saar 1.82bn (ArcelorMittal withdrew, not counted) |
| Carbon contracts for difference, H2Global | 15 first-round Klimaschutzverträge (up to EUR 2.79bn) and H2Global (EUR 0.9bn window; Fertiglobe EUR 397m): counted at payments, nil through 2025 |
| Industry efficiency, TCTF | EEW and industrial decarbonisation EUR 2.5bn; clean-tech manufacturing and minerals EUR 0.36bn |
| Finance | Hydrogen core network loans (26.3% aid element); KfW convertible bond to Northvolt (75% ex-post loss); KfW grid stakes and Raw Materials Fund equity (market terms) |
| Fossil and coal | Lignite compensation (RWE EUR 2.6bn, LEAG 1.75bn), hard-coal closure premiums, floating LNG terminals EUR 1.0bn; Uniper (EUR 13.5bn injected) and SEFE (EUR 6.3bn) recapitalisations at 0 on an ex-post basis |
| Excluded | Electricity and gas price brakes, the gas-storage levy offset, grid-charge subsidy (price relief); Strompreiskompensation (energy-cost relief, EUR 0.2-2.8bn a year); coal-region structural aid (regional policy); microelectronics (out of scope); EU-funded awards (recorded as eu_level, not counted) |

## Results (2018-2025, 2024 USD)

Domestic face value USD 189bn, subsidy value USD 164bn. In the 2021-2025 comparison Germany is 0.669% of GDP: grants
and production payments 0.329% (mostly EEG transfers), purchase and deployment incentives 0.276% (mostly BEG and the
Umweltbonus), RD&D 0.062% (IEA). CEEPR scope (domestic battery manufacturing): USD 1.68bn; CEEPR reports Europe only
(USD 16.3bn, batteries 11.5bn), so there is no German figure to reproduce.

**QuIS check (2019-2023):** charging-infrastructure grants EUR 0.13 / 0.50 / 0.56bn (2021-23) vs QuIS 0.31 / 0.48 /
0.18bn; QuIS has BEG non-residential alone at EUR 6.68bn in 2022, above this ledger's EUR 6.5bn for all BEG, so BEG
2021-22 is probably understated (verify against the KTF Haushaltsrechnung).

**NIPO check (December 2026 file, `scripts/55`):** 83 of 129 national / NFI energy and minerals subsidy entries
(2018-2025) match the ledger. Unmatched and worth adding after verification: the EUR 7.5bn federal guarantee for
Siemens Energy (2023; fee terms decide its subsidy value), the EUR 1bn automotive transformation fund (2021), the
EUR 3bn green district-heating scheme (BEW, 2022). Unmatched by design: EEG support to 2021 (consumer levy, not
budget), Intel (out of scope), the 2025 Germany Fund (announcement).

## Limitations

- KTF title outturns are machine-readable only for 2025; earlier years come from budget PDFs and FÖS analysis and
  several are estimates (verify). Missing years: building programmes 2020, heat networks 2024, NIP 2024.
- TAM pull covers aid of at least EUR 10m from 2018; smaller awards are missing.
- Carbon contracts for difference and H2Global will start paying from 2026-27; they are zero here by design.
