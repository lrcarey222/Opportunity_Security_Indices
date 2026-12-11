# France subsidy ledger: methodology (draft, 2026-11-30)

French central-government support for energy and critical-minerals industrial policy at subsidy value, on the shared
engine and NEIS coverage (`docs/subsidy-comparison-methodology.md`). Built with the generic classifier
(`scripts/utils/subsidy_config/classify_generic.py fra`), `config/fra_subsidies/ratios.csv` and
`scripts/52_build_country_subsidies.R --country fra`.

## Sources

`data/reference/fra_subsidies/awards_source.csv`: 153 researched rows with source URLs (CRE, budget documents, Senate
reports, France 2030 press kits); research notes in `research_summary.md` and `ratios_evidence.md`.

| Block | Coverage |
|---|---|
| Renewable support paid from the State budget (CSPE), net by year | EUR m: 2018 4,439; 2019 5,275; 2020 5,995; 2021 3,176; 2022 -1,776; 2023 -3,207 (high prices made renewables pay back); 2024 3,986; 2025 7,333 (production payments, by technology) |
| Demand side | EV bonus, scrappage premium and social leasing EUR 9.3bn; MaPrimeRénov' (budget cash, 2021-24) EUR 6.0bn; CITE 2018-19 |
| Batteries | ACC EUR 690m, Verkor 569m, other battery-strategy awards (derived; may overlap critical-metals rows), Caisse des Dépôts loan to Verkor |
| Green-industry tax credit (C3IV) | Approvals not assigned to named projects (EUR 2.8bn, a clean-tech manufacturing mix); named metals projects (Imerys EMILI, Carester, Solvay, MagREEsource) |
| Hydrogen, critical minerals, industry | Hy2Tech national awards EUR 2.1bn; France 2030 metals calls; State EUR 500m in the critical-metals fund (equity, 0%); DECARB-IND, BCIAT; Fonds Chaleur |
| Nuclear | EDF rights issue and buyout (0%: the buyout premium went to selling shareholders); Sizewell C guarantee (foreign, Bpifrance Assurance Export, 0%) |
| Not counted | ProLogium (conditional), EPR2 loan and CfD (2026, under EU investigation), ArcelorMittal Dunkirk DRI (cancelled, never paid), McPhy (liquidated), EU-level awards (EIB Verkor, Innovation Fund, CEF); the bouclier tarifaire (about EUR 26bn 2021-24 via CSPE) is price relief |

## Results (2018-2025, 2024 USD)

Domestic face value USD 83.5bn, subsidy value USD 69.2bn. In the 2021-2025 comparison France is 0.325% of GDP.
CEEPR scope (domestic manufacturing; mixed C3IV approvals counted only for their battery, EV and wind shares):
batteries USD 3.6bn, EVs 0.6bn, rare earths 0.47bn, wind 0.31bn (CEEPR reports Europe only).

**NIPO check (December 2026, `scripts/55`):** 75 of 226 national / NFI entries match. Most unmatched entries are
scheme-level state-aid approvals or lifetime ceilings that the ledger counts through outturns or individual awards:
offshore-wind feed-in / CfD schemes (paid through CSPE), the PIA4 umbrella, the Bpifrance / Banque des Territoires
EUR 40bn climate plan, the EUR 4bn manufacturing decarbonisation scheme (DECARB-IND awards counted), the
semiconductors strategy (out of scope); indirect-emissions compensation (EUR 13.5bn scheme) is energy-cost relief and
excluded by rule.

## Limitations

- Individual Hy2Tech and C3IV amounts are often unpublished; the derived battery and C3IV residuals may overlap.
- MaPrimeRénov' is on a budget-cash basis (Anah engagements are higher, about EUR 3.3bn in 2024); missing years: EV
  bonus 2018, MaPrimeRénov' 2020 and 2025, CITE 2020-21.
- Bpifrance green loans and the EU State Aid Transparency Award Module's per-project aid amounts were not compiled.
