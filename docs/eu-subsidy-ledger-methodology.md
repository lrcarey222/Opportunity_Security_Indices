# European Union subsidy ledger: methodology (draft, 2026-12-02)

Support for energy and critical-minerals industrial policy financed and decided at EU level (the EU budget, EU funds
and the EIB Group) at subsidy value, on the shared engine and NEIS coverage (`docs/subsidy-comparison-methodology.md`).
Built with the generic classifier (`scripts/utils/subsidy_config/classify_generic.py eu`),
`config/eu_subsidies/ratios.csv` and `overrides.csv`, and `scripts/52_build_country_subsidies.R --country eu`. Shown as
a share of EU-27 GDP (IMF WEO "EU"). National state aid approved under IPCEI or the crisis frameworks is not EU spending
and stays in the national ledgers.

## What the EU bar adds to the member-state bars

- **RRF.** CEEPR counts programmes financed by the Recovery and Resilience Facility as national. The Germany, France and
  Italy ledgers already hold their RRF-funded energy measures (Italy's PNRR rows, France's MaPrimeRénov' and EV bonus,
  Germany's hydrogen IPCEIs and buses), so their RRF rows here are recorded, not counted. The RRF energy spending of the
  other 24 member states (no ledgers) is counted in the EU bar. The EU bar and the Germany, France and Italy bars can be
  added without double counting.
- **RD&D.** The EU keeps its own Horizon 2020 / Horizon Europe rows (CORDIS, by grant-signature year) instead of the IEA
  European Commission series, which more than doubles after 2020 (EUR 8.2bn in 2023) and appears to include
  demonstration programmes, such as the Innovation Fund, that this ledger counts as grants.

## Sources

`data/reference/eu_subsidies/awards_source.csv`: 538 researched rows (Innovation Fund project data, CINEA, Kohesio and
cohesion open data, Eurostat RRF grants used, EIB project and annual reports, Modernisation Fund reports, European Court
of Auditors); research notes in `research_summary.md` and `ratios_evidence.md`.

| Block (EUR, 2018-2025) | Coverage and ratio |
|---|---|
| RRF energy measures, 24 member states | Grants used (Eurostat) x 26.7% energy share (DG ENER: EUR 153.8bn of EUR 577bn): 31.1bn; Germany 7.2bn, France 10.4bn and Italy 13.0bn recorded only |
| Modernisation Fund | Disbursements to 13 member states 20.7bn, split indicatively across grids, renewables, efficiency and some gas |
| Cohesion policy | ERDF / Cohesion Fund 2014-20 energy intervention fields, EU share of expenditure declared: 23.5bn (including 4.5bn residential efficiency, flagged demand side, and 1.4bn gas networks) |
| Innovation Fund | 277 awards, 10.5bn at award (battery, hydrogen, steel and other manufacturing named individually). Only EUR 332m had been paid by June 2025 (ECA), so this is an award basis, as for other countries' awards. Filed as grants by technology, not RD&D |
| Other grants | Horizon energy, climate and mobility research 14.2bn (RD&D); CEF-Energy 6.7bn (commitments); LIFE Clean Energy Transition; Just Transition Fund energy share; European Hydrogen Bank (production payments: nothing paid by end-2025) |
| EIB Group | Energy lending 103bn face at 5% (AAA funding passed through at a small margin); wind counter-guarantees at the 40% InvestEU provisioning rate (CEEPR's method); Verkor 40%, Northvolt loans 25%, critical raw materials 10%, Innovation Fund blending 40%, EIC equity 10% |
| Fossil | EIB gas lending before the 2021 cut-off, TANAP (foreign), cohesion gas networks, CEF gas projects including Baltic Pipe, RRF gas share: about 5.5bn face, shown in the fossil segment |

## Results (2018-2025, 2024 USD)

Domestic face value USD 245bn, subsidy value USD 130bn; assets abroad USD 3.7bn face, USD 1.0bn subsidy. In the
2021-2025 comparison the EU is **0.110% of EU-27 GDP (0.106% net)**: grants 0.068% (RRF, Modernisation Fund, cohesion,
Innovation Fund, CEF), purchase and deployment incentives 0.021%, RD&D 0.011%, loans and equity 0.007%, fossil 0.004%.
Almost all of it is deployment. CEEPR scope (EU-level only): batteries USD 1.8bn, wind USD 1.5bn. NIPO check (December
2026, `Supra-national` entries starting "EU", one per measure): 31 of 45 match; the unmatched are out of scope
(agricultural policy, defence, chips, the EIC launch).

## Limitations

- RRF energy spending is an estimate (grants used x a 26.7% energy share), not measure-level payments.
- EIB coverage changes basis: 2018-23 EU individual loans, 2024 all regions, 2025 the Group's energy-security figure;
  the InvestEU-backed share of EIB lending is not published (it would justify a higher ratio).
- CEF-Energy and LIFE are commitments; 2021-27 cohesion energy outturn, EIB direct equity, pre-2025 critical raw
  material loans and Global Gateway grants were not compiled; Innovation Fund amounts come from a compilation of CINEA
  factsheets (spot-check the large awards). They count at the maximum grant: Northvolt Poland (EUR 75m, 2022) counts in
  full (25% before 2026-12-23), although payment after the 2025 bankruptcy is not confirmed.
