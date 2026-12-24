# Handbook reference extracts

## `iea_etp_2026_extract.csv`

These are values curated by hand from IEA, *Energy Technology Perspectives 2026* (published December 2026; report
licence **CC BY 4.0**, stated on every page). The extract was made on 2026-12-15 from the report PDF. Each row
records the printed page, the figure or section, and the quoted sentence. The PDF's page numbers match the report's
printed page numbers.

`extraction` says how each value was obtained:

- `text`: the value is stated in the report text, which is quoted in `quote`.
- `text_label`: the value is printed as a data label in a figure (Figure 4.9 capacity totals).
- `chart_read`: the value was read by eye from a figure with no data labels (Figure 7.19 floating bars). These are
  approximate, to within about 5 percentage points. Replace them with values from the IEA's ETP-2026 data files if
  those are obtained.

Scope notes:

- ETP 2026 publishes regional shares of manufacturing capacity mostly as pie charts (Figure 4.9) without data labels.
  Numeric US shares are stated only for electrolysers (10%, 2024) and heat pumps (25%, 2024). For modules, battery
  cells and nacelles, the report gives China's share, global totals, US domestic production as a share of demand,
  and growth multiples. The pack records these as they are stated. It does not estimate a US share from the pies.
- The capacity cut-off for the ETP-2026 project pipeline is November 2025 (ETP-2024: June 2024).
- These values supersede the IEA ETP 2024 manufacturing-capacity and relative-cost extracts that the stages raw
  inputs carry (`iea_cleantech_Midstream.csv`, `Relative_Costs_IEA.csv`, 2023 basis) wherever the Handbook research
  pack used those extracts.

All values carry verification status `ai_extracted` until a researcher checks them against the report.

## `bnef_capacity_updates.csv`

Values derived from BloombergNEF files newer than *Energy Transition Supply Chains 2025* (2024 basis). They were
read on 2026-12-15 from the RMI US Program BNEF folder (ACRE project, `Data/Raw Data/BNEF`). Only aggregates are
stored, with the file, sheet and data date for each. The raw BNEF tables are not copied into the repository.
BloombergNEF subscription terms apply: check redistribution of derived shares before publication.
**This file is gitignored** (the repository is public). Recreate it locally from the three BNEF files named in its
`bnef_file`/`sheet` columns, or obtain it from the NEIS team. scripts/75 and 81 need it to build FIG-S01c.

- Wind: *Global Wind Turbine Nacelle Manufacturing Capacity 2026* (May 2026). This is a factory database with
  capacity by year to 2030, so a consistent single-source US share is available for 2023-2026e.
- Batteries: *Risk-Adjusted Battery Manufacturing Outlook* (May 2025, data as of 2025-04-16). It gives cell
  capacity by region. 2024 is commissioned capacity; 2025 onward are risk-adjusted forecasts made in April 2025.
- Solar: *US Favors Local Solar Manufacturers With Higher Tariffs* (Aug 2026). It gives US operational
  crystalline-silicon capacity by component, without a world total. No newer BNEF file in the folder gives solar
  capacity by location for the world (the *Global Solar Manufacturer Production Review 2025* reports production by
  company headquarters, not factory location). A 2025-26 US solar share therefore needs a cross-source denominator
  (ETP 2026 world installed capacity) and is indicative only.
