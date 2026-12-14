# Supply-depth datasets: review of December 2026

Reviewed on 2026-12-01 after the comparison with the CTPI UK battery supply-chain risk assessment
(November 2026). The repo and dashboard are public, so a dataset is only ingested if derived values may be
published. Licence findings were read from the providers' pages where they could be fetched; oecd.org and
anl.gov refused automated requests, so those entries need a browser check before use.

| Dataset | Serves | Access | Licence (as found) | Decision |
|---|---|---|---|---|
| IEA Critical Minerals Dataset 2026 (GCMO, updated 27 Jul 2026) | Concentration by stage; demand by mineral and technology | Free, IEA account | CC BY 4.0 (the workbook's Notice sheet) | **Already in use**: staged as `IEA Critical Minerals Dataset 2026.xlsx` (manifest `iea_critical_minerals`); it feeds the mining and refining shares of the supply structure |
| IEA Global EV Outlook 2026 data | EV sales, stock, projections | Free, IEA account | "Terms of Use for Non-CC Material" (not CC BY) | **Already in use**: staged as `EV data by country 2026.csv` (manifest `iea_ev_outlook`, scripts/10); the licence note belongs in the manifest |
| OECD Inventory of Export Restrictions on Critical Raw Materials (2026 ed.) | Export controls (HS6, 2009-2024, ~80 exporters) | Free | Report CC BY 4.0; database terms not confirmed (403) | **Adopt with caveat**: cross-check the ledger once the database licence is read |
| Global Trade Alert / NIPO | Export controls, dated and HS-coded | Subscription (manifest `gta_nipo`: licence subscription) | GTA Data Terms forbid a derivative database that substantially replicates the data | **Already in use** for aggregated policy scores. For the ledger: use NIPO to find, date and QC measures (its October 2026 file has the 2023-2026 Chinese controls with HS6, implementation and removal dates), and keep citing primary texts in the published rows |
| Primary legal texts (MOFCOM/GAC, gazettes) | Export-control ledger | Free | Government documents | **Adopted**: `data/reference/export_controls/` |
| Argonne GREET / BatPaC | Material intensity per kWh by chemistry | Free, registration | Copyright UChicago Argonne; non-commercial terms based on CC BY-NC 4.0 (OSTI lists public domain) | **Not needed now**: embedded need uses world-share ratios; revisit for chemistry-level intensities |
| Benchmark, SNE Research, Wood Mackenzie | Plant capacity with ownership; storage integrator shares | Paid | Not redistributable | **Skip** (headline figures may be cited in prose) |
| CM-FDI (Johns Hopkins NZIPL) | Foreign-invested factory projects with parent HQ | Free | CC BY 4.0 | **Already in use** (Friendshore). Gives owner shares of a host's FOREIGN-invested capex by parent HQ; a usable ownership proxy for hosts whose battery industry is mostly foreign-built (Hungary, Spain, Morocco, Slovakia, Thailand, Indonesia...), not for Korea, Japan, China or the US. Capex, not capacity, and pipeline projects carry full announced capex |
| GCIM (Rhodium / MIT CEEPR) | Facility capacity by status | Staged | As already used | Has no owner field |
| IMF Primary Commodity Prices | Cobalt, nickel monthly prices | Free | Reuse allowed with attribution; commercial reuse needs permission | **Adopt with caveat**, low priority (price-shock context) |
| USGS Mineral Commodity Summaries 2026 | Mine and refinery output by country | Free | Public domain / CC0 | **Adopt** as a licence-safe cross-check for IEA shares |
| WRI Aqueduct Floods | Site hazard | Free | CC BY 4.0 | **Adopt when plant coordinates exist** (none for battery plants today) |
| GFDRR ThinkHazard | Admin-level hazard | Free | Mixed (CC BY hazard levels, GPL code) | Adopt with caveat |
| GEM trackers | Plant coordinates (coal, gas, steel, mines...) | Free | CC BY 4.0 unless noted per tracker | No battery or EV tracker confirmed |
| HMRC Overseas Trade Statistics API | UK monthly trade (CN8) | Open API | Open Government Licence v3.0 | Adopt with caveat, UK-only, for current UK trade |

## Ownership: the gap

No free source of plant-level ownership exists for batteries. The register
(`data/reference/ownership/capacity_owner_shares.csv`) is therefore curated from company filings, IEA and
trade press: 11 rows, 6 at moderate confidence or better (DR Congo copper refining added 2026-12-01 at
0.55: Caixin's ">70% run by Chinese firms" less Kamoa-Kakula, which is not Chinese-majority). CM-FDI adds
derived battery-cell rows for foreign-built hosts (Indonesia 0.72, Malaysia 1.0 in the December 2026 run;
Morocco and Hungary are curated). The rows that could not be sourced are listed in
`data/reference/ownership/README.md`. The largest gaps are graphite and anode material, cobalt refining
and Argentine lithium.
