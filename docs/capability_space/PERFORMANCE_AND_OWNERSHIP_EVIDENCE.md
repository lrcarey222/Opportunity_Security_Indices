# Performance and ownership evidence (WS6 and WS8)

Curated 2026-12-15 for the US automotive/EV pilot. This note lists what evidence exists, what kind of evidence each item is, and what is missing. It takes no position on whether foreign ownership, competition or protection is good or bad. Where sources disagree, both are kept.

## Files

| File | What it holds | Evidence type |
|---|---|---|
| `outputs/capability_space/observations/epa_auto_trends.csv.gz` (from `scripts/capability_space/fetch_epa_trends.R`, parser `R/capability_space/cs_epa_trends.R`, source `config/capability_space/sources/epa_auto_trends.yml`) | EPA Automotive Trends 2025 report. Report tables 2.1/3.1/3.3/4.2 give fleet production, fuel economy, weight and powertrain shares for MY1975-2025. The MY2024 model-type CSV gives manufacturer x powertrain production. | observed |
| `data/capability_space/curated/mfg_performance_facts.csv` (source `curated_mfg_performance.yml`; the build script turns it into observations) | 56 facts: labor hours per vehicle (Harbour, IMVP), pack price and cost, BatPaC assumptions, and announced capex, capacity, jobs and start-of-production (SOP) dates for US cell plants. | observed / engineering_estimate / modeled, set row by row |
| `data/capability_space/curated/us_light_vehicle_assembly_plants.csv` (source `curated_ownership.yml`) | 96 plants: current, announced, and major closures since 1980. | curated_fact |
| `data/capability_space/curated/us_battery_cell_plants_ownership.csv` (source `curated_ownership.yml`) | 37 cell plants and projects, re-keyed from `outputs/portfolio/pilot_us/battery_chain/research/pipeline_plants.csv`. Adds owner HQ, JV partners and technology licensing. | curated_fact |

## Observed values vs engineering estimates

- **Observed.** Harbour labor hours per vehicle (HPV) by OEM and plant, 2005-2007, and MIT IMVP regional HPV for 1989-90. BNEF pack prices for 2025. Company-announced capex, capacity, jobs and SOP dates. EPA production and fuel economy.
- **Engineering estimates.** The DOE VTO pack-cost series (2008: $1,415/kWh; 2023: $139/kWh, usable basis) is spliced from National Academies figures, DOE presentations and BatPaC. ANL BatPaC (ANL/CSE-24/1) gives pack costs and labor-rate sensitivity. BatPaC's cell yields (89% → 95%) and 35-70 GWh reference plant sizes are **model inputs**, not measured plant performance.
- **Modeled.** Panasonic expects De Soto to be about 20% more productive than Nevada. This is a company expectation, not a measurement.

## Conflicts and comparability traps

1. **Prices are not costs, and the energy bases differ.** BNEF reports 2025 survey prices on a rated-kWh basis: $108/kWh overall, $84/kWh in China, and North America 44% above China. DOE VTO reports costs on a usable-kWh basis. Do not put them on one chart. The China-North America price gap mixes cost capability with margins, subsidies and overcapacity.
2. **Harbour and IMVP measure HPV differently.** Harbour HPV is unadjusted. Supplier-park plants score low because suppliers do part of the work: Toledo's 13.57 is an example. IMVP HPV is standardised. Do not splice the series. The Harbour values come from trade-press accounts; the reports themselves are proprietary.
3. **The convergence story is time-dependent.** The Harbour gap between best and worst OEM fell from 10.51 HPV (2003) to 3.50 (2007). IMVP shows dispersion within regions (Japanese plants in Japan range from 13.2 to 25.9) about as large as the gap between regions.
4. **Ramp evidence is contested.** Panasonic's release says Kansas began mass production in July 2025 with about 32 GWh "in the future". Trade press (Electrive citing Nikkei; seen only in a search snippet) says the near-term target was dropped. Ford Marshall was announced at 35 GWh for 2026 and shipped its first cells in November 2026 at about 20 GWh.
5. **BatPaC's labor sensitivity is small.** Doubling the wage adds 2.6% to the cost of a 100 kWh Ni/Mn pack and 4.1% for LFP (MY2023). This is a model result. It does not show that labor productivity is unimportant, because the model's labor content is assumed.

## Distinctions the brief requires (US auto and battery case)

| Concept | Evidence available | Where | Gap |
|---|---|---|---|
| **Location of production** | Plant city, state and FIPS for assembly and cell plants. EPA "production" means production **for US sale wherever built**. It is not US output. | plant tables; EPA notes | Plant-level output and capacity for vehicle plants (Wards/S&P are licensed). |
| **Ultimate ownership** | `ultimate_owner`, `owner_hq_iso3` and `ownership_type` for each plant. Owners change over time: Chrysler became DaimlerChrysler (DEU) in 1998-2007, then FCA, then Stellantis (NLD). Volvo Charleston is Swedish-HQ but Geely-controlled (about 78.65%, from a search snippet; the report was not opened). AESC is operated from Japan and owned from China. LGES bought out GM at Lansing and SDI bought out GM at New Carlisle. SK On took BlueOval City and Ford took Kentucky. | plant tables | No dated ownership panel. Current-owner HQ is applied to whole histories. |
| **R&D location** | Not in the plant tables. The candidate sources are BEA AMNE, which covers R&D by US affiliates of foreign MNEs (see `cs_bea_io_mne.R`), and patent inventor location (`cs_patents.R`). | other workstreams | Firm-by-location R&D for OEMs is not public, beyond company reports. |
| **IP ownership** | Patent assignee country vs inventor country (PatentsView/OECD). Not yet joined to plants. | `cs_patents.R` | Assignee-to-ultimate-parent harmonisation. |
| **Technology licensing** | `technology_source` and `licensing_arrangement` in the battery table. Ford Marshall: a wholly owned Ford subsidiary using "LFP battery cell knowledge and services provided by CATL" (Ford, 13 Feb 2023). CATL is also reported (press only) at Ford Kentucky LFP and the Tesla Nevada LFP line. EVE has a minority stake plus technology at Amplify. KAN Battery at American Battery Factory. Korean partners supply the cell technology in the JVs. | battery table | Licence terms (scope, royalties, duration, staff secondment) are not public for any plant. |

## Gaps (not filled; no estimates substituted)

- **Krafcik (1988, *Sloan Management Review* 30(1)).** The original NUMMI, Framingham and Takaoka plant figures: no full text was accessible.
- **Harbour/Oliver Wyman HPV after 2008, by OEM.** Not found in readable sources.
- **IEA capex per GWh and build times by region.** The IEA pages returned 403 to the fetch tool. The "70-130% more expensive than China" figure was seen only in a search snippet and is **not** recorded.
- **Observed cell yields and scrap.** No public plant data was found. Only BatPaC assumptions are recorded, and they are labelled as assumptions.
- **Energy intensity of cell manufacturing, vehicle development cycle times, and NHTSA recalls by manufacturer-year.** Not collected in this pass. NHTSA recall data is public and is the easiest of these to add.
- **Plant start years.** Missing for about 20 assembly plants where the source text read did not state one. Several EV start years are also missing.
- **Wikipedia rate limit.** The Wikipedia API rate-limited further extraction, so the plant table is a first pass. Verify it against company sources before publication.

## Open questions

- Should "domestic" be defined by owner HQ, stock listing, or controlling shareholder? Lucid, Microvast, Canadian Solar and AESC are the hard cases.
- Should ownership be panelled by year so it can be joined to EPA manufacturer production and to plant events?
- Which pack-cost series should feed the portfolio pilot: observed prices or BatPaC cost? They answer different questions.
