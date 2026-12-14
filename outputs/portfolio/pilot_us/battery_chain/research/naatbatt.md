# NAATBatt cross-check of the battery chain pipeline (2026-12-13)

**Source.** NAATBatt International and the National Laboratory of the Rockies (NLR, formerly NREL) for the U.S. Department of Energy, *Lithium-Ion Battery Supply Chain Database*, current as of Sept. 22, 2026 (`naatbatt-database-september2026.xlsx`).
- **Licence:** use and copying are free, provided the notice is kept. Credit DOE/NLR/Alliance/NAATBatt in any publication. Do not use their names to endorse products.
- **Location:** the workbook is not tracked. It sits under `data/raw/naatbatt/`, or wherever `OPSI_NAATBATT_XLSX` points.

Tags: **[S]** sourced, **[D]** derived, **[J]** judgement.

## How it is used

NAATBatt is a **lead, not a source**. It covers 636 facility rows across the cell, materials, components, raw-material and recycling sheets. No figure from it enters the model directly. It is used in three ways:

1. **To flag conflicts.** `scripts/62_naatbatt_crosscheck.R` joins NAATBatt to `pipeline_plants.csv` through a hand-checked crosswalk (`config/portfolio/pilot_us/naatbatt_crosswalk.csv`). It writes `naatbatt_conflicts.csv`, which lists status, capacity and chemistry disagreements. Only rows QC'd in 2026 are marked for review.
2. **To find missing plants.** `naatbatt_candidates.csv` lists rows not in the pipeline, above a capacity threshold, with units converted where that is safe.
3. **To locate plants (backlog P22).** `naatbatt_locations.csv` gives coordinates for each pipeline plant, with a precision flag: address or town centroid.

Each flagged item was then checked against primary or dated trade-press sources by four agents, plus one adversarial checker (`naatbatt_verification.csv`, 68 items). The pipeline was edited only where the check supported a change. The edits, with reasons, sources and confidence, are in `naatbatt_pipeline_edits.csv` (45 edits: 27 changed rows, 18 new rows).

## Why NAATBatt cannot be the capacity source

- **Unit labels are unreliable, worst for lithium.**
  - Silver Peak's 5,000 t of carbonate is labelled "contained Li".
  - Spodumene concentrate tonnes are labelled "contained Li" (Piedmont 240,000; Sayona 140,000).
  - Read literally, four "Commercial" US crude lithium rows give about 168 kt LCE, against about 5 kt actually operating.
- **Large cell plants disagree with filings.**
  - Tesla Austin is 10 GWh in NAATBatt, against more than 40 GWh reported.
  - Panasonic De Soto is 5 GWh, against 32 GWh.
  - Panasonic's operating Nevada lines are missing.
- **Statuses lag.** Only 37 of 119 cell rows were QC'd in 2026. Several 2022-23 statuses are stale (Syrah, BASF Battle Creek).
- **No real ownership data.** Ownership is HQ country only: AESC is coded Japan, and there are no CATL or EVE licence links. There are also no costs, emissions or completion probabilities.
- **North America only.** It says nothing about Korean, Japanese, Chilean or Argentine partner supply.

## Effect on the baselines (trusted expected output, central case; slip case in brackets)

| Stage | 2030 before -> after | 2035 before -> after | Main drivers |
|---|---|---|---|
| LFP cells (GWh) | 81.2 -> 92.9 (50 -> 61.6) | 89.4 -> 102.2 (61.2 -> 73.9) | **Up:** three of four StarPlus 1 lines converted to LFP (+25 GWh, [J] equal-lines split); Samsung SDI New Carlisle back under construction for ESS (27 GWh, LFP [J]).<br>**Down:** Lansing nameplate 50 -> 35 GWh, though it is now ramping; LGES Queen Creek LFP paused; Ford Kentucky now under construction with a CATL licence (trust 0.5). |
| NMC cells (GWh) | 245 -> 224 | 271 -> 247 | StarPlus 1 lines moved to LFP; Tesla Austin 100 GWh x 0.4 -> 40 x 0.8. NMC supply still exceeds NMC demand, so `dom_share` stays 0.90 / 0.65. |
| NMC CAM (kt) | 74.6 -> 73.9 (41.6 -> 38) | 97 -> 96.2 (53 -> 49.6) | BASF Elyria 7.3 -> 2.5 kt; new 6K Energy Jackson row at p 0.5. Tesla Austin cathode stays at the GCIM 100 kt nameplate (low confidence; see the caveats below). |
| LFP CAM (kt) | 4.6 -> 8.8 (0 -> 0) | 4.9 -> 10.5 (1 -> 2.5) | The unidentified GCIM Michigan 15 kt row is now Mitra Chem; new Wildcat/EnergyX Hooks TX row (announced). |
| pCAM (kt) | 7.6 -> 0 (1.3 -> 0) | 8.1 -> 1.0 (2.4 -> 0) | Ascend Apex 1 went through Chapter 11; the unfinished plant was sold to its contractor (Jun 2026) and has no battery operator. |
| Graphite (kt) | 28 -> 29.6 (5.2 -> 5.1) | 42 -> 45.3 (13.9 -> 15.1) | Graphite One Ohio moved to pre-FID; new Birla Carbon SC row (announced); Anovion paused; Graphex paused (trust 0, no trusted effect). |
| Lithium (kt LCE) | 76 -> 80 (27 -> 28) | 101 -> 122.6 (55 -> 60.3) | New rows: Element3 (ramping), Mariana (under construction), Lilac, Exxon, Smackover Franklin, Lithium Universe Brownsville, CTR. The 2035 gain is mostly Exxon (75 kt x 0.15) and Franklin (70 kt x 0.1). SWA slips to 2029. The Silver Peak unit error is now fixed in the plant row itself, not only in a note. |

## Not changed (and why)

- **Partner baselines.**
  - NAATBatt adds Canadian capacity: NextStar Windsor 49.5 GWh operating, PowerCo St. Thomas under construction (SOP 2029), Vianode St. Thomas, NMG Bécancour, Nemaska and other Canadian converters.
  - The checked central partner LFP cell figure for 2030 equals the current 5 GWh placeholder [J]. A 2035 rise to about 7 GWh is within the placeholder's uncertainty.
  - A Canada-specific partner lever would be a model change, not a data fix. It belongs under backlog item P20.
- **Tesla Austin cathode (M02)** stays at the GCIM 100 kt nameplate with util 0.4, now marked ramping from 2026.
  - NAATBatt says 30 kt. A secondary source implies about 16 kt from 10 GWh of initial output. Neither is a disclosed capacity.
  - This is the largest single uncertainty in domestic NMC CAM: 16 kt would cut 2030 trusted NMC CAM by about 17 kt.
- **SK On Commerce:** part of the NMC lines is converting to LFP for ESS, but the split is not disclosed. The row stays NMC; an LFP carve-out of about 3 GWh would be [J].
- **Redwood cathode, Rivian Georgia, ElevenEs, Lyten, Pomega, Tesla Fremont, Amsted, Albemarle Magnolia, BHE CalEnergy:** refuted, unverifiable, or double-counting risks. See `naatbatt_verification.csv`.

## Other findings

- **Electrolyte (backlog P19).** US liquid-electrolyte capacity in NAATBatt (`naatbatt_components.csv`), in kt/yr where the unit is usable:

  | Status | Korean | Japanese | Chinese | US |
  |---|---|---|---|---|
  | Operating | 150 | 17 | – | – |
  | Under construction | 86 | – | 200 (Tinci) | 12 |
  | Planned | 270 | – | 300 | 10 |

  - 7 of 26 rows have no capacity.
  - Electrolyte is not a binding domestic gap if Korean and Japanese suppliers are trusted. The LiPF6 salt is not covered and still needs a trade trace.
- **Jobs (`naatbatt_workforce.csv`).** Announced workforce per unit of capacity, for plants of at least 5 GWh or 5 kt:
  - LFP cells: 65 jobs/GWh (n = 9).
  - NMC cells: 67 jobs/GWh (n = 15).
  - LFP CAM: about 10 jobs/kt (n = 7).
  - Graphite: about 7 jobs/kt (n = 14).

  These corroborate `outcomes.jobs_per_unit` (cells 60, LFP CAM 6, graphite 7.5 / 13). The LFP CAM value may be low; the range in `jobs.md` should be read as 5-12. The headcounts are mostly announcements, so this is a range check, not a replacement. The lithium figures are distorted by unit-label errors and are not used.
- **Locations (backlog P22).** 80 of 85 pipeline plants have NAATBatt coordinates: 52 at address level and the rest at town centroids. For 15 plants NAATBatt names a different city from the model (`site_differs`). Examples:
  - Graphite One: Warren vs Conneaut.
  - Epsilon: Wilmington vs Leland.
  - ReElement: Noblesville vs Marion.
  - KORE Power: Buckeye vs Coolidge.
  - HL-GA: the Savannah Metaplant proxy.

  Check these before assigning commuting zones or grid factors.
- **Remaining flags.** After the edits, `naatbatt_conflicts.csv` still flags 27 plants for review. Each was checked, and the pipeline keeps the primary-source value. Examples:
  - Tesla Austin cells: 40 GWh vs NAATBatt 10.
  - Panasonic De Soto: 32 vs 5 GWh.
  - Redwood: NAATBatt "Commercial" status is facility-level.
  - Smackover Franklin: the PEA's 70 kt vs NAATBatt's 100 kt.

  Rerun `scripts/62` against each new NAATBatt release and review only the rows that change.

## Caveats

- Several facts rest on secondary or trade-press sources and are tagged [J] in the plant rows:
  - Kokomo line split;
  - New Carlisle chemistry and capacity;
  - Tesla 4680 output;
  - Tesla Nevada LFP ramp;
  - Exxon phase-1 size.
- The Arizona LFP plant's status after March 2025 rests on one local report, summarised by CapexWire.
- The crosswalk is hand-maintained. `scripts/62` stops if a crosswalk ID is not in the workbook, and warns if a pipeline plant has no crosswalk row.
