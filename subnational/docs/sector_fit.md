# Technology x stage fit (sector_fit)

`scripts/sector_fit.py --tech batteries|solar|electric_grid` connects the Opportunity Security Indices nodes (technology x six
supply-chain stages, `data/reference/posture_node_attributes.csv` in the main repo) to the AIZ candidate
geographies. For every candidate and stage it answers: is this stage already here, is it coming, and could the
place host it? The national choices in OSI (which nodes the US should secure, compete in or deploy) can then be
joined to the places best placed to host each node.

## Evidence

| evidence | source | rule |
|---|---|---|
| Plants | Clean Investment Monitor facilities | operating vs pipeline (under construction + announced); cancelled and retired dropped; sized by capex (2024 USD) |
| Specialisation | QCEW location quotients | LQ >= 1.25 with >= 500 jobs in the stage's industries |
| Adjacency | plants of neighbouring stages | stage-specific distance: 10 mi for supplier-park stages (battery components to cells), 50 mi for customer pull (cells to EV plants, solar cells to modules), 150 mi otherwise |
| Site | OSM industrial clusters (industrial_zone) | a cluster at least as large as the median cluster that the stage's existing plants sit in |

The plant rules follow Bruegel's European Clean Tech Tracker and its Transatlantic Clean Investment Monitor
series:
- track plants from announcement through construction to operation;
- measure them by investment where there is no capacity figure;
- keep cell fabrication apart from module and pack assembly.

The tracker publishes country-level figures only, with no regional analysis and no stated data licence.
It is used here as method guidance, not as data.

## US choice per node (posture join)

Each stage carries the US choice for its OSI node, read from the posture bundle in this repository
(`dashboard/public/data/posture/posture-detail-USA.*.json`; set `OSI_ROOT` to read another checkout). The
choices use the AIB Explorer's terms: Secure, Preserve, Catch Up, Partner and Watch. At Deployment & Use the
choice is a High, Medium or Low deployment priority (posture schema 3, PR #422). That priority is about
deploying more, not about where the equipment is made.

`<tech>_node_homes.csv` puts the two together. For each stage it gives:
- the choice;
- how many candidates are Established, Emerging and Ready;
- the top names in each group;
- a `home_gap` flag, for example "domestic choice, no hosts found" or "Partner choice, but a sizeable
  domestic base exists".

Secure, Preserve and Catch Up need domestic hosts. Partner relies on trusted partners. Watch is a low
domestic priority.

| technology | Extraction | Refining | Components | Assembly | Deployment | Recovery |
|---|---|---|---|---|---|---|
| Batteries | Partner | Secure | Preserve | Preserve | Medium deployment priority | Catch Up |
| Solar | Watch | Watch | Watch | Preserve | Medium deployment priority | Not assessed |
| Electric Grid | Watch | Watch | Preserve | Preserve | Medium deployment priority | Not assessed |

(US posture bundle `posture-detail-USA.a55df8bb.json`, created 2026-12-14, engine commit 59b8755f; the join
reads whichever bundle is in `dashboard/public/data/posture/`, so rerun `sector_fit.py` after each re-export.)

## Plant sources

| source | stages | status |
|---|---|---|
| Clean Investment Monitor | battery and solar stages | operating / under construction / announced; capex |
| EIA-860M generating plants (August 2026) | battery and solar Deployment & Use: plants with operating MW and planned or under-construction MW, by primary technology (Batteries; Solar Photovoltaic) | operating if any MW operate; capacity summed per region (`capacity_from: plants`) |
| EPA GHGRP reporters (by NAICS) | grid refining (copper and non-ferrous smelting 331410, primary aluminium 331313) and components (rolling and drawing) | operating only |
| USGS active mines and mineral plants (2003) | extraction: Established | `scripts/fetch/usgs_minerals.py`; only mines, not processing plants |
| USGS MRDS deposits (producers, past producers, prospects; mostly before 2005) | extraction: Ready (a resource signal, not a plant) | same script; occurrences dropped |
| NAATBatt Li-ion Battery Supply Chain Database (DOE/NLR/NAATBatt, September 2026) | battery assembly: cell capacity, GWh/yr | `scripts/fetch/plant_capacity.py --file <downloaded workbook>` places each cell and module/pack plant by its own coordinates |

Both USGS sources are old:
- a mine active in 2003 may have closed;
- mines opened since 2003 are missing;
- new lithium, nickel and graphite projects appear only in CIM, under Refining.

The solar "extraction" sites are industrial silica sand, not the high-purity quartz that polysilicon needs.

**Battery capacity (NAATBatt).** Cell and module/pack plants with a capacity in GWh or MWh per year are placed
by their own coordinates:
- Commercial and Precommercial plants count as operating.
- Under construction, Planned and Paused plants count as pipeline.
- Canceled and Bankrupt plants are dropped.

The assembly stage sums **cells only** (`capacity_layers`), because packs are built from cells. US totals:
299 GWh/yr operating and 469 GWh/yr in the pipeline. Bruegel's Transatlantic Clean Investment Monitor put
operating US cell capacity at about 200 GWh in March 2025.

NAATBatt capacity of 1 GWh/yr or more counts as plant evidence alongside CIM: pilot lines below that do not.
`sources_differ` flags the regions where the two sources disagree on a plant's status or location. Examples:
- **Washington Court House, OH:** NAATBatt places the Honda-LG cell plant here; CIM files it under Columbus.
- **Kokomo and Kankakee:** CIM lists the plants as operating; NAATBatt lists them as pipeline.

Refining capacities are reported in mixed tonnage units and are not summed.

**Licence.** NAATBatt is free to use and copy provided its full notice travels with every copy of the data, and
publications must credit DOE / National Laboratory of the Rockies (NLR) / Alliance for Energy Innovation /
NAATBatt International. Downloading it requires registration. For both reasons, the plant-level rows stay in
`data/interim` (not tracked); only candidate totals appear in `outputs/`, with the credit.

`plant_source: none` marks a stage judged without plant data: workforce, signals and site only. Its labels
never reach Established or Emerging. Grid assembly (transformers, switchgear, cables) and grid deployment work
this way.

Stages with neither plants nor `plant_source: none` are "Not covered": extraction until the USGS file
exists, and solar and grid recovery.

## Stage map (batteries)

`config/sector_fit/batteries.yml`. CIM subcategories map onto OSI layers:
- lithium chemicals -> refining:li-chemicals;
- nickel, cobalt and manganese sulfates -> refining:cathode;
- graphite -> refining:anode;
- cells -> assembly:cells;
- modules and packs -> assembly:modules-packs;
- grid battery storage -> deployment.

CIM's "EAM"/"AAM" subcategory mixes cathode, anode, electrolyte, separator, foil, binder and recycling firms.
These are split by company in `config/sector_fit/cim_battery_materials_companies.csv`, which was curated from
company names and public profiles. Its `confidence` column says how sure each assignment is; check
low-confidence rows before quoting a layer.

## Labels

| label | meaning |
|---|---|
| Established | an operating plant in the stage |
| Emerging | under-construction or announced plants only |
| Ready | no plant, but a fitting site + a local signal (specialised industry, chemical complex, queued projects, high-voltage network) + neighbouring-stage plants (stages without an adjacency rule: site + signal) |
| Partial | fitting site + one of the two (stages with an adjacency rule only) |
| Site only | fitting site only |
| Weak | none of these |
| Not covered | no plant data for the stage (batteries: extraction) |

The evidence score (0-100) is the mean percentile rank of four components:
- own-stage capex (pipeline at half weight);
- the stage's highest LQ;
- adjacent-stage capex;
- the largest fitting site (or, for storage, queued MW).

It ranks candidates within a stage only.

## Findings that shaped the rules

- **Grid proximity is reported, not required.** Only 24-40% of existing battery plants sit within 3 mi of a
  >= 230 kV line or substation in OSM. Large loads often take 115-161 kV service or get new lines. The Phase 1
  grid rule therefore does not describe where these plants locate. `fitting_sites_near_hv_n` keeps the count.
- **Cell plants set the assembly site bar.** Their median cluster is about 250 acres, against about 140 for
  module and pack plants.
- **OSM misses some greenfield sites.** About 70% of plants match a mapped cluster within 1 mile, and
  gigafactories built since 2022 are often unmapped or mapped small. The site bar is therefore a floor, not a
  footprint.

## Validation (December 2026 run)

Assembly:
- **Established:** the current battery belt, including Greensboro (Toyota), Reno (Tesla), Kansas City KS
  (Panasonic), Elizabethtown (BlueOval SK), Holland, Battle Creek (Ford), Jefferson GA (SK), Kokomo,
  Youngstown and Nashville.
- **Emerging:** Savannah (Hyundai-LG), the Jackson TN area (BlueOval City), Florence SC and Bowling Green
  (AESC), and Lansing.
- **Ready** (no plant yet): Southern and Midwest auto-parts regions near existing plants, such as San
  Antonio, Huntsville, Knoxville, Fort Wayne and Elkhart.

## What the Explorer shows for a region

For each region and step, `<tech>_candidate_stage.csv` carries the evidence behind the label:
- the plants;
- every industry of the step with its LQ and jobs (`naics_detail`);
- the local signals;
- the neighbouring plants and the rule they were counted under;
- the fitting sites (and how many sit within 3 mi of >= 230 kV);
- the evidence score's components (`score_plants`, `score_workforce`, `score_neighbours`, `score_site`, `score_signal`), each a 0-100 percentile within the step.

`outputs/explorer_geo/region_metrics.csv` adds the region's own indicators:
- workforce;
- the high-voltage network;
- generation and queue;
- power price;
- heavy-industry emissions;
- industrial land.

`hv_lines.geojson` holds the transmission lines of 230 kV and above (EIA U.S. Energy Atlas) for the map. The
Explorer's region drawer turns these into a checklist of the rule's criteria, with the score's bars, the
indicators and the national choice.

## Adjacency rules from the co-location check (December 2026)

US battery plants (CIM) were compared with a random baseline weighted by manufacturing employment:
- **Components sit next to cell plants.** Electrolyte, separator and foil plants sit within 10 mi of a cell
  plant 12-13 times as often as random, but they show little pull at 50-150 mi.
- **Cells and packs share campuses.** 46 of the 90 multi-layer campuses are cell + module/pack. Cells follow
  vehicle assembly and auto specialisation (NAICS 3361 at 2.6x the baseline).
- **Lithium chemicals sit away from cells:** 0.3x at 50 mi. They follow resources and chemical complexes.

The stage configs encode these patterns:
- a 10 mi radius between components and assembly;
- EV plants within 50 mi as customers of assembly;
- a chemical-complex signal for refining and components.

## Gaps

- **Extraction:** USGS data is from 2003-2005. A current mine list would replace it, for example the USGS
  Mineral Industry Surveys or state geological surveys.
- **Recovery:** relies on the company list; EPA's lithium-ion recycler list would add plants.
- **Capacity:** only battery cell capacity (GWh) is covered so far. Gaps:
  - refining tonnages are not summed;
  - solar (GW) and grid capacity have no open plant-level source (SEIA's map refuses automated access).
- **Europe:** the EU prototype has no plant-level clean-tech layer yet; Bruegel's plant data is not openly
  licensed.
