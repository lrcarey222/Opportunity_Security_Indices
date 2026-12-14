# Technology x stage fit (sector_fit)

`scripts/sector_fit.py --tech batteries` connects the Opportunity Security Indices nodes (technology x six
supply-chain stages, `data/reference/posture_node_attributes.csv` in the main repo) to the AIZ candidate
geographies. For every candidate and stage it answers: is this stage already here, is it coming, and could the
place host it? The national choices in OSI (which nodes the US should secure, compete in or deploy) can then be
joined to the places best placed to host each node.

## Evidence

| evidence | source | rule |
|---|---|---|
| Plants | Clean Investment Monitor facilities | operating vs pipeline (under construction + announced); cancelled and retired dropped; sized by capex (2024 USD) |
| Specialisation | QCEW location quotients | LQ >= 1.25 with >= 500 jobs in the stage's industries |
| Adjacency | CIM plants of neighbouring stages | within 150 miles of the candidate's centroid |
| Site | OSM industrial clusters (industrial_zone) | a cluster at least as large as the median cluster that the stage's existing plants sit in |

The plant rules follow Bruegel's European Clean Tech Tracker and its Transatlantic Clean Investment Monitor
series:
- track plants from announcement through construction to operation;
- measure them by investment where there is no capacity figure;
- keep cell fabrication apart from module and pack assembly.

The tracker publishes country-level figures only, with no regional analysis and no stated data licence.
It is used here as method guidance, not as data.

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
| Ready | no plant, but a fitting site + a local signal (specialised industry; for storage, queued projects) + neighbouring-stage plants |
| Partial | fitting site + one of the two |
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

## Gaps

- **Extraction:** no mine data; USGS MRDS/USMIN would fill it.
- **Recovery:** relies on the company list; EPA's lithium-ion recycler list would add plants.
- **No capacity (GWh) data:** a GWh figure per plant, from company filings or a commercial tracker, would
  allow capacity-vs-demand views like Bruegel's.
- **Europe:** the EU prototype has no plant-level clean-tech layer yet; Bruegel's plant data is not openly
  licensed.
