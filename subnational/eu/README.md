# AIZ Landscape Assessment — Europe Phase 1 prototype

A first pass at the framework's **Phase 1 national screening** for Europe. It runs the US pilot's three
screens over eight EU countries, reusing the pilot's OSM classification, clustering and distance code
(`../scripts`, the US pilot in the parent folder). Phase 2 ratings, tiers and research are **not** built for Europe.

**Results:** NUTS3 build in `outputs/`, FUA build in `outputs/fine/` (same file names). `outputs/phase1_summary.md` (counts and the largest shortlisted candidates),
`outputs/phase1_screening.csv` (every candidate, its measures, the pass/fail flags and the reason),
`outputs/focal_zones.csv` (up to three eligible industrial clusters per calibrated-shortlist candidate),
`outputs/eu_candidates.geojson` (open it in QGIS) and `outputs/phase1_map.png`.

## Scope

DE, FR, IT, ES, PL, NL, SE, CZ (`config/framework_eu.yml`). Excluded: France's outermost regions,
the Canary Islands, Ceuta and Melilla (they are off the continental grid).

## Candidate geographies

| US pilot | Europe prototype |
|---|---|
| county | NUTS 2024 level-3 region (801 in scope) |
| CBSA / metro division, split at state lines | Eurostat **metropolitan region** (NUTS3 approximation of a functional urban area of 250,000+ people), split at the partner-region boundary |
| non-metro counties by FCC economic area within each state | non-metro NUTS3 grouped by NUTS2 within the partner region |
| state partner | **regional partner** at the level that holds economic-development powers: DE Land and FR région (NUTS1); IT regione, ES comunidad autónoma, PL voivodeship, NL provincie (NUTS2); SE län and CZ kraj (NUTS3) |

That gives 333 candidates (202 metro, 131 non-metro). For example, Prague splits into the city and the
Středočeský kraj part, because they are two kraje.

## Screens (same thresholds as the US pilot unless noted)

| screen | rule | source |
|---|---|---|
| Industrial land | a contiguous cluster >= 100 ac (40 ha), or >= 500 ac (202 ha) of mapped industrial land | OSM industrial/port land use, via the Overture Maps extract |
| Critical infrastructure | a >= 100 ac cluster within 3 mi (4.8 km) of a >= **220 kV** substation or line (US: 230 kV; Europe's classes are 220 and 380/400 kV) | OSM power data, via Overture |
| Industrial opportunity | >= 5,000 manufacturing jobs; or manufacturing LQ >= 1.25 (against the EU-27 share) with >= 2,000 jobs; or >= 1 Mt CO2e from heavy-industry assets | Eurostat `nama_10r_3empers` (2023); Climate TRACE assets (2024) |

The US pilot's fourth opportunity path (>= $250M of clean-tech manufacturing investment, from the Clean
Investment Monitor) is left out because there is no open European equivalent (see "Gaps").

## Results (run 2026-12-11)

**With the US floors as written, 321 of 333 candidates pass (96%; US pilot 35%).** The screens are not
broken. European candidates are simply much bigger: the median candidate has 738,000 people, against 62,000
in the US pilot (11.9×). A NUTS3-based region nearly always holds 5,000 manufacturing jobs and 500 acres of
industrial land. OSM land-use mapping is also much denser in Europe: 248,000 industrial polygons, 7,176
clusters of 100 ac or more, and 4,586 of those within 3 mi of 220 kV.

**Size-calibrated screen (the headline; columns `*_cal` and the map).** The area-total floors (total
industrial acres, and manufacturing jobs in both opportunity paths) are multiplied by 11.9, the EU/US ratio
of median candidate population. The site-level tests stay as written: a ≥100 ac cluster within 3 mi of
220 kV is a site whatever the size of its region, and ≥1 Mt of heavy-industry emissions marks an anchor.
Result: **193 of 333 shortlisted (58%), holding 82% of manufacturing jobs.** By country: CZ 14/14, PL
30/37, DE 67/97, IT 31/49, ES 21/34, FR 17/56, SE 6/21, NL 7/25. Opportunity is the screen that binds.
Infrastructure fails in only 9 places (islands, Wiesbaden, Mainz, Alkmaar, Nowy Sącz, among others).

Two alternatives were tried and rejected:
- Scaling the site floors as well dropped Stuttgart, Wolfsburg (its 5,270 ac plant has only one eligible
  cluster at 800 ac), Taranto and Norrbotten.
- Matching the US 35% share needed a ×40 job floor (about 200,000 jobs), which leaves only the
  heavy-industry anchor path.

Spot checks on the calibrated screen:
- In: Rotterdam, Duisburg, Marseille, Tarragona, Taranto, Norrbotten (H2 Green Steel, HYBRIT), Ostrava,
  Śląskie, Wolfsburg, Stuttgart.
- Just out (about 56,000–59,000 jobs, LQ below 1.25, no 1 Mt anchor): Dortmund, Leipzig, Bochum, Vigo,
  Bari.

Treat this cut line as a choice, not a finding. The finer geography below avoids it.

## Finer geography: functional urban areas (outputs/fine/)

`build_geography_fine.py` rebuilds the candidates from municipalities (LAU 2023, about 71,000 in scope):
- **Urban candidates:** Eurostat/OECD functional urban areas (a city of 50,000+ people and its commuting
  zone), split at partner-region boundaries.
- **Other candidates:** the municipalities of each NUTS3 region that lie outside any FUA.

That gives **1,095 candidates** (461 FUA parts from 416 FUAs, plus 634 remainders), with a median population
of 182,000: 2.9x the US pilot, down from 11.9x. The US floors then apply as written.

**Result: 736 of 1,095 shortlisted (67%), holding 88% of manufacturing jobs.**
- By country: CZ 25/26, FR 135/164, SE 27/35, PL 89/119, ES 80/116, IT 120/190, DE 224/375, NL 36/70.
- Infrastructure now binds: it is the only failed screen for 139 candidates, and opportunity for 85.
- Spot checks: the regions just below the NUTS3 calibrated line now pass (Dortmund, Leipzig, Bochum, Vigo,
  Bari), as do Wolfsburg, Ingolstadt, Taranto, Dunkerque and Szczecin.

**Why 67%, not the US 35%:** mostly the size mix, with Europe's denser manufacturing on top. By population
band, shortlisted shares are:

| candidate population | US pilot | EU (FUA build) |
|---|---|---|
| under 50k | 13% (581 candidates) | 13% (92) |
| 50k–100k | 25% (304) | 33% (183) |
| 100k–250k | 49% (254) | 71% (444) |
| 250k–500k | 77% (90) | 89% (255) |
| over 500k | 97% (137) | 100% (121) |

Most US candidates are micropolitan areas under 100,000 people. FUAs start at a 50,000-person city, so small
European towns sit inside NUTS3 remainders instead. Where the two overlap in size, Europe passes more often,
mainly on opportunity: manufacturing is 14% of EU-27 employment, roughly 8% in the US. The size-calibrated
variant (floors x 2.9) shortlists 516 (47%).

**How each input reaches the FUA geography:**
- **Land, plants, clusters:** placed directly by location (`osm_industrial_land__polygons.csv`, Climate
  TRACE points, clusters).
- **Manufacturing jobs:** Eurostat publishes them only by NUTS3, so each region's jobs are shared out to its
  municipalities by population. A candidate's job count is an estimate, and its LQ is a population-weighted
  mix of its NUTS3 LQs. That is the main weakness of this build. National municipal employment data (for
  example the German Bundesagentur für Arbeit or the French INSEE Flores) would fix it country by country.
- **Municipal population:** the larger of the 2023 and 2024 GISCO values. 2024 has none for FR and ES, and
  the 2023 Italian values are broken.
- **FUA slivers:** FUA parts under 10,000 people are returned to the remainders. These are mostly edge
  artifacts of the 1:100k FUA outlines (for example "Paris (Grand Est part)", 2,600 people).

Recommendation: use the FUA build for any Phase 2 work. It matches the US pilot's commuting-zone logic and
needs no rescaled floors.

## Sources and licences

| source_id | source | licence |
|---|---|---|
| geography | GISCO NUTS 2024 boundaries (1:3M); Eurostat NUTS 2021–2024 workbook (names, metropolitan typology); `demo_r_pjanaggr3` population | © EuroGeographics (boundaries); Eurostat free re-use with attribution |
| eurostat_employment | Eurostat `nama_10r_3empers`: employed persons, NACE C, B-E and total, 2023 and 2019 | Eurostat free re-use with attribution |
| climate_trace | Climate TRACE API v6 assets: the manufacturing sector plus oil and gas refining, CO2e (100-yr GWP), 2024 | CC BY 4.0 |
| osm_industrial_land, osm_grid | OpenStreetMap via the Overture Maps base theme (land_use, infrastructure; the original OSM tags are kept) | ODbL 1.0 |
| (QA only) | EU ETS verified emissions 2024 by installation (Union Registry) | EC re-use policy |

Each source writes a manifest to `data/interim/<source_id>__source.json`.

## Rebuild

```bash
python scripts/build_geography.py
```

```bash
python scripts/fetch/eurostat_employment.py
```

```bash
python scripts/fetch/climate_trace.py
```

```bash
python scripts/fetch/osm_eu.py
```

```bash
python scripts/screen_phase1.py
```

FUA build (after the steps above):

```bash
python scripts/build_geography_fine.py
```

```bash
python scripts/screen_phase1.py --geo fine
```

`osm_eu.py --polygons-only` rewrites just the polygon table the FUA build needs (a few minutes).

Run these from `subnational/eu/`. The fetch scripts cache raw downloads under `data/raw/` (or under `$AIZ_DATA_ROOT/eu/data/raw/`; see the module README). `osm_eu.py` reads only the Overture row
groups that overlap the pilot countries (anonymous S3; tens of minutes on first run).

## Departures from the US pilot, and why

* **OSM is read from Overture, not the Overpass API.** This machine is permanently banned from
  overpass-api.de, likely after the US pilot's national pulls. Overture is OSM-derived, keeps the OSM
  tags, and is published for bulk download.
* **Heavy-industry emitters come from Climate TRACE, not a reported register.** The EEA Industrial
  Emissions Portal (E-PRTR), the natural source, returned 503 on 2026-12-11. The EU ETS registry
  gives operator contact addresses, often a head office, so it would put plants in the wrong region.
  Climate TRACE country totals are within ±30% of EU ETS industrial emissions
  (`data/interim/climate_trace__qa_ets.csv`), but its estimates are modelled and it under-covers
  chemical plants. Swapping in E-PRTR once EEA is back is a one-script change.
* **Manufacturing jobs are total NACE C only.** Eurostat has manufacturing employment at NUTS3 for
  all eight countries but no subsector detail (the US pilot uses QCEW at NAICS 3-4 digit). That is
  fine for Phase 1 but limits the Phase 2 sector-fit work.
* **Restricted-site and extractive filters** add German, French, Italian, Spanish, Polish, Dutch,
  Swedish and Czech keywords for military, research and nuclear sites, mines, quarries and solar/wind
  parks to the US lists.

## Gaps before Phase 2

* **Clean-tech investment pipeline** (US: Clean Investment Monitor). Candidates: IEA Hydrogen
  Production Projects database, battery-gigafactory trackers, EU Innovation Fund and IPCEI project
  lists, or fDi Markets (commercial).
* **Readiness-system inputs** (US: the Electro-Industrial readiness system). No European equivalent;
  OSI national scores plus regional data would stand in.
* **Partner capacity**: Smart Specialisation strategies, Kohesio (geolocated cohesion projects),
  State Aid Transparency awards, and any Net-Zero Industry Act acceleration-valley designations.
* **Power capacity**: grid-congestion maps exist for some countries (the Netherlands most fully),
  which is better than anything in the US; there is no EU-wide layer.
* **Permitting**: Natura 2000 and EEA air-quality zones are EU-wide.
* **Land**: CORINE Land Cover "industrial or commercial units" as an EU-wide cross-check on OSM.

## Caveats

Screening grade only, as in the US pilot. OSM shows land *use*, not zoning or vacancy, and mapping
completeness varies by country. Proximity to high-voltage lines is not capacity. Metropolitan regions
are built from whole NUTS3 regions, so large NUTS3 units (Sweden's län, Poland's subregions) make
some candidates coarser than US commuting zones.
The restricted-site screen (military, airports, prisons) trimmed nothing, because Overture land-use
features rarely carry names. Focal clusters may therefore include airport or base land: check them before
anyone uses them.
