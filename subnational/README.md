# Sub-national module: AIZ Landscape Assessment

This module ranks places *within* countries as candidate AIZs, using the *AIZ Landscape
Assessment Framework*. It has two parts:

- **United States national pilot** (this folder): all three framework phases, covering every US county.
- **Europe Phase 1 prototype** ([`eu/`](eu/README.md)): the Phase 1 national screening for eight EU countries,
  reusing the US code.

Python 3.12 (`pip install -r requirements.txt`). Unlike the rest of the repository it is not R: it was
built as a standalone project and moved here in December 2026.

**Data is not in git.** Raw downloads, interim tables and the SQLite db total about 1 GB. Small result files in
`outputs/` and `eu/outputs/` are tracked. Two environment variables point the scripts at local data:

| variable | what it points to | default |
|---|---|---|
| `AIZ_DATA_ROOT` | a folder holding `data/`, `db/` and `eu/data/` (for example, the original `AIZ-Landscape-Assessment` folder) | this folder |
| `EIG_ROOT` | a checkout of the Subnational Electro-Industrial Readiness System ([lrcarey222/Electro-Industrial-Geos](https://github.com/lrcarey222/Electro-Industrial-Geos)) | `../../Electro-Industrial-Geos` |

```powershell
$env:AIZ_DATA_ROOT = "C:/path/to/AIZ-Landscape-Assessment"; $env:EIG_ROOT = "C:/path/to/Electro-Industrial-Geos"
```

`scripts/assess.py` writes its tables back into the db under `AIZ_DATA_ROOT`, so point it at a copy if you
want to keep the original untouched.

## Technology x stage fit (batteries, solar, electric grid)

`scripts/sector_fit.py --tech batteries|solar|electric_grid` links the OSI technology x stage nodes to US
candidates, joins the US choice for each node from the OSI posture bundle, and lists the best-placed hosts
(`<tech>_node_homes.csv`). For each stage, every candidate is labelled Established, Emerging, Ready, Partial, Site only or Weak.
The labels rest on four kinds of evidence: plants (Clean Investment Monitor, by status), industry
specialisation (QCEW), neighbouring-stage plants and site size. The plant rules follow Bruegel's European Clean
Tech Tracker.

Results are in `outputs/sector_fit/` (`batteries_summary.md` to start). The method, findings and gaps are in
[docs/sector_fit.md](docs/sector_fit.md). Run it after `assess.py`, because it reads the shortlist and tiers.
Extraction uses USGS mines and deposits (`scripts/fetch/usgs_minerals.py`, run before `sector_fit.py`). Battery
cell capacity (GWh/yr) comes from the NAATBatt database. Someone has to register to download it; then run
`scripts/fetch/plant_capacity.py --file <workbook>`. Plant rows stay local; outputs carry candidate totals,
credited to DOE/NLR/Alliance/NAATBatt.

## In the Explorer: "Where in the US"

The stage fit is shown at `/countries/USA/places`, and the US country profile links to it. The page has:
- technology and step pickers;
- the US choice for the step;
- a map of the regions, with optional plant markers and >= 230 kV lines;
- a sortable ranked table, whose bars show either the step's evidence components or the AIZ Fit and Readiness ratings;
- a drawer for each region, showing what makes its label for the step: the criteria, workforce, sites, neighbouring plants, the region's grid and power indicators, the national choice, and the region's AIZ ratings with their drivers.

Deployment uses EIA-860M plants (MW).

Rebuild after the stage fit, or after a posture re-export:

```bash
python scripts/sector_fit.py --tech batteries
```

```bash
python scripts/sector_fit.py --tech solar
```

```bash
python scripts/sector_fit.py --tech electric_grid
```

```bash
python scripts/export_explorer.py
```

`export_explorer.py` reads only tracked files and writes `dashboard/public/data/subnational/` (contract:
`dashboard/src/subnational/contract.ts`). `scripts/export_geo.py` writes the region centroids and state outlines
it uses (`outputs/explorer_geo/`). It needs the local data, and is rerun only when the candidate geography changes.

## US national pilot

A reproducible database and pilot candidate comparison for the *AIZ Landscape Assessment Framework*,
covering every US county (50 states + DC). It builds on the Subnational Electro-Industrial Readiness
System (`../Electro-Industrial-Geos`, V2), which it reads in place.

**Start here:** `outputs/aiz_candidate_comparison.xlsx` (the comparison in the framework's layout,
the tiers, ratings with drivers and confidence, focal industrial zones, data gaps and engagement),
`outputs/priority_tiers.md`, and the profiles in `outputs/profiles/`. The method is in
`docs/methodology.md`; tables and metrics are in `docs/data_dictionary.md`.

## Pilot results (November 2026)

1,366 candidate geographies → **479 shortlisted** → **Tier 1: 67**, Tier 2: 270, Tier 3: 142.
The top of Tier 1: Augusta (GA portion), Kansas City (KS portion), Lexington KY, Richmond VA, Augusta
(SC portion), Toledo, LaGrange GA, Reno, Beaumont-Port Arthur, New Orleans. Eight Tier 1 candidates
have researched profiles with cited sources; the weakest readiness dimension across Tier 1 is usually
Proactive State Partner, then Permitting and Power.

Two Datawrapper series are prepared in `outputs/datawrapper/`, both in the NEIS team folder "AIZ Landscape
Assessment – methodology explainer" with the NEIS theme (links in `outputs/datawrapper/links.md`):

- a 12-chart explainer stepping through the method (`scripts/datawrapper/prepare_explainer.py` builds the data
  and copy; `build_explainer.py` creates the charts with a `DATAWRAPPER_API_KEY`);
- 14 reference charts of rankings and descriptive statistics (`prepare_rankings.py`, then
  `build_explainer.py --spec charts_rankings.json`):
  - the full ranked shortlist with all ten ratings;
  - top 20s on each composite score and on headline measures, coloured by tier;
  - tiers by state and by type of region;
  - the measures by tier;
  - a statistics table;
  - a manufacturing-jobs histogram;
  - a sortable table of every measure for all 1,366 regions.

## What it does

| Framework phase | Pilot implementation |
|---|---|
| Phase 1 – national screening | 1,366 candidate geographies (CBSA / metro division split at state lines, plus non-metro counties by economic area within each state) screened for industrial land, >= 230 kV proximity and industrial opportunity |
| Phase 2 – regional profiles | Public-data ratings (Low / Moderate / High, with confidence and drivers) on the 5 Fit and 5 Readiness submetrics for every candidate; desk research with cited sources and an adversarial review for a sample of Tier 1 candidates |
| Phase 3 – comparison and tiers | Fit and Readiness out of 10 each; Tier 1 / 2 / 3 per the framework's rules; ranks, archetypes, binding constraints |
| Data gaps & engagement | Framework-level, data-layer and candidate-specific gaps, tagged C (commercial), S (stakeholder) or R (research), with recommended engagement |

## Map (QGIS)

Double-click `outputs/aiz_map.qgz` to open a ready-made QGIS project: candidates coloured by priority
tier over an OpenStreetMap basemap, with focal industrial zones as stars. Industrial-land clusters
and >= 230 kV substations are included but switched off. Alternatively, drag `outputs/aiz_map.gpkg`
into any QGIS map; the same styles load automatically. Click a candidate with the Identify tool to
see its tier, rank, Fit/Readiness totals, the ten ratings and its profile file. Keep the `.qgz` and
`.gpkg` in the same folder (the project uses relative paths). `outputs/aiz_map_preview.png` is a static
preview.

| layer | contents |
|---|---|
| `candidates` | all 1,366 candidate geographies (dissolved counties, simplified ~300 m) with the Phase 3 comparison |
| `focal_zones` | top three industrial-land clusters per shortlisted candidate, with distances to power, rail, ports |
| `industrial_clusters` | all 24,608 usable OSM industrial-land clusters (>= 20 ac) |
| `substations_ge230kv` | 7,423 substations >= 230 kV (OSM) |

## Layout

```
config/framework.yml     dimensions, rubrics, tiers and the pilot values chosen for the framework's [PLACEHOLDER]s
config/data_gaps.yml     framework-level gaps and recommended engagement
config/paths.yml         paths (readiness-system repo, data, database, outputs)
scripts/build_geography.py   county frame and candidate geographies
scripts/fetch/*.py           one script per public source -> data/interim/<source>__*.csv
scripts/build_db.py          loads interim files, rolls counties up to candidates, builds industrial zones -> SQLite
scripts/assess.py            Phase 1 screening, Phase 2 ratings, Phase 3 comparison and tiers
scripts/apply_research.py    turns the Phase 2 research result into evidence and accepted rating adjustments
scripts/export.py            workbook, CSVs, profiles, tier summary
scripts/data_dictionary.py   docs/data_dictionary.md from the database
scripts/export_gis.py        outputs/aiz_map.gpkg: map layers with default QGIS styles (plain Python)
scripts/make_qgis_project.py outputs/aiz_map.qgz + preview PNG (run with QGIS's Python)
data/raw/                caches of downloaded public data (not for redistribution where licences say so)
data/interim/            normalized county metrics, points, evidence, state context, manifests
db/aiz_landscape.sqlite  the database
outputs/                 deliverables
```

## Rebuild

```bash
python scripts/build_geography.py
```

```bash
python scripts/build_db.py
```

```bash
python scripts/apply_research.py
```

```bash
python scripts/assess.py
```

```bash
python scripts/export.py
```

```bash
python scripts/export_gis.py
```

```bash
"C:/Program Files/QGIS 3.34.11/bin/python-qgis-ltr.bat" scripts/make_qgis_project.py
```

The fetch scripts in `scripts/fetch/` re-download sources and are only needed to refresh data.
Requires Python 3.12 and `requirements.txt`. Run the scripts from this folder, with the environment variables
above set.

`outputs/aiz_map.gpkg`, `aiz_map.qgz` and `ratings_long.csv` are not tracked because of their size: rebuild
them with `export_gis.py`, `make_qgis_project.py` and `export.py`.

## Caveats

These are screening-grade ratings for prioritizing engagement, not site selection. OpenStreetMap
shows industrial land *use*, not zoning or vacancy; proximity to high-voltage lines is not capacity;
Permitting, Partner and Demonstration Value are low-confidence until stakeholders are engaged.
Commercial (C) inputs — the clean-manufacturing project tracker and Good Jobs First subsidy data —
enter only as county aggregates. See `docs/methodology.md`, "Known limitations".
