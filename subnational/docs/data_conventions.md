# Data conventions (for fetch scripts)

Project root: `subnational/` in Opportunity_Security_Indices (originally `AIZ-Landscape-Assessment/`; data folders can live elsewhere via `AIZ_DATA_ROOT`). Python 3.12 with pandas, numpy, scipy, shapely, pyshp,
openpyxl, requests, pyyaml. No geopandas. Use `scripts/common.py` for paths and writers.

## Geography

Scope is national: the 50 states + DC (no territories).

* `data/interim/geo_counties.csv` — 3,144 counties (2023 geography; Connecticut planning
  regions 09110-09190): `county_fips` (5-char string), `state_fips`, `state`, `county_name`, CBSA
  and metro division, `pea_id`, `candidate_id`, `land_sqmi`, `lat`/`lon`, `population`.
* `data/interim/geo_candidates.csv` — 1,366 candidate geographies (Phase 1 longlist): each CBSA
  (or metro division) split at state lines (`ST-M<code>`), plus non-metro counties grouped by
  FCC PEA within each state (`ST-R<pea>`).
* `data/interim/us_counties.geojson` — county polygons; `common.county_of(lat, lon)` returns the
  FIPS containing a point (None if outside — e.g. offshore; fall back to the nearest county
  centroid using `common.to_ecef_km` + scipy cKDTree).
* Sources keyed to pre-2022 Connecticut counties (09001-09015) must be re-keyed: by lat/lon
  where points exist, otherwise note it and assign each old county's value to the planning
  regions with `scripts/build_geography.PEA_LOOKUP_ALIAS` in reverse (document the approximation).
  Likewise 02261 -> 02063/02066, 02270 -> 02158, 46113 -> 46102, 51515 -> 51019.
* All quantitative metrics are produced **at county level**; the build step aggregates counties to
  candidates (sums for counts/acres/MW/$, population- or employment-weighted means for rates).
  So for rates also publish the numerator and denominator where possible.

## One fetch script per source

`scripts/fetch/<source_id>.py`, runnable as `python scripts/fetch/<source_id>.py` from the
project root (`sys.path.insert(0, str(Path(__file__).resolve().parents[1]))` then
`from common import ...`). Idempotent: cache downloads in `common.raw_dir(source_id)` and reuse
them if present. A script may write several of the files below.

| file (data/interim/) | writer | columns |
|---|---|---|
| `<source_id>__county_metrics.csv` | `write_county_metrics` | `county_fips, metric_id, value, unit, vintage, tag, notes` (one row per county x metric; include all counties where the metric is defined — use 0 for true zeros, omit rows only where the value is genuinely unknown) |
| `<source_id>__points.csv` | `write_points` | `point_id, layer, name, lat, lon, county_fips` + any attribute columns |
| `<source_id>__evidence.csv` | `write_evidence` | `geo_id` (county FIPS, candidate_id such as `WA-M34180`, a two-letter state code such as `WA` for statewide, or `US`), `dimension_id`, `finding`, `direction` (`+` strength / `-` constraint / `0` context), `source_name`, `source_url`, `source_date` |
| `<source_id>__source.json` | `write_source` | `name, publisher, url, license, vintage, tag, geography, method, limitations` |

`tag` follows the framework: `P` public data, `C` commercial, `R` existing research, `S`
stakeholder engagement. This pilot is mostly `P` and `R`; the licensed project tracker is `C`.

`metric_id` is snake_case and prefixed by the dimension it mainly informs:

| prefix | dimension |
|---|---|
| `comp_` | Industrial Competitiveness & Growth Potential (Fit) |
| `decarb_` | Sector Decarbonization Potential (Fit) |
| `feas_` | Public Capacity, Buy-in & Implementation Feasibility (Fit) |
| `cat_` | AIZ Catalytic Potential (Fit) |
| `demo_` | Demonstration Value (Fit) |
| `people_` | People: workforce, coalition & community (Readiness) |
| `prop_` | Property: land & infrastructure (Readiness) |
| `power_` | Power: energy infrastructure & availability (Readiness) |
| `permit_` | Permitting: regulatory & land-use readiness (Readiness) |
| `partner_` | Proactive State Partner: public leadership & coordination (Readiness) |
| `ctx_` | context (population, area, etc.) |

`dimension_id` values for evidence rows: `fit_competitiveness`, `fit_decarbonization`,
`fit_feasibility`, `fit_catalytic`, `fit_demonstration`, `rdy_people`, `rdy_property`,
`rdy_power`, `rdy_permitting`, `rdy_partner`, `sup_policy_finance`.

## Rules

* Public sources only. Never write credentials. Use a plain generic User-Agent
  (e.g. `aiz-landscape-pilot/0.1`); do not put names or emails in requests.
* Record every limitation you find in the source manifest — the assessment reports data gaps
  explicitly, so an honest gap is more useful than a guessed number.
* Sources from the readiness system are read in place from `common.EIG`
  (`../Electro-Industrial-Geos`). Do not copy its raw files into this project; write derived
  county aggregates or facility rows. Licensed/commercial sources (tag `C`): county aggregates only.
* Prefer bulk national files (one download for all counties) over per-county API calls.
* Distances: use `common.to_ecef_km` with scipy `cKDTree` for nearest-neighbour queries;
  `common.to_xy_km(lat, lon, lat0, lon0)` for local polygon areas.
* Do not modify anything outside `subnational/`. Do not edit `scripts/common.py`
  or the geography files (another agent may be reading them); put helpers in your own script.
