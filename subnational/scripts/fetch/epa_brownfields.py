"""EPA brownfield properties (ACRES, via the Facility Registry Service) -> point layer + county counts.

Primary source: EPA's EnviroMapper/EMEF "efpoints" ArcGIS service, layer 5 "Brownfields" (FRS facilities
with an ACRES program interest; one row per FRS facility x ACRES property id), paged in 10,000-row blocks.
Fallback: the FRS geospatial download ACRES_FRS.kmz (one placemark per FRS facility).

Outputs (data/interim/):
  epa_brownfields__points.csv          layer 'brownfield_site', one row per FRS facility (registry id)
  epa_brownfields__county_metrics.csv  prop_epa_brownfield_sites_n, prop_epa_brownfield_sites_per_1000sqmi
  epa_brownfields__source.json
"""
from __future__ import annotations

import json
import re
import sys
import time
import zipfile
from pathlib import Path

import numpy as np
import pandas as pd
import requests
from scipy.spatial import cKDTree

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from common import counties, county_of, raw_dir, to_ecef_km, write_county_metrics, write_points, write_source  # noqa: E402

SID = "epa_brownfields"
UA = {"User-Agent": "aiz-landscape-pilot/0.1 (research)"}
SVC = "https://geopub.epa.gov/arcgis/rest/services/EMEF/efpoints/MapServer/5/query"
KMZ_URL = "https://ordsext.epa.gov/FLA/www3/acres_frs.kmz"
FIELDS = ["OBJECTID", "registry_id", "primary_name", "location_address", "city_name", "county_name",
          "state_code", "postal_code", "latitude", "longitude", "pgm_sys_acrnm", "pgm_sys_id", "fips_code"]
STATES = set(counties().state)


def fetch_service(out: Path) -> pd.DataFrame:
    if out.exists():
        return pd.read_csv(out, dtype=str)
    rows, offset, page = [], 0, 5000
    while True:
        params = {"where": "1=1", "outFields": ",".join(FIELDS), "returnGeometry": "false", "f": "json",
                  "orderByFields": "OBJECTID", "resultOffset": offset, "resultRecordCount": page}
        for attempt in range(3):
            try:
                r = requests.get(SVC, params=params, headers=UA, timeout=180)
                r.raise_for_status()
                js = r.json()
                if "error" in js:
                    raise RuntimeError(js["error"])
                break
            except Exception as e:  # noqa: BLE001
                print(f"  page at {offset} attempt {attempt + 1} failed: {e}")
                time.sleep(5)
        else:
            raise RuntimeError("service paging failed")
        feats = [f["attributes"] for f in js.get("features", [])]
        rows += feats
        print(f"  fetched {len(rows)} rows")
        if len(feats) < page and not js.get("exceededTransferLimit"):
            break
        offset += len(feats)
        if not feats:
            break
    df = pd.DataFrame(rows).astype(str)
    df.to_csv(out, index=False)
    return df


def fetch_kmz(path: Path) -> pd.DataFrame:
    if not path.exists():
        r = requests.get(KMZ_URL, headers=UA, timeout=600)
        r.raise_for_status()
        path.write_bytes(r.content)
    s = zipfile.ZipFile(path).read("ACRES_FRS.KML").decode("utf-8", "ignore")
    rows = []
    for pm in re.findall(r"<Placemark>(.*?)</Placemark>", s, flags=re.S):
        name = re.search(r"<name><!\[CDATA\[(.*?)\]\]></name>", pm, flags=re.S)
        reg = re.search(r"p_regid=(\d+)", pm)
        coords = re.search(r"<coordinates>([-\d.]+),([-\d.]+)", pm)
        addr = re.search(r"LOCATION ADDRESS</td><td>(.*?)</td>", pm)
        pids = re.findall(r"property_id=(\d+)", pm)
        if not coords:
            continue
        rows.append({"registry_id": reg.group(1) if reg else "", "primary_name": name.group(1).strip() if name else "",
                     "location_address": addr.group(1) if addr else "", "longitude": coords.group(1),
                     "latitude": coords.group(2), "pgm_sys_id": ";".join(pids)})
    return pd.DataFrame(rows)


def main() -> None:
    rd = raw_dir(SID)
    method = "EMEF efpoints ArcGIS layer 5 (Brownfields), paged"
    try:
        raw = fetch_service(rd / "emef_brownfields_layer5.csv")
        raw = raw[raw.state_code.isin(STATES)]
        g = raw.groupby("registry_id", as_index=False).agg(
            name=("primary_name", "first"), address=("location_address", "first"), city=("city_name", "first"),
            state=("state_code", "first"), lat=("latitude", "first"), lon=("longitude", "first"),
            frs_fips=("fips_code", "first"),
            acres_property_ids=("pgm_sys_id", lambda s: ";".join(sorted(set(s)))),
            n_acres_properties=("pgm_sys_id", "nunique"))
    except Exception as e:  # noqa: BLE001
        print("service failed, falling back to KMZ:", e)
        method = "FRS geospatial download ACRES_FRS.kmz (fallback)"
        k = fetch_kmz(rd / "acres_frs.kmz")
        g = k.rename(columns={"primary_name": "name", "location_address": "address", "latitude": "lat",
                              "longitude": "lon", "pgm_sys_id": "acres_property_ids"})
        g["n_acres_properties"] = g.acres_property_ids.str.count(";") + 1
    g["lat"] = pd.to_numeric(g.lat, errors="coerce")
    g["lon"] = pd.to_numeric(g.lon, errors="coerce")
    n0 = len(g)
    g = g[g.lat.between(17, 72) & g.lon.between(-180, -60)].copy()
    print(f"{n0} facilities, {len(g)} with plausible US coordinates")

    # county by point-in-polygon, nearest county centroid fallback (coastal / offshore geocodes)
    g["county_fips"] = [county_of(a, b) for a, b in zip(g.lat, g.lon)]
    cf = counties()
    miss = g.county_fips.isna()
    if miss.any():
        tree = cKDTree(to_ecef_km(cf.lat, cf.lon))
        d, i = tree.query(to_ecef_km(g.loc[miss, "lat"], g.loc[miss, "lon"]))
        near = cf.county_fips.values[i]
        g.loc[miss, "county_fips"] = np.where(d < 25, near, None)
        g.loc[miss, "county_note"] = np.where(d < 25, "nearest county centroid (<25 km)", "")
    print("unassigned (outside 50 states + DC):", g.county_fips.isna().sum())
    g = g[g.county_fips.notna()].copy()

    pts = g.assign(point_id="bf_" + g.registry_id.astype(str), layer="brownfield_site", status="",
                   frs_registry_id=g.registry_id)
    keep = ["point_id", "layer", "name", "lat", "lon", "county_fips", "state", "address", "city",
            "frs_registry_id", "acres_property_ids", "n_acres_properties", "status"]
    pts = pts[[c for c in keep if c in pts.columns]]
    write_points(SID, pts)

    n = g.groupby("county_fips").size()
    cm = cf[["county_fips", "land_sqmi"]].copy()
    cm["n"] = cm.county_fips.map(n).fillna(0).astype(int)
    vint = "ACRES via FRS, retrieved " + pd.Timestamp.today().strftime("%Y-%m")
    note = ("EPA ACRES brownfield properties (FRS facilities with an ACRES interest, i.e. sites assessed/cleaned "
            "with EPA brownfield grant funding); excludes state-program-only brownfields")
    m1 = cm.assign(metric_id="prop_epa_brownfield_sites_n", value=cm.n, unit="count", vintage=vint, tag="P", notes=note)
    m2 = cm.assign(metric_id="prop_epa_brownfield_sites_per_1000sqmi",
                   value=(cm.n / cm.land_sqmi * 1000).round(3), unit="sites per 1,000 sq mi land", vintage=vint,
                   tag="P", notes="density; numerator prop_epa_brownfield_sites_n, denominator ctx land_sqmi")
    out = pd.concat([m1, m2])[["county_fips", "metric_id", "value", "unit", "vintage", "tag", "notes"]]
    write_county_metrics(SID, out)
    print("counties with >=1 site:", (cm.n > 0).sum(), "total sites:", cm.n.sum())

    write_source(
        SID, name="EPA Assessment, Cleanup and Redevelopment Exchange System (ACRES) brownfield properties",
        publisher="US EPA Office of Brownfields and Land Revitalization / Facility Registry Service",
        url="https://geopub.epa.gov/arcgis/rest/services/EMEF/efpoints/MapServer/5 ; " + KMZ_URL,
        license="US government public domain", vintage=vint, tag="P", geography="point -> county",
        method=(f"{method}; deduplicated to one point per FRS registry id (an FRS facility can carry several ACRES "
                "property ids); county by point-in-polygon on us_counties.geojson with nearest-centroid fallback "
                "(<25 km)."),
        limitations=("Only properties that received EPA brownfield grant/assessment funding appear in ACRES; "
                     "state voluntary-cleanup and locally inventoried brownfields are not included, so counts "
                     "reflect grant activity (and local capacity to apply) as much as brownfield supply. No "
                     "cleanup status, acreage, zoning or ready-for-reuse flag in the bulk layer (status column "
                     "left blank); geocodes are often address-matched or ZIP centroids. Counts are not a measure "
                     "of developable industrial acreage."))


if __name__ == "__main__":
    main()
