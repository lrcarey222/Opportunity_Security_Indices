"""EDA-designated Economic Development Districts (EDDs) and their CEDS, from the NADO "EDD Community
of Practice" polygon layer (EDDlayer2a, ArcGIS Online; built from EDA's EDD list).

County metrics (tag P):
  partner_edd_member          1 if the county's internal point falls inside an EDD polygon
  partner_edd_ceds_end_year   end year of that EDD's CEDS performance period as listed (max if several)
Other table: data/interim/eda_edd__edd_counties.csv (edd_id, edd_name, abbrev, state, eda_region,
  county_fips, website, ceds_link, performance_period). Contact names/emails are deliberately dropped.
Run: python scripts/fetch/eda_edd.py
"""
from __future__ import annotations

import json
import re
import sys
from pathlib import Path

import pandas as pd
import requests
from shapely.geometry import Point, shape
from shapely.strtree import STRtree

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
sys.path.insert(0, str(Path(__file__).resolve().parent))
from common import INTERIM, raw_dir, write_county_metrics, write_evidence, write_source  # noqa: E402
from _partner_helpers import UA, counties  # noqa: E402

SID = "eda_edd"
LAYER = "https://services8.arcgis.com/iSa23B1d0nMdPKnp/arcgis/rest/services/EDDlayer2a/FeatureServer/3"
FIELDS = "OBJECTID_12,EDDname,EDD_Name,Counties,Abbrev,State,City,EDARegion,Website,CEDS_Link,Performance_Period,SqMi"


def fetch() -> list[dict]:
    feats, off = [], 0
    while True:
        p = raw_dir(SID) / f"edd_{off}.geojson"
        if not p.exists():
            r = requests.get(f"{LAYER}/query", params={
                "where": "1=1", "outFields": FIELDS, "returnGeometry": "true", "outSR": 4326,
                "geometryPrecision": 5, "maxAllowableOffset": 0.002, "resultOffset": off,
                "resultRecordCount": 200, "orderByFields": "OBJECTID_12", "f": "geojson"},
                headers={"User-Agent": UA}, timeout=300)
            r.raise_for_status()
            p.write_text(r.text, encoding="utf-8")
        f = json.loads(p.read_text(encoding="utf-8"))["features"]
        feats += f
        if len(f) < 200:
            return feats
        off += 200


def end_year(s) -> float:
    yrs = [int(y) for y in re.findall(r"(20\d\d)", str(s or ""))]
    return float(max(yrs)) if yrs else float("nan")


def main() -> None:
    frame = counties()
    feats = [f for f in fetch() if f.get("geometry")]
    geoms = [shape(f["geometry"]).buffer(0) for f in feats]
    props = [f["properties"] for f in feats]
    tree = STRtree(geoms)
    rows = []
    for _, c in frame.iterrows():
        pt = Point(c.lon, c.lat)
        for i in tree.query(pt):
            if geoms[i].covers(pt):
                pr = props[i]
                rows.append({"edd_id": pr["OBJECTID_12"], "edd_name": pr.get("EDD_Name") or pr.get("EDDname"),
                             "abbrev": pr.get("Abbrev"), "state": pr.get("State"), "eda_region": pr.get("EDARegion"),
                             "county_fips": c.county_fips, "website": pr.get("Website"),
                             "ceds_link": pr.get("CEDS_Link"), "performance_period": pr.get("Performance_Period")})
    x = pd.DataFrame(rows)
    x.to_csv(INTERIM / f"{SID}__edd_counties.csv", index=False)
    x["end"] = x.performance_period.map(end_year)
    per = x.groupby("county_fips").agg(n=("edd_id", "nunique"), end=("end", "max"))
    df = frame[["county_fips"]].copy()
    df["member"] = df.county_fips.isin(per.index).astype(int)
    df["end"] = df.county_fips.map(per.end)
    vint = "NADO EDD layer (item modified 2024-11-06)"
    m = pd.concat([
        pd.DataFrame({"county_fips": df.county_fips, "metric_id": "partner_edd_member", "value": df.member,
                      "unit": "0/1", "vintage": vint, "tag": "P",
                      "notes": "county internal point inside an EDA-designated EDD polygon"}),
        pd.DataFrame({"county_fips": df.county_fips[df.end.notna()], "metric_id": "partner_edd_ceds_end_year",
                      "value": df.end.dropna(), "unit": "year", "vintage": vint, "tag": "P",
                      "notes": "end year of the EDD's CEDS performance period as listed by NADO (may be stale)"}),
    ], ignore_index=True)
    p = write_county_metrics(SID, m)
    print(p, len(feats), "EDDs;", int(df.member.sum()), "member counties;", per.n.gt(1).sum(), "counties in >1 EDD")

    # Evidence: per state, EDD coverage and CEDS currency (regional planning capacity)
    x["state_c"] = x.county_fips.map(frame.set_index("county_fips").state)
    st = frame.groupby("state").size().rename("n").to_frame()
    st["mem"] = df.assign(state=frame.state.values).groupby("state").member.sum()
    cur = x.drop_duplicates("edd_id").assign(cur=lambda d: d.end >= 2026)
    st["edds"] = x.groupby("state_c").edd_id.nunique()
    st["cur"] = cur.groupby("state_c").cur.sum()
    ev = [{"geo_id": s, "dimension_id": "rdy_partner",
           "finding": (f"{int(r.mem)} of {int(r.n)} counties lie in one of {int(r.edds or 0)} EDA Economic Development "
                       f"Districts; {int(r.cur or 0)} of those EDDs list a CEDS period running to 2026 or later."),
           "direction": "+" if r.mem / r.n >= 0.5 else "0", "source_name": "NADO EDD Community of Practice map (EDA-designated EDDs)",
           "source_url": LAYER, "source_date": "2024-11-06"} for s, r in st.fillna(0).iterrows()]
    write_evidence(SID, pd.DataFrame(ev))
    write_source(
        SID, name="EDA Economic Development Districts (boundaries, CEDS links and performance periods)",
        publisher="National Association of Development Organizations (NADO), from EDA's EDD designations",
        url=LAYER, license="Publicly shared ArcGIS Online layer; attribution to NADO/EDA", vintage=vint, tag="P",
        geography="EDD polygons -> county (internal point in polygon)",
        method=("402 EDD polygons downloaded as GeoJSON; each county is assigned to the EDD(s) whose polygon covers its "
                "Census internal point. CEDS end year parsed from the listed performance period."),
        limitations=("Not an official EDA download: EDA does not publish a county membership file, so NADO's map layer "
                     "is used (last modified Nov 2024; ~402 districts vs ~400 designated). Point-in-polygon may miss "
                     "partial-county or town-based districts (e.g. New England). EDD membership shows a regional "
                     "planning body and an EDA-approved CEDS exists, not its staff capacity, quality or willingness to "
                     "champion an AIZ (stakeholder engagement, tag S). CEDS periods may have been renewed since the layer "
                     "was last edited."),
    )


if __name__ == "__main__":
    main()
